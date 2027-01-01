/* The dispatcher: runEvent, singleEvent, eachEvent and fieldEvent of Engine.Dispatch, which mirror sim/battle.ts. */
#include "ps_internal.h"
#include "ps_sort.h"

#ifdef PS_COVERAGE
#include <stdatomic.h>
/* How often each native handler ran, for the test builds: relaxed counts, since several threads may ask about battles at once. */
static atomic_long covered[N_COUNT];
long ps_coverage(int native) { return atomic_load_explicit(&covered[native], memory_order_relaxed); }
#endif

/* 'Handler' with its 'SortKey' */
typedef struct {
  const ps_handler *spec;
  ps_key key;
  int32_t speed, effect_order, state_order;
  int16_t duration;
  int8_t owner, holder; /* holder -1: none */
  int8_t suborder;
  uint8_t has_target, end;
} handler;

typedef struct {
  int n;
  handler at[PS_MAX_HANDLERS];
} handlers;

enum { SORT_SPEED, SORT_LEFT_TO_RIGHT, SORT_REDIRECT };
static inline int event_sort(int ev) { /* 'eventSort' */
  switch (ev) {
    case EV_DamagingHit: case EV_TryHit: case EV_Invulnerability: return SORT_LEFT_TO_RIGHT;
    case EV_WeatherModifyDamage: case EV_LockMove: return SORT_REDIRECT;
    default: return SORT_SPEED;
  }
}
static inline bool fast_exit(int ev) { return ev == EV_WeatherModifyDamage || ev == EV_LockMove; } /* 'eventFastExit' */
static inline bool event_prefixed(int ev) { /* 'eventPrefixed' */
  switch (ev) {
    case EV_BeforeTurn: case EV_Update: case EV_Weather: case EV_WeatherChange: case EV_TerrainChange: return false;
    default: return true;
  }
}
static inline int own_prefix(int kind) { /* 'ownPrefix' */
  return kind == K_SIDE ? PFX_Side : kind == K_WEATHER || kind == K_TERRAIN || kind == K_PSEUDO ? PFX_Field : PFX_Own;
}

static inline int mon_speed_key(ps_env *E, int ev, int a) { /* 'monSpeedKey' */
  int s = mon_of(E, a)->speed * 2;
  if (ev != EV_SwitchIn) return s;
  const ps_battle *b = E->b;
  for (int i = 0; i < b->n_speed_order; i++) if (b->speed_order[i] == PLAYER(a)) return s - i;
  return s + 1;
}

static inline int cmp3(int a, int b) { return (a > b) - (a < b); }
static inline int cmp_key(ps_env *E PS_UNUSED, const handler *a, const handler *b) { /* 'compareKey' */
  if (a->spec->order != b->spec->order) return a->spec->order < b->spec->order ? -1 : 1;
  if (a->spec->priority != b->spec->priority) return a->spec->priority > b->spec->priority ? -1 : 1;
  if (a->speed != b->speed) return a->speed > b->speed ? -1 : 1;
  if (a->suborder != b->suborder) return a->suborder < b->suborder ? -1 : 1;
  return cmp3(a->effect_order, b->effect_order);
}
PS_SPEED_SORT(speed_sort_handlers, const handler *, cmp_key)

static inline int cmp_left_to_right(const handler *a, const handler *b) {
  int c = cmp3(a->spec->order, b->spec->order);
  return c ? c : cmp3(b->spec->priority, a->spec->priority);
}
static inline int cmp_redirect(const handler *a, const handler *b) {
  int c = cmp3(b->spec->priority, a->spec->priority);
  return c ? c : cmp3(b->speed, a->speed);
}

static int sort_handlers(ps_env *E, int ev, const handlers *hs, const handler **out) { /* 'sortHandlers' */
  int n = hs->n, kind = event_sort(ev);
  for (int i = 0; i < n; i++) out[i] = &hs->at[i];
  if (kind == SORT_SPEED) speed_sort_handlers(E, out, n);
  else
    for (int i = 1; i < n; i++) { /* a stable sort */
      const handler *x = out[i];
      int j = i;
      while (j > 0 && (kind == SORT_LEFT_TO_RIGHT ? cmp_left_to_right(out[j - 1], x) : cmp_redirect(out[j - 1], x)) > 0) { out[j] = out[j - 1]; j--; }
      out[j] = x;
    }
  return n;
}

/* ---- Collecting. */
static inline void add_handler(ps_env *E, handlers *hs, const ps_effect *cn, int pfx, int ev, bool by_duration, ps_key key, const ps_effect_state *st, int owner, int holder,
                               int speed, bool field, bool end) {
  if (!has_entry(cn, pfx, ev)) return;
  const ps_handler *h = cond_spec(E->dx, cn, pfx, ev);
  if (h->body == BODY_NONE && !(by_duration && st->duration != 0)) return;
  PS_LIMIT(E, hs->n < PS_MAX_HANDLERS);
  handler *x = &hs->at[hs->n++];
  x->spec = h;
  x->key = key;
  x->speed = speed;
  x->effect_order = ev == EV_SwitchIn ? st->order : 0;
  x->state_order = st->order;
  x->duration = st->duration;
  x->owner = (int8_t)owner;
  x->holder = (int8_t)holder;
  x->suborder = (int8_t)h->suborder;
  x->has_target = field && st->has_target;
  x->end = end;
}

/* Whether a Pokemon has a handler for the event under the prefix. */
static inline bool mon_hears(ps_env *E, int pfx, int ev, int a) {
  return E->b->in_play >> a & 1 ? ev_in(E->b->active_by[PLAYER(a)][pfx], ev) : ev_in(mon_of(E, a)->heard, ev);
}
static void add_pokemon_handlers(ps_env *E, handlers *hs, bool by_duration, int pfx, int ev, int a) {
  const ps_mon *m = mon_of(E, a);
  const ps_side *s = side_of(E, PLAYER(a));
  bool slots = s->n_slot_conds && s->slots[0] == (a & 7);
  const ps_dex *dx = E->dx;
  int speed = mon_speed_key(E, ev, a), c = status_cond(m->status);
  if (c >= 0) add_handler(E, hs, &dx->effects[c], pfx, ev, by_duration, KEY(K_STATUS, c), &m->status_state, a, a, speed, false, true);
  if (s->vol_owner == (a & 7))
    for (int i = 0; i < s->n_volatiles; i++)
      add_handler(E, hs, &dx->effects[s->volatiles[i].id], pfx, ev, by_duration, KEY(K_VOLATILE, s->volatiles[i].id), &s->volatiles[i], a, a, speed, false, true);
  add_handler(E, hs, ability_effect(dx, m->ability), pfx, ev, by_duration, KEY(K_ABILITY, m->ability), &m->ability_state, a, a, speed, false, true);
  if (m->item >= 0) add_handler(E, hs, item_effect(dx, m->item), pfx, ev, by_duration, KEY(K_ITEM, m->item), &m->item_state, a, a, speed, false, true);
  if (slots)
    for (int i = 0; i < s->n_slot_conds; i++)
      add_handler(E, hs, &dx->effects[dx->field0 + s->slot_conds[i].id], pfx, ev, by_duration, KEY(K_SLOT, s->slot_conds[i].id), &s->slot_conds[i], OWN_SLOT(PLAYER(a)), a, speed, false,
                  true);
}

static inline void pokemon_handlers(ps_env *E, handlers *hs, bool by_duration, int pfx, int ev, int a) { /* 'pokemonHandlers' */
  if (mon_hears(E, pfx, ev, a)) add_pokemon_handlers(E, hs, by_duration, pfx, ev, a);
}

/* 'Collect': custom >= 0 is the active Pokemon a side's or the field's handler is run for */
static void side_handlers(ps_env *E, handlers *hs, bool by_duration, int pfx, int custom, int ev, int p) {
  const ps_side *s = side_of(E, p);
  if (!s->n_conds || !ev_in(s->conds_heard, ev)) return;
  if (custom >= 0) pfx = PFX_Own;
  int speed = custom >= 0 ? mon_speed_key(E, ev, custom) : 0;
  for (int i = 0; i < s->n_conds; i++)
    add_handler(E, hs, &E->dx->effects[E->dx->field0 + s->conds[i].id], pfx, ev, by_duration, KEY(K_SIDE, s->conds[i].id), &s->conds[i], OWN_SIDE(p), custom, speed, false, custom < 0);
}

static void field_handlers(ps_env *E, handlers *hs, bool by_duration, int pfx, int custom, int ev) {
  const ps_battle *b = E->b;
  if (!ev_in(b->field_heard, ev)) return;
  const ps_effect *fx = &E->dx->effects[E->dx->field0];
  if (custom >= 0) pfx = PFX_Own;
  int speed = custom >= 0 ? mon_speed_key(E, ev, custom) : 0;
  for (int i = 0; i < b->n_pseudo; i++) {
    int n = hs->n;
    add_handler(E, hs, &fx[b->pseudo[i].id], pfx, ev, by_duration, KEY(K_PSEUDO, b->pseudo[i].id), &b->pseudo[i], OWN_FIELD, custom, speed, true, custom < 0);
    if (hs->n > n && hs->at[n].spec->sub_default && b->pseudo[i].has_target) hs->at[n].suborder = 5;
  }
  if (b->weather >= 0) add_handler(E, hs, &fx[b->weather], pfx, ev, by_duration, KEY(K_WEATHER, b->weather), &b->weather_state, OWN_FIELD, custom, speed, true, custom < 0);
  if (b->terrain >= 0) add_handler(E, hs, &fx[b->terrain], pfx, ev, by_duration, KEY(K_TERRAIN, b->terrain), &b->terrain_state, OWN_FIELD, custom, speed, true, custom < 0);
}

static void side_event_handlers(ps_env *E, handlers *hs, bool prefixed, int tp, int ev, int p) {
  if (!ev_in(side_of(E, p)->conds_heard, ev)) return;
  if (p == tp) side_handlers(E, hs, false, PFX_Own, -1, ev, p);
  else if (prefixed) side_handlers(E, hs, false, PFX_Foe, -1, ev, p);
  if (prefixed) side_handlers(E, hs, false, PFX_Any, -1, ev, p);
}

static void active_handlers(ps_env *E, handlers *hs, int ev, int pfx, int p) { /* 'activeHandlersOnto' */
  if (!side_of(E, p)->has_active) return;
  int a = active_actor(E, p);
  if (mon_of(E, a)->hp <= 0) return;
  const uint64_t (*by)[2] = E->b->active_by[p];
  int w = ev >> 6, k = ev & 63;
  if (!((by[pfx][w] | by[PFX_Any][w]) >> k & 1)) return;
  pokemon_handlers(E, hs, false, pfx, ev, a);
  pokemon_handlers(E, hs, false, PFX_Any, ev, a);
}

static void find_event_handlers(ps_env *E, handlers *hs, int ev, int target, int source) { /* 'findEventHandlers' */
  int tp = PLAYER(target);
  bool bubbles = mon_of(E, target)->active || (source >= 0 && mon_of(E, source)->active), prefixed = event_prefixed(ev);
  if (bubbles) pokemon_handlers(E, hs, false, PFX_Own, ev, target);
  if (bubbles && prefixed) {
    active_handlers(E, hs, ev, PFX_Ally, tp);
    active_handlers(E, hs, ev, PFX_Foe, !tp);
  }
  if (source >= 0 && prefixed) pokemon_handlers(E, hs, false, PFX_Source, ev, source);
  if (bubbles) {
    side_event_handlers(E, hs, prefixed, tp, ev, 0);
    side_event_handlers(E, hs, prefixed, tp, ev, 1);
  }
  field_handlers(E, hs, false, PFX_Own, -1, ev);
}

/* ---- Running. */
static bool skipped(ps_env *E, int ev, const handler *h) { /* 'skipped' */
  if (h->owner < 16) {
    int a = h->owner;
    switch (KEY_KIND(h->key)) {
      case K_STATUS: return status_cond(mon_of(E, a)->status) != KEY_ID(h->key);
      case K_ABILITY: return (ability_effect(E->dx, KEY_ID(h->key))->breakable && suppressing_ability(E, a)) || (ev != EV_End && ignoring_ability(E, a));
      case K_ITEM: return ev != EV_Start && ev != EV_SwitchIn && ev != EV_TakeItem && ignoring_item(E, a);
      default: break;
    }
  }
  if ((KEY_KIND(h->key) == K_WEATHER || ev == EV_Weather) && ev != EV_Residual && ev != EV_End) return suppressing_weather(E);
  return false;
}

static bool holds(ps_env *E, const ps_handler *h, const ps_ctx *c) { /* the conditions of a rule */
  const ps_rulecond *q = &E->dx->conds[h->conds];
  for (int i = 0; i < h->n_conds; i++) {
    int now;
    switch (q[i].kind) {
      case RC_MOVETYPE:
        if (h->body == BODY_USEITEM || !c->mv || c->mv->type != q[i].a) return false;
        continue;
      case RC_HP_AT_MOST: {
        const ps_mon *m = mon_of(E, c->holder);
        if (m->hp * q[i].b > m->max_hp * q[i].a) return false;
        continue;
      }
      case RC_WEATHER: now = effective_weather_of(E, c->holder); break;
      case RC_TERRAIN: now = effective_terrain(E); break;
      default: PS_BUG(E);
    }
    bool any = false;
    for (int k = 0; k < q[i].a; k++) any |= now >= 0 && (k ? q[i].ids[k - 1] : q[i].b) == now;
    if (!any) return false;
  }
  return true;
}

ps_relay run_body(ps_env *E, const ps_handler *h, ps_ctx *c, ps_relay r) { /* 'runBody' */
  switch (h->body) {
    case BODY_CHAIN:
      if (holds(E, h, c)) c->mod = chain_modify(c->mod, h->a, h->b);
      return KEEP;
    case BODY_USEITEM:
      if (holds(E, h, c)) use_item(E, c->holder, c->key);
      return KEEP;
    case BODY_CONST: return (ps_relay){h->a, h->b, NULL};
    case BODY_NATIVE:
      if (ps_unlikely(!h->fn)) PS_UNPORTED(E, h->a);
#ifdef PS_COVERAGE
      atomic_fetch_add_explicit(&covered[h->a], 1, memory_order_relaxed);
#endif
      return h->fn(E, c, r);
    default: PS_BUG(E);
  }
}

static inline ps_relay finish(ps_relay r, int mod) { /* 'finishRelay'; a modifier of 1 only matters where the product wraps at 32 bits */
  if (r.tag == R_INT && r.i >= 0 && (mod != 4096 || r.i >= 1 << 20)) r.i = modify(r.i, mod);
  return r;
}

static ps_relay run_sorted(ps_env *E, bool crit, ps_key eff, int ev, int target, int source, const ps_mv *mv, ps_relay r, const handlers *hs, ps_mv *marked) { /* 'runSorted' */
  const handler *order[PS_MAX_HANDLERS];
  int n = sort_handlers(E, ev, hs, order);
  ps_ctx c;
  ps_mv copy;
  int mod = 4096;
  for (int i = 0; i < n; i++) {
    const handler *h = order[i];
    if (skipped(E, ev, h) || h->spec->body == BODY_NONE) continue;
    if (h->owner == OWN_FIELD && h->spec->body != BODY_CONST) {
      ps_effect_state *st = owner_state(E, OWN_FIELD, h->key);
      if (st) st->has_target = 1;
    }
    c.holder = h->holder >= 0 ? h->holder : target;
    c.owner = h->owner;
    c.key = h->key;
    c.source = source;
    c.mv = r.tag == R_MOVEEDITS ? r.p : mv;
    c.mod = mod;
    c.effect = eff;
    c.crit = crit;
    c.target = target;
    ps_relay out = run_body(E, h->spec, &c, r);
    mod = c.mod;
    if (out.tag == R_KEEP) continue;
    if (out.tag == R_KEEPMARKED) {
      if (!mv) continue;
      if (!marked) {
        copy = *mv;
        marked = &copy;
        mv = marked;
      }
      marked->ruined_spa = (int8_t)out.i;
      continue;
    }
    r = out;
    if (!truthy(r) || fast_exit(ev)) break;
  }
  return finish(r, mod);
}

void ps_fail(ps_env *E, int code, int detail) {
  ps_error_set(code, detail);
  longjmp(*E->out, 1);
}

ps_relay run_heard(ps_env *E, bool crit, const ps_handler *own, ps_key eff, int ev, int target, int source, const ps_mv *mv, ps_relay r, ps_mv *marked) {
  handlers hs;
  hs.n = 0;
  if (own) {
    hs.at[hs.n++] = (handler){.spec = own, .key = MOVE_CAUSE, .speed = mon_speed_key(E, ev, target), .owner = (int8_t)target, .holder = (int8_t)target, .suborder = (int8_t)own->suborder};
  }
  find_event_handlers(E, &hs, ev, target, source);
  if (!hs.n) return unheard(r);
  return run_sorted(E, crit, eff, ev, target, source, mv, r, &hs, marked);
}

ps_relay run_event_side(ps_env *E, ps_key eff, int ev, int tp, int source, ps_relay r) { /* 'runEventSide' over 'findSideEventHandlers' */
  handlers hs;
  hs.n = 0;
  bool prefixed = event_prefixed(ev);
  if (source >= 0 && prefixed) pokemon_handlers(E, &hs, false, PFX_Source, ev, source);
  for (int p = 0; p < 2; p++) {
    if (side_of(E, p)->has_active) {
      int a = active_actor(E, p);
      if (p == tp) pokemon_handlers(E, &hs, false, PFX_Own, ev, a);
      else if (prefixed) pokemon_handlers(E, &hs, false, PFX_Foe, ev, a);
      if (prefixed) pokemon_handlers(E, &hs, false, PFX_Any, ev, a);
    }
    side_event_handlers(E, &hs, prefixed, tp, ev, p);
  }
  field_handlers(E, &hs, false, PFX_Own, -1, ev);
  return run_sorted(E, false, eff, ev, active_actor(E, tp), source, NULL, r, &hs, NULL);
}

int holder_of(ps_env *E, int owner) { /* 'holderOf' */
  return owner < 16 ? owner : owner < 18 ? active_actor(E, owner - 16) : owner < 20 ? active_actor(E, owner - 18) : active_actor(E, 0);
}

ps_relay single_body(ps_env *E, int ev, const ps_handler *h, ps_key key, int owner, int holder, int source, const ps_mv *mv, ps_key eff, ps_relay r) { /* 'singleBodyFx' */
  bool off = false;
  switch (KEY_KIND(key)) {
    case K_STATUS: off = owner < 16 && status_cond(mon_of(E, holder)->status) != KEY_ID(key); break;
    case K_ITEM: off = owner < 16 && ev != EV_Start && ev != EV_TakeItem && ev != EV_SetAbility && ignoring_item(E, holder); break;
    case K_ABILITY:
      off = owner < 16 && ((ev == EV_SwitchIn && ability_effect(E->dx, KEY_ID(key))->breakable && suppressing_ability(E, holder)) || (ev != EV_End && ignoring_ability(E, holder)));
      break;
    case K_WEATHER: off = ev != EV_Start && ev != EV_Residual && ev != EV_End && suppressing_weather(E); break;
    default: break;
  }
  if (off) return r;
  ps_ctx c = {.holder = holder, .owner = owner, .key = key, .source = source, .mv = mv, .mod = 4096, .effect = eff, .crit = false, .target = holder};
  ps_relay out = run_body(E, h, &c, r);
  return out.tag == R_KEEP || out.tag == R_KEEPMARKED ? r : out;
}

ps_relay single_event_fx(ps_env *E, int ev, ps_key key, int owner, int source, const ps_mv *mv, ps_key eff, ps_relay r) { /* 'singleEventFx' */
  const ps_effect *cn = effect_of(E->dx, key);
  const ps_handler *h = cn ? body_of(E->dx, cn, own_prefix(KEY_KIND(key)), ev) : NULL;
  return h ? single_body(E, ev, h, key, owner, holder_of(E, owner), source, mv, eff, r) : r;
}
ps_relay single_event(ps_env *E, int ev, ps_key key, int owner, int source, const ps_mv *mv, ps_relay r) { return single_event_fx(E, ev, key, owner, source, mv, KEY_NONE, r); }

inline int get_all_active(ps_env *E, bool fainted, int out[2]) { /* 'getAllActive' */
  int n = 0;
  for (int p = 0; p < 2; p++)
    if (side_of(E, p)->has_active) {
      int a = active_actor(E, p);
      if (fainted || !mon_of(E, a)->fainted) out[n++] = a;
    }
  return n;
}

static inline int cmp_actor_speed(ps_env *E, int a, int b) { return cmp3(mon_of(E, b)->speed, mon_of(E, a)->speed); }
PS_SPEED_SORT(sort_actors, int, cmp_actor_speed)
void speed_sort_actors(ps_env *E, int *at, int n) { sort_actors(E, at, n); }

void each_event_fx(ps_env *E, ps_key eff, int ev) { /* 'eachEventFx' */
  int at[2], n = get_all_active(E, false, at);
  CHECK_MASKS(E);
  if (n == 2) {
    int d = mon_of(E, at[0])->speed - mon_of(E, at[1])->speed;
    if (d < 0 || (d == 0 && roll(E, 0, 2))) { int t = at[0]; at[0] = at[1]; at[1] = t; } /* 'sort_actors' for two */
  }
  if (ev_in(E->b->heard, ev)) for (int i = 0; i < n; i++) run_event_eff(E, eff, ev, at[i], -1, NULL, RNONE);
  if (ev == EV_Weather) each_event(E, EV_Update);
}
void each_event(ps_env *E, int ev) { each_event_fx(E, KEY_NONE, ev); }

static void end_effect(ps_env *E, int owner, ps_key key) {
  int kind = KEY_KIND(key), i = KEY_ID(key);
  if (owner < 16) {
    if (kind == K_STATUS) { if (mon_of(E, owner)->hp > 0) clear_status(E, owner); }
    else if (kind == K_VOLATILE) remove_volatile_end(E, owner, i);
  } else if (owner < 18) remove_side_condition(E, owner - 16, i);
  else if (owner < 20) remove_slot_condition(E, owner - 18, i, true);
  else if (kind == K_WEATHER) clear_weather(E);
  else if (kind == K_TERRAIN) clear_terrain(E);
  else remove_pseudo_weather(E, i);
}

void field_event(ps_env *E, int ev, int only_a, int only_b) { /* 'fieldEventWith' */
  bool by_duration = ev == EV_Residual;
  handlers hs;
  hs.n = 0;
  field_handlers(E, &hs, by_duration, PFX_Field, -1, ev);
  for (int p = 0; p < 2; p++) {
    side_handlers(E, &hs, by_duration, PFX_Side, -1, ev, p);
    if (!side_of(E, p)->has_active) continue;
    int a = active_actor(E, p);
    if (ev == EV_SwitchIn) pokemon_handlers(E, &hs, false, PFX_Any, ev, a);
    if (only_a != -2 && a != only_a && a != only_b) continue;
    pokemon_handlers(E, &hs, by_duration, PFX_Own, ev, a);
    side_handlers(E, &hs, false, PFX_Own, a, ev, p);
    field_handlers(E, &hs, false, PFX_Own, a, ev);
  }
  const handler *order[PS_MAX_HANDLERS];
  int n = sort_handlers(E, ev, &hs, order);
  for (int i = 0; i < n; i++) {
    const handler *h = order[i];
    int owner = h->owner;
    bool slot_owner = owner >= 18 && owner < 20;
    if (!slot_owner && h->holder >= 0 && mon_of(E, h->holder)->fainted) continue;
    ps_effect_state *st = owner_state(E, owner, h->key);
    bool in_place;
    if (owner >= 16 && owner < 18) in_place = st && st->order == h->state_order;
    else if (slot_owner) in_place = true;
    else if (owner == OWN_FIELD && !(st ? st->has_target : h->has_target)) in_place = true;
    else in_place = st != NULL;
    if (by_duration && h->end) {
      int live = st && in_place ? st->duration : h->duration;
      if (live != 0) {
        if (st && in_place) st->duration = (int16_t)(live - 1);
        if (live - 1 == 0) {
          end_effect(E, owner, h->key);
          if (E->b->result) return;
          continue;
        }
      }
    }
    if (!in_place) continue;
    if (h->spec->body != BODY_NONE) {
      ps_relay r = single_body(E, ev, h->spec, h->key, owner, h->holder >= 0 ? h->holder : holder_of(E, owner), -1, NULL, KEY_NONE, RNONE);
      if (r.tag == R_FUTURE && slot_owner) remove_slot_condition(E, owner - 18, KEY_ID(h->key), true);
    }
    resolve_faints(E, false, true);
    if (E->b->result) return;
  }
}
