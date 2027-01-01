/* The state and what changes it: Engine.State, Engine.Heard, and the helpers of Engine.Dispatch that the handlers and the turn share.
 * The Haskell functions read the battle as it was when they took it; where one of them runs an event and then reads that older battle again, the value is
 * copied to a local before the event here. */
#include "ps_internal.h"

static const ps_effect_state no_state = {.a = -1, .b = -1};
#define MASK_OR(to, from) ((to)[0] |= (from)[0], (to)[1] |= (from)[1])

/* ---- Engine.Heard */
static void heard_all(ps_battle *b) {
  for (int w = 0; w < 2; w++) b->heard[w] = b->sides[0].reach[w] | b->sides[1].reach[w] | b->field_heard[w];
}
/* The effects that a Pokemon carries, slot conditions aside: at most its status, its ability, its item and its volatiles. */
static int effects_on(ps_env *E, int a, const ps_effect *on[PS_MAX_VOLATILES + 3]) {
  const ps_dex *dx = E->dx;
  const ps_mon *m = mon_of(E, a);
  const ps_side *s = side_of(E, PLAYER(a));
  int n = 0, c = status_cond(m->status);
  on[n++] = ability_effect(dx, m->ability);
  if (m->item >= 0) on[n++] = item_effect(dx, m->item);
  if (c >= 0) on[n++] = &dx->effects[c];
  if (s->vol_owner == (a & 7)) for (int i = 0; i < s->n_volatiles; i++) on[n++] = &dx->effects[s->volatiles[i].id];
  return n;
}
void heard_reach(ps_env *E, int p) { /* 'withReach' */
  ps_battle *b = E->b;
  ps_side *s = side_of(E, p);
  s->reach[0] = s->conds_heard[0];
  s->reach[1] = s->conds_heard[1];
  b->in_play &= ~(0xffu << (8 * p));
  memset(b->active_by[p], 0, sizeof b->active_by[p]);
  if (s->has_active) {
    MASK_OR(s->reach, s->mons[s->slots[0]].heard);
    MASK_OR(s->reach, s->slot_heard);
    b->in_play |= 1u << active_actor(E, p);
    const ps_effect *on[PS_MAX_VOLATILES + 3];
    int n = effects_on(E, active_actor(E, p), on);
    for (int i = 0; i < n; i++) for (int k = 0; k < 5; k++) MASK_OR(b->active_by[p][k], on[i]->by[k]);
    for (int i = 0; i < s->n_slot_conds; i++) for (int k = 0; k < 5; k++) MASK_OR(b->active_by[p][k], E->dx->effects[E->dx->field0 + s->slot_conds[i].id].by[k]);
  }
  heard_all(b);
}
void heard_mon(ps_env *E, int a) { /* 'refreshMonHeard' in a 'modifyMon' */
  ps_mon *m = mon_of(E, a);
  const ps_effect *on[PS_MAX_VOLATILES + 3];
  uint64_t h[2] = {0, 0};
  for (int i = effects_on(E, a, on); i-- > 0;) MASK_OR(h, on[i]->events);
  m->heard[0] = h[0];
  m->heard[1] = h[1];
  if (is_active_slot(E, a)) heard_reach(E, PLAYER(a));
}
static void conds_mask(ps_env *E, uint64_t h[2], const ps_effect_state *at, int n) {
  h[0] = h[1] = 0;
  for (int i = 0; i < n; i++) MASK_OR(h, E->dx->effects[E->dx->field0 + at[i].id].events);
}
void heard_side(ps_env *E, int p) {
  ps_side *s = side_of(E, p);
  conds_mask(E, s->conds_heard, s->conds, s->n_conds);
  heard_reach(E, p);
}
void heard_slot(ps_env *E, int p) {
  ps_side *s = side_of(E, p);
  conds_mask(E, s->slot_heard, s->slot_conds, s->n_slot_conds);
  heard_reach(E, p);
}
void heard_field(ps_env *E) {
  ps_battle *b = E->b;
  conds_mask(E, b->field_heard, b->pseudo, b->n_pseudo);
  if (b->weather >= 0) MASK_OR(b->field_heard, E->dx->effects[E->dx->field0 + b->weather].events);
  if (b->terrain >= 0) MASK_OR(b->field_heard, E->dx->effects[E->dx->field0 + b->terrain].events);
  heard_all(b);
}
bool masks_follow(const ps_dex *dx, const ps_battle *b) {
  ps_battle again;
  ps_env E = {.b = &again, .dx = dx};
  memcpy(&again, b, sizeof again);
  for (int p = 0; p < 2; p++) {
    for (int i = 0; i < b->sides[p].n_mons; i++) heard_mon(&E, ACTOR(p, i));
    heard_side(&E, p);
    heard_slot(&E, p);
  }
  heard_field(&E);
  return !memcmp(&again, b, sizeof again);
}
static inline uint64_t extra_reach(ps_env *E, int w, int a) { /* 'extraReach' */
  const ps_side *s = side_of(E, PLAYER(a));
  bool in = s->slots[0] == (a & 7);
  if (s->has_active && in) return 0;
  return s->mons[a & 7].heard[w] | (in ? s->slot_heard[w] : 0);
}
bool heard_away(ps_env *E, int ev, int target, int source) { /* 'eventHeard' as the reference has it */
  const ps_battle *b = E->b;
  int w = ev >> 6;
  uint64_t m = b->sides[0].reach[w] | b->sides[1].reach[w] | b->field_heard[w] | extra_reach(E, w, target);
  if (source >= 0) m |= extra_reach(E, w, source);
  return (m >> (ev & 63)) & 1;
}

/* ---- States */
static ps_effect_state *entry(ps_effect_state *at, int n, int id) {
  for (int i = 0; i < n; i++) if (at[i].id == id) return &at[i];
  return NULL;
}
static bool drop_entry(ps_effect_state *at, uint8_t *n, int id) {
  for (int i = 0; i < *n; i++)
    if (at[i].id == id) {
      memmove(&at[i], &at[i + 1], sizeof *at * (size_t)(*n - i - 1));
      --*n;
      return true;
    }
  return false;
}
static ps_effect_state *push_entry(ps_env *E, ps_effect_state *at, uint8_t *n, int cap, int id, int order, int duration) {
  PS_LIMIT(E, *n < cap);
  at[*n] = (ps_effect_state){.a = -1, .b = -1, .order = order, .duration = (int16_t)duration, .id = (uint8_t)id};
  return &at[(*n)++];
}
ps_effect_state *owner_state(ps_env *E, int owner, ps_key key) { /* 'ownerState' */
  int kind = KEY_KIND(key), i = KEY_ID(key);
  if (owner < 16) {
    ps_mon *m = mon_of(E, owner);
    switch (kind) {
      case K_STATUS: return status_cond(m->status) == i && i >= 0 ? &m->status_state : NULL;
      case K_VOLATILE: return vol_state(E, owner, i);
      case K_ABILITY: return m->ability == i ? &m->ability_state : NULL;
      case K_ITEM: return m->item == i ? &m->item_state : NULL;
      default: return NULL;
    }
  }
  if (owner < 18) { ps_side *s = side_of(E, owner - 16); return entry(s->conds, s->n_conds, i); }
  if (owner < 20) { ps_side *s = side_of(E, owner - 18); return entry(s->slot_conds, s->n_slot_conds, i); }
  ps_battle *b = E->b;
  if (kind == K_WEATHER) return b->weather == i ? &b->weather_state : NULL;
  if (kind == K_TERRAIN) return b->terrain == i ? &b->terrain_state : NULL;
  return entry(b->pseudo, b->n_pseudo, i);
}

bool remove_volatile(ps_env *E, int a, int c) { /* 'removeVolatile' */
  if (!has_vol(E, a, c)) return false;
  ps_side *s = side_of(E, PLAYER(a));
  drop_entry(s->volatiles, &s->n_volatiles, c);
  s->volatile_ids[c >> 6] &= ~(1ULL << (c & 63));
  heard_mon(E, a);
  return true;
}
void clear_volatiles(ps_env *E, int a) { /* monVolatiles = empty; the caller refreshes the masks */
  ps_side *s = side_of(E, PLAYER(a));
  if (s->vol_owner != (a & 7)) return;
  s->n_volatiles = 0;
  s->volatile_ids[0] = s->volatile_ids[1] = 0;
}
void clear_status(ps_env *E, int a) {
  ps_mon *m = mon_of(E, a);
  m->status = ST_NONE;
  m->status_state = no_state;
  heard_mon(E, a);
}
bool cure_status(ps_env *E, int a) {
  ps_mon *m = mon_of(E, a);
  if (m->hp <= 0 || m->status == ST_NONE) return false;
  clear_status(E, a);
  return true;
}
int state_order_for(ps_env *E, int a) { return mon_of(E, a)->active ? E->b->effect_order++ : 0; }

static void set_duration_from_callback(ps_env *E, ps_key key, int owner, int source) { /* 'setDurationFromCallback' */
  const ps_handler *h = body_of(E->dx, effect_of(E->dx, key), PFX_Own, EV_DurationCallback);
  if (!h) return;
  int at = holder_of(E, owner);
  ps_ctx c = {.holder = at, .owner = owner, .key = key, .source = source, .mod = 4096, .effect = KEY_NONE, .target = at};
  ps_relay r = run_body(E, h, &c, RNONE);
  ps_effect_state *st = r.tag == R_INT ? owner_state(E, owner, key) : NULL;
  if (st) st->duration = (int16_t)r.i;
}

int add_volatile_r(ps_env *E, int a, int c, int source, const ps_mv *mv, ps_key eff) { /* 'addVolatileSrcR' */
  const ps_effect *cn = &E->dx->effects[c];
  ps_key key = KEY(K_VOLATILE, c);
  if (mon_of(E, a)->hp <= 0 && c != C_Gem) return AT_FALSE;
  if (has_vol(E, a, c)) {
    if (!body_of(E->dx, cn, PFX_Own, EV_Restart)) return AT_FALSE;
    if (truthy(single_event_fx(E, EV_Restart, key, a, source, mv, eff, RNONE))) return AT_OK;
    return c == C_DefenseCurl || c == C_Minimize ? AT_NULL : AT_FALSE;
  }
  if (!run_status_immunity(E, a, cn->sym)) return AT_FALSE;
  if (!truthy(run_event_eff(E, eff, EV_TryAddVolatile, a, source, mv, RTEXT(cn->sym)))) return AT_NULL;
  int order = state_order_for(E, a);
  ps_side *s = side_of(E, PLAYER(a));
  if (s->vol_owner != (a & 7)) {
    if (s->n_volatiles) PS_BUG(E); /* only one Pokemon of a side has volatiles at a time */
    s->vol_owner = (int8_t)(a & 7);
  }
  push_entry(E, s->volatiles, &s->n_volatiles, PS_MAX_VOLATILES, c, order, cn->duration);
  s->volatile_ids[c >> 6] |= 1ULL << (c & 63);
  heard_mon(E, a);
  const ps_handler *h = body_of(E->dx, cn, PFX_Own, EV_DurationCallback);
  if (h) {
    ps_ctx x = {.holder = a, .owner = a, .key = key, .source = source < 0 ? a : source, .mv = mv, .mod = 4096, .effect = eff, .target = a};
    ps_relay r = run_body(E, h, &x, RNONE);
    ps_effect_state *st = r.tag == R_INT ? vol_state(E, a, c) : NULL;
    if (st) st->duration = (int16_t)r.i;
  }
  if (truthy(single_event_fx(E, EV_Start, key, a, source, mv, eff, RNONE))) return AT_OK;
  remove_volatile(E, a, c);
  return AT_FALSE;
}

bool remove_volatile_end(ps_env *E, int a, int c) { /* 'removeVolatileEnd' */
  if (mon_of(E, a)->hp <= 0 || !has_vol(E, a, c)) return false;
  single_event(E, EV_End, KEY(K_VOLATILE, c), a, -1, NULL, RNONE);
  remove_volatile(E, a, c);
  return true;
}

static void set_link(ps_env *E, int a, int c, int partner) {
  ps_effect_state *st = vol_state(E, a, c);
  if (st) st->b = partner;
}
bool add_volatile_linked(ps_env *E, int a, int c, int source, const ps_mv *mv, int linked) { /* 'addVolatileLinked' */
  if (mon_of(E, a)->hp <= 0 || mon_of(E, source)->hp <= 0) return false;
  if (!add_volatile(E, a, c, source, mv, MOVE_CAUSE)) return false;
  if (!has_vol(E, source, linked)) {
    add_volatile(E, source, linked, a, mv, MOVE_CAUSE);
    set_link(E, source, linked, a);
  }
  set_link(E, a, c, source);
  return true;
}
void remove_linked_volatiles(ps_env *E, int a) { /* 'removeLinkedVolatiles' */
  static const int pairs[2][2] = {{C_Trapped, C_Trapper}, {C_Trapper, C_Trapped}};
  for (int i = 0; i < 2; i++) {
    const ps_effect_state *st = vol_state(E, a, pairs[i][0]);
    if (st && st->b >= 0 && mon_of(E, st->b)->hp > 0) remove_volatile(E, st->b, pairs[i][1]);
  }
}
void locked_move_reset(ps_env *E, int a) { /* 'lockedMoveReset' */
  const ps_effect_state *st = vol_state(E, a, C_LockedMove);
  if (st && st->duration == 2) remove_volatile(E, a, C_LockedMove);
}

bool run_status_immunity(ps_env *E, int a, int sym) { /* 'runStatusImmunity' */
  if (mon_of(E, a)->fainted || type_immune_to(E, a, sym)) return false;
  return truthy(run_event(E, EV_Immunity, a, -1, NULL, RTEXT(sym)));
}

int set_status_r(ps_env *E, int a, int sid, int source, ps_key eff, const ps_mv *mv, bool try_only) { /* 'setStatusFxMvR' */
  static const int16_t syms[6] = {SYM_brn, SYM_par, SYM_psn, SYM_tox, SYM_frz, SYM_slp}, keys[6] = {SYM_brn, SYM_par, SYM_psn, SYM_psn, SYM_frz, SYM_slp};
  ps_mon *m = mon_of(E, a);
  int from = source < 0 ? a : source, status = ST_BRN + sid;
  bool has = try_only ? m->status >= ST_BRN : m->status == status;
  bool corroded = (sid == SID_PSN || sid == SID_TOX) && has_ability(E, from, AB_corrosion);
  if (m->hp <= 0 || !m->active || has) return AT_FALSE;
  if (!corroded && (type_immune_to(E, a, keys[sid]) || !run_status_immunity(E, a, keys[sid]))) return AT_FALSE;
  ps_relay r = run_event_eff(E, eff, EV_SetStatus, a, from, mv, RTEXT(syms[sid]));
  if (!truthy(r)) return r.tag == R_NULL ? AT_NULL : AT_FALSE;
  int order = state_order_for(E, a), c = status_cond(status);
  m->status = (uint8_t)status;
  m->status_state = no_state;
  m->status_state.order = order;
  m->status_state.duration = E->dx->effects[c].duration;
  heard_mon(E, a);
  if (!truthy(single_event(E, EV_Start, KEY(K_STATUS, c), a, -1, NULL, RNONE))) return AT_FALSE;
  return truthy(run_event_eff(E, eff, EV_AfterSetStatus, a, from, NULL, RTEXT(syms[sid]))) ? AT_OK : AT_FALSE;
}

int best_stat(ps_env *E, bool wonder_room, int a) { /* 'bestStatIx' */
  const ps_mon *m = mon_of(E, a);
  int best = 0, at = 0;
  for (int i = 0; i < 5; i++) {
    int stage = m->boosts[wonder_room && i == S_DEF ? S_SPD : wonder_room && i == S_SPD ? S_DEF : i];
    int v = boosted_stat(m->stats[i], stage);
    if (v > best) { best = v; at = i; }
  }
  return at;
}
bool pinch_berry_ready(ps_env *E, int a) { /* 'pinchBerryReady' */
  const ps_mon *m = mon_of(E, a);
  return m->hp * 4 <= m->max_hp || (m->hp * 2 <= m->max_hp && has_ability(E, a, AB_gluttony) && m->ability_state.a == 1);
}
bool move_own_disable(ps_env *E, int a, const ps_mv *mv) { /* 'moveOwnDisable' */
  switch (move_native(E, mv, EV_DisableMove)) {
    case N_BelchDisableMove: return !mon_of(E, a)->ate_berry;
    case N_StuffCheeksDisableMove: return !is_berry_item(E, mon_of(E, a)->item);
    default: return false;
  }
}

/* ---- Items */
static void lose_item(ps_env *E, int a) { /* monItem = noItem with its state */
  ps_mon *m = mon_of(E, a);
  m->item = -1;
  m->item_state = no_state;
  heard_mon(E, a);
}
bool eat_item(ps_env *E, int a, bool force, int source, ps_key source_effect) { /* 'eatItem' */
  ps_mon *m = mon_of(E, a);
  int ix = m->item;
  if (ix < 0 || (m->hp <= 0 && ix != IT_jabocaberry && ix != IT_rowapberry) || !m->active) return false;
  if (KEY_KIND(source_effect) == K_ITEM && KEY_ID(source_effect) != ix && source == a) return false;
  ps_relay relay = RTEXT(item_sym(E->dx, ix));
  bool used = truthy(run_event(E, EV_UseItem, a, -1, NULL, relay));
  if (used && !force) used = truthy(run_event(E, EV_TryEatItem, a, -1, NULL, relay));
  if (!used) return false;
  single_event_fx(E, EV_Eat, KEY(K_ITEM, ix), a, source, NULL, source_effect, RNONE);
  run_event_eff(E, source_effect, EV_EatItem, a, source, NULL, relay);
  switch (ix) {
    case IT_leppaberry: case IT_aguavberry: case IT_enigmaberry: case IT_figyberry: case IT_iapapaberry: case IT_magoberry: case IT_sitrusberry: case IT_wikiberry: case IT_oranberry:
      if (m->pending_staleness == STALE_INTERNAL) { if (m->staleness != STALE_EXTERNAL) m->staleness = STALE_INTERNAL; }
      else if (m->pending_staleness == STALE_EXTERNAL) m->staleness = STALE_EXTERNAL;
      m->pending_staleness = STALE_NONE;
      break;
    default: break;
  }
  m->used_item = 1;
  m->last_item = (int16_t)ix;
  m->ate_berry = 1;
  lose_item(E, a);
  run_event(E, EV_AfterUseItem, a, -1, NULL, relay);
  return true;
}
bool item_has_on_eat(ps_env *E, int item) { /* 'itemHasOnEat' */
  const ps_handler *h = item < 0 ? NULL : body_of(E->dx, item_effect(E->dx, item), PFX_Own, EV_Eat);
  return h && (h->body != BODY_CONST || truthy((ps_relay){h->a, h->b, NULL}));
}
bool use_item(ps_env *E, int a, ps_key source_effect) { /* 'useItem' */
  ps_mon *m = mon_of(E, a);
  int ix = m->item;
  if (ix < 0 || (m->hp <= 0 && ix != IT_normalgem) || !m->active) return false;
  if (KEY_KIND(source_effect) == K_ITEM && KEY_ID(source_effect) != ix) return false;
  ps_key key = KEY(K_ITEM, ix);
  ps_relay relay = RTEXT(item_sym(E->dx, ix));
  if (!truthy(run_event(E, EV_UseItem, a, -1, NULL, relay))) return false;
  const ps_effect *cn = item_effect(E->dx, ix);
  if (cn->n_boosts) {
    ps_boosts t = {.n = cn->n_boosts};
    for (int i = 0; i < t.n; i++) { t.at[i].stat = cn->boosts[i].stat; t.at[i].by = cn->boosts[i].by; }
    boost_mon(E, a, NULL, key, a, &t);
  }
  single_event_fx(E, EV_Use, key, a, -1, NULL, source_effect, RNONE);
  m->used_item = 1;
  m->last_item = (int16_t)ix;
  lose_item(E, a);
  run_event(E, EV_AfterUseItem, a, -1, NULL, relay);
  return true;
}
bool item_take_event(ps_env *E, int owner, int target, int source, int item, const ps_mv *mv) { /* 'itemTakeEvent' */
  const ps_handler *h = item < 0 ? NULL : body_of(E->dx, item_effect(E->dx, item), PFX_Own, EV_TakeItem);
  return !h || truthy(single_body(E, EV_TakeItem, h, KEY(K_ITEM, item), owner, target, source, mv, KEY_NONE, RTEXT(item_sym(E->dx, item))));
}
int take_item(ps_env *E, int a, int source) { /* 'takeItem' */
  int ix = mon_of(E, a)->item;
  if (ix < 0) return TOOK_NONE;
  if (!truthy(run_event(E, EV_TakeItem, a, source < 0 ? a : source, NULL, RTEXT(item_sym(E->dx, ix))))) return TOOK_REFUSED;
  mon_of(E, a)->pending_staleness = STALE_NONE;
  lose_item(E, a);
  single_event(E, EV_End, KEY(K_ITEM, ix), a, -1, NULL, RNONE);
  return ix;
}
void restore_item(ps_env *E, int a, int took) {
  if (took < 0) return;
  mon_of(E, a)->item = (int16_t)took;
  heard_mon(E, a);
}
bool set_item(ps_env *E, int a, int item) { /* 'setItem' */
  ps_mon *m = mon_of(E, a);
  if (m->hp <= 0 || !m->active) return false;
  int old = m->item, order = item < 0 ? 0 : state_order_for(E, a);
  m->pending_staleness = STALE_INTERNAL;
  m->item = (int16_t)item;
  m->item_state = no_state;
  m->item_state.order = order;
  heard_mon(E, a);
  if (old >= 0) single_event(E, EV_End, KEY(K_ITEM, old), a, -1, NULL, RNONE);
  if (item >= 0) single_event(E, EV_Start, KEY(K_ITEM, item), a, -1, NULL, RNONE);
  return true;
}

int get_locked_move(ps_env *E, int a) { /* 'getLockedMove' over 'lockVolatiles' */
  if (!has_vol(E, a, C_LockedMove) && !has_vol(E, a, C_TwoTurnMove) && !has_vol(E, a, C_MustRecharge) && !has_vol(E, a, C_Rollout) && !has_vol(E, a, C_Uproar)) return -1;
  ps_relay r = run_event(E, EV_LockMove, a, -1, NULL, RNONE);
  return r.tag == R_TEXT ? r.i : -1;
}

/* ---- Abilities */
int set_ability_r(ps_env *E, int a, int ability, int source, ps_key eff, bool forme_change, bool transform) { /* 'setAbilityR' */
  ps_mon *m = mon_of(E, a);
  int old = m->ability;
  if (m->hp <= 0 || (!forme_change && (ability_effect(E->dx, ability)->cant_suppress || ability_effect(E->dx, old)->cant_suppress))) return AT_FALSE;
  if (!forme_change && !transform) {
    ps_relay r = run_event_eff(E, eff, EV_SetAbility, a, source, NULL, RTEXT(ability_sym(E->dx, ability)));
    if (!truthy(r)) return r.tag == R_NULL ? AT_NULL : AT_FALSE;
  }
  single_event_fx(E, EV_End, KEY(K_ABILITY, old), a, source, NULL, eff, RNONE);
  int order = state_order_for(E, a);
  m->ability = (int16_t)ability;
  m->ability_state = no_state;
  m->ability_state.order = order;
  heard_mon(E, a);
  if (!transform || old != ability) single_event_fx(E, EV_Start, KEY(K_ABILITY, ability), a, source, NULL, eff, RNONE);
  return AT_OK;
}
int skill_swap_r(ps_env *E, int source, int target) { /* 'skillSwapR' */
  ps_mon *sm = mon_of(E, source), *tm = mon_of(E, target);
  int sa = sm->ability, ta = tm->ability;
  if (sm->fainted || tm->fainted || ability_effect(E->dx, sa)->fail_skill_swap || ability_effect(E->dx, ta)->fail_skill_swap) return AT_FALSE;
  ps_relay rt = run_event(E, EV_SetAbility, target, source, NULL, RTEXT(ability_sym(E->dx, sa)));
  ps_relay rs = truthy(rt) ? run_event(E, EV_SetAbility, source, source, NULL, RTEXT(ability_sym(E->dx, ta))) : rt;
  if (!truthy(rt) || !truthy(rs)) return rt.tag == R_NULL || (truthy(rt) && rs.tag == R_NULL) ? AT_NULL : AT_FALSE;
  single_event(E, EV_End, KEY(K_ABILITY, sa), source, -1, NULL, RNONE);
  single_event(E, EV_End, KEY(K_ABILITY, ta), target, -1, NULL, RNONE);
  int so = state_order_for(E, source);
  sm->ability = (int16_t)ta;
  sm->ability_state = no_state;
  sm->ability_state.order = so;
  heard_mon(E, source);
  int to = state_order_for(E, target);
  tm->ability = (int16_t)sa;
  tm->ability_state = no_state;
  tm->ability_state.order = to;
  heard_mon(E, target);
  sm->volatile_staleness = 0;
  if (PLAYER(source) != PLAYER(target)) tm->volatile_staleness = 1;
  single_event(E, EV_Start, KEY(K_ABILITY, sa), target, -1, NULL, RNONE);
  single_event(E, EV_Start, KEY(K_ABILITY, ta), source, -1, NULL, RNONE);
  return AT_OK;
}
void end_ability_and_item(ps_env *E, int a, bool called_back) { /* 'endAbilityAndItem' */
  const ps_mon *m = mon_of(E, a);
  int ability = m->ability, item = m->item;
  ps_key eff = called_back ? CALLED_BACK : KEY_NONE;
  single_event_fx(E, EV_End, KEY(K_ABILITY, ability), a, -1, NULL, eff, RNONE);
  if (item >= 0) single_event_fx(E, EV_End, KEY(K_ITEM, item), a, -1, NULL, eff, RNONE);
}

/* ---- Trapping */
void set_req_flag(ps_mon *m, uint32_t bits, bool on) { m->hidden = on ? m->hidden | bits : m->hidden & ~bits; }
bool try_trap(ps_env *E, bool hidden, int a) { /* 'tryTrapWith' */
  if (has_type(E, a, TY_Ghost)) return false;
  ps_mon *m = mon_of(E, a);
  if (hidden && m->trapped) return true;
  m->trapped = 1;
  set_req_flag(m, RQ_TRAP_HIDDEN, hidden);
  return true;
}
bool maybe_trap_guard(ps_env *E, int ability, int victim) { /* 'maybeTrapGuard' */
  const ps_mon *m = mon_of(E, victim);
  bool unknown = m->hidden & RQ_TYPE_UNKNOWN;
  if (m->fainted) return false;
  if (ability == AB_shadowtag) return !has_ability(E, victim, AB_shadowtag);
  if (ability == AB_arenatrap) return is_grounded_with(E, unknown, victim);
  if (ability == AB_magnetpull) return unknown || has_type(E, victim, TY_Steel);
  return false;
}
bool check_contact(ps_env *E, const ps_mv *mv, int attacker) { return mv->contact && !has_item(E, attacker, IT_protectivepads); } /* 'checkMoveMakesContact' */

/* ---- Weather, terrain, the field */
bool suppressing_weather(ps_env *E) { /* 'suppressingWeather' */
  for (int p = 0; p < 2; p++) {
    if (!side_of(E, p)->has_active) continue;
    const ps_mon *m = active_mon(E, p);
    if (ability_effect(E->dx, m->ability)->suppress_weather && !m->fainted && !ignoring_ability(E, active_actor(E, p)) && m->ability_state.a != 1) return true;
  }
  return false;
}
int effective_weather(ps_env *E) { return E->b->weather < 0 || suppressing_weather(E) ? -1 : E->b->weather; }
bool is_umbrella_weather(int fc) { return fc == FC_sunnyday || fc == FC_raindance || fc == FC_desolateland || fc == FC_primordialsea; } /* 'dxUmbrellaWeathers' */
int effective_weather_of(ps_env *E, int a) { /* 'effectiveWeatherOf' */
  int w = effective_weather(E);
  if (w >= 0 && mon_of(E, a)->item == IT_utilityumbrella && is_umbrella_weather(w) && has_item(E, a, IT_utilityumbrella)) return -1;
  return w;
}
bool set_weather(ps_env *E, int fc, int source, bool is_ability) { /* 'setWeather' */
  ps_battle *b = E->b;
  if (b->weather == fc) return false;
  int ability = mon_of(E, source)->ability, old = b->weather;
  ps_effect_state old_state = b->weather_state;
  if (!truthy(run_event(E, EV_SetWeather, source, source, NULL, RNONE))) return false;
  ps_key key = KEY(K_WEATHER, fc);
  b->weather = (int16_t)fc;
  b->weather_state = no_state;
  b->weather_state.duration = effect_of(E->dx, key)->duration;
  heard_field(E);
  set_duration_from_callback(E, key, OWN_FIELD, source);
  if (truthy(single_event_fx(E, EV_Start, key, OWN_FIELD, source, NULL, is_ability ? KEY(K_ABILITY, ability) : KEY_NONE, RNONE))) {
    each_event(E, EV_WeatherChange);
    return true;
  }
  b->weather = (int16_t)old;
  b->weather_state = old_state;
  heard_field(E);
  return false;
}
void clear_weather(ps_env *E) {
  ps_battle *b = E->b;
  if (b->weather < 0) return;
  single_event(E, EV_End, KEY(K_WEATHER, b->weather), OWN_FIELD, -1, NULL, RNONE);
  uint8_t has = b->weather_state.has_target;
  b->weather = -1;
  b->weather_state = no_state;
  b->weather_state.has_target = has;
  heard_field(E);
  each_event(E, EV_WeatherChange);
}
bool set_terrain(ps_env *E, int fc, int source, ps_key eff) { /* 'setTerrainFx' */
  ps_battle *b = E->b;
  if (b->terrain == fc) return false;
  int old = b->terrain;
  ps_effect_state old_state = b->terrain_state;
  ps_key key = KEY(K_TERRAIN, fc);
  b->terrain = (int16_t)fc;
  b->terrain_state = no_state;
  b->terrain_state.duration = effect_of(E->dx, key)->duration;
  heard_field(E);
  set_duration_from_callback(E, key, OWN_FIELD, source);
  if (truthy(single_event_fx(E, EV_Start, key, OWN_FIELD, source, NULL, eff, RNONE))) {
    each_event(E, EV_TerrainChange);
    return true;
  }
  b->terrain = (int16_t)old;
  b->terrain_state = old_state;
  heard_field(E);
  return false;
}
void clear_terrain(ps_env *E) {
  ps_battle *b = E->b;
  if (b->terrain < 0) return;
  single_event(E, EV_End, KEY(K_TERRAIN, b->terrain), OWN_FIELD, -1, NULL, RNONE);
  uint8_t has = b->terrain_state.has_target;
  b->terrain = -1;
  b->terrain_state = no_state;
  b->terrain_state.has_target = has;
  heard_field(E);
  each_event(E, EV_TerrainChange);
}
bool add_pseudo_weather(ps_env *E, int fc, int source) { /* 'addPseudoWeather' */
  ps_battle *b = E->b;
  ps_key key = KEY(K_PSEUDO, fc);
  const ps_effect *cn = effect_of(E->dx, key);
  if (has_pseudo(E, fc)) {
    const ps_handler *h = body_of(E->dx, cn, PFX_Field, EV_Restart);
    return h && truthy(single_body(E, EV_Restart, h, key, OWN_FIELD, holder_of(E, OWN_FIELD), source, NULL, KEY_NONE, RNONE));
  }
  push_entry(E, b->pseudo, &b->n_pseudo, PS_MAX_PSEUDO, fc, 0, cn->duration);
  heard_field(E);
  set_duration_from_callback(E, key, OWN_FIELD, source);
  if (truthy(single_event(E, EV_Start, key, OWN_FIELD, source, NULL, RNONE))) {
    run_event_eff(E, key, EV_PseudoWeatherChange, source, source, NULL, RNONE);
    return true;
  }
  drop_entry(b->pseudo, &b->n_pseudo, fc);
  heard_field(E);
  return false;
}
void remove_pseudo_weather(ps_env *E, int fc) {
  if (!has_pseudo(E, fc)) return;
  single_event(E, EV_End, KEY(K_PSEUDO, fc), OWN_FIELD, -1, NULL, RNONE);
  drop_entry(E->b->pseudo, &E->b->n_pseudo, fc);
  heard_field(E);
}
bool add_side_condition(ps_env *E, int p, int fc, int source) { /* 'addSideCondition' */
  ps_side *s = side_of(E, p);
  ps_key key = KEY(K_SIDE, fc);
  const ps_effect *cn = effect_of(E->dx, key);
  if (entry(s->conds, s->n_conds, fc)) {
    const ps_handler *h = body_of(E->dx, cn, PFX_Side, EV_Restart);
    return h && truthy(single_body(E, EV_Restart, h, key, OWN_SIDE(p), active_actor(E, p), source, NULL, KEY_NONE, RNONE));
  }
  push_entry(E, s->conds, &s->n_conds, PS_MAX_SIDE_CONDS, fc, E->b->effect_order++, cn->duration);
  heard_side(E, p);
  set_duration_from_callback(E, key, OWN_SIDE(p), source);
  if (truthy(single_event(E, EV_Start, key, OWN_SIDE(p), source, NULL, RNONE))) {
    run_event_side(E, key, EV_SideConditionStart, p, source, RNONE);
    return true;
  }
  drop_entry(s->conds, &s->n_conds, fc);
  heard_side(E, p);
  return false;
}
bool remove_side_condition(ps_env *E, int p, int fc) { /* 'removeSideCondition' */
  ps_side *s = side_of(E, p);
  if (!entry(s->conds, s->n_conds, fc)) return false;
  single_event(E, EV_End, KEY(K_SIDE, fc), OWN_SIDE(p), -1, NULL, RNONE);
  drop_entry(s->conds, &s->n_conds, fc);
  heard_side(E, p);
  return true;
}
bool add_slot_condition(ps_env *E, int p, int fc, int source) { /* 'addSlotCondition' */
  ps_side *s = side_of(E, p);
  ps_key key = KEY(K_SLOT, fc);
  const ps_effect *cn = effect_of(E->dx, key);
  if (entry(s->slot_conds, s->n_slot_conds, fc)) {
    const ps_handler *h = body_of(E->dx, cn, PFX_Own, EV_Restart);
    return h && truthy(single_body(E, EV_Restart, h, key, OWN_SLOT(p), active_actor(E, p), source, NULL, KEY_NONE, RNONE));
  }
  push_entry(E, s->slot_conds, &s->n_slot_conds, PS_MAX_SLOT_CONDS, fc, E->b->effect_order++, cn->duration);
  heard_slot(E, p);
  if (truthy(single_event(E, EV_Start, key, OWN_SLOT(p), source, NULL, RNONE))) return true;
  drop_entry(s->slot_conds, &s->n_slot_conds, fc);
  heard_slot(E, p);
  return false;
}
static void future_move_end(ps_env *E, int p, int code) { /* 'futureMoveEnd' */
  int target = active_actor(E, p), source = code % 16;
  if (mon_of(E, target)->fainted || target == source) return;
  ps_mv hit = E->dx->moves[code >= 16 ? MV_doomdesire : MV_futuresight];
  hit.effect = -1;
  hit.ignore_immunity = false;
  hit.infiltrates = has_ability(E, source, AB_infiltrator);
  if (has_ability(E, source, AB_normalize)) hit.type = TY_Normal;
  future_hit(E, source, target, &hit);
  if (mon_of(E, source)->active && has_item(E, source, IT_lifeorb)) single_event(E, EV_AfterMoveSecondarySelf, KEY(K_ITEM, IT_lifeorb), source, target, &hit, RNONE);
  E->b->active_move.present = 0;
  check_win(E, -1);
}
bool remove_slot_condition(ps_env *E, int p, int fc, bool future_hits) { /* 'removeSlotConditionWith' */
  ps_side *s = side_of(E, p);
  const ps_effect_state *st = entry(s->slot_conds, s->n_slot_conds, fc);
  if (!st) return false;
  ps_key key = KEY(K_SLOT, fc);
  const ps_handler *h = body_of(E->dx, effect_of(E->dx, key), PFX_Own, EV_End);
  if (h && h->body == BODY_NATIVE && h->a == N_FutureMoveEnd) { if (future_hits) future_move_end(E, p, st->b); }
  else single_event(E, EV_End, key, OWN_SLOT(p), -1, NULL, RNONE);
  drop_entry(s->slot_conds, &s->n_slot_conds, fc);
  heard_slot(E, p);
  return true;
}
bool future_sight_try(ps_env *E, int user, int target, const ps_mv *mv) { /* 'futureSightTry' */
  int p = PLAYER(target);
  if (!add_slot_condition(E, p, FC_futuremove, user)) return false;
  ps_effect_state *st = owner_state(E, OWN_SLOT(p), KEY(K_SLOT, FC_futuremove));
  if (st) st->b = user + (mv->ix == MV_doomdesire ? 16 : 0);
  return true;
}

/* ---- Hit points, stats, speed */
bool is_immune_ev(ps_env *E, int a, int type) { /* 'isImmuneEv', 'runImmunityMsg' */
  if (type < 0) return false;
  bool negate = !truthy(run_event(E, EV_NegateImmunity, a, -1, NULL, RTEXT(E->dx->type_syms[type])));
  return is_immune_neg(E, negate, a, type);
}
int get_weight(ps_env *E, int a) { /* 'getWeight' */
  int w = E->dx->species[mon_of(E, a)->species].weight;
  ps_relay r = run_event(E, EV_ModifyWeight, a, -1, NULL, RINT(w));
  return max_i(1, r.tag == R_INT ? r.i : w);
}
void heal_mon(ps_env *E, int a, int amount) {
  ps_mon *m = mon_of(E, a);
  if (amount > 0 && m->hp > 0 && m->hp < m->max_hp) m->hp = (int16_t)min_i(m->max_hp, m->hp + amount);
}
bool battle_heal(ps_env *E, int target, int source, const ps_mv *mv, ps_key cause, int amount) { /* 'battleHeal' */
  ps_relay r = run_event_eff(E, cause, EV_TryHeal, target, source, mv, RINT(amount));
  if (!truthy(r)) return false;
  int n = r.tag == R_INT ? r.i : amount;
  const ps_mon *m = mon_of(E, target);
  if (m->hp <= 0 || !m->active || m->hp >= m->max_hp) return false;
  int healed = min_i(n, m->max_hp - m->hp);
  heal_mon(E, target, n);
  run_event_eff(E, cause, EV_Heal, target, source, mv, RINT(healed));
  return true;
}
int move_priority_event(ps_env *E, int user, int target, const ps_mv *mv) { /* 'movePriorityEvent' */
  int single = mv->priority;
  if (move_native(E, mv, EV_ModifyPriority) == N_GrassyGlidePriority && effective_terrain(E) == FC_grassyterrain && is_grounded(E, user)) single++;
  ps_relay r = run_event(E, EV_ModifyPriority, user, target, mv, RINT(single));
  return r.tag == R_INT ? r.i : single;
}
int modify_boost_heard(ps_env *E, int a, int stat, int stage) { /* 'modifyBoost', when something hears it */
  ps_boosts t = one_boost(stat, stage);
  ps_relay r = run_event(E, EV_ModifyBoost, a, -1, NULL, (ps_relay){R_BOOSTS, 0, &t});
  if (r.tag == R_BOOSTS) {
    const ps_boosts *q = r.p;
    for (int i = 0; i < q->n; i++) if (q->at[i].stat == stat) return q->at[i].by;
  }
  return stage;
}
int get_action_speed(ps_env *E, int a) { /* 'getActionSpeed' */
  const ps_mon *m = mon_of(E, a);
  int v = boosted_stat(m->stats[S_SPE], modify_boost(E, a, S_SPE, m->boosts[S_SPE]));
  ps_relay r = run_event(E, EV_ModifySpe, a, -1, NULL, RINT(v));
  if (r.tag == R_INT) v = r.i;
  v = min_i(10000, v);
  if (E->b->n_pseudo && has_pseudo(E, FC_trickroom)) v = 10000 - v;
  return v & 0x1fff;
}
void update_speed_all(ps_env *E) {
  int at[2], n = get_all_active(E, false, at);
  for (int i = 0; i < n; i++) {
    int s = get_action_speed(E, at[i]);
    mon_of(E, at[i])->speed = s;
  }
}

bool boost_mon(ps_env *E, int source, const ps_mv *mv, ps_key cause, int a, const ps_boosts *changes) { /* 'boostMon' */
  ps_mon *m = mon_of(E, a);
  if (m->hp <= 0 || !m->active || side_of(E, !PLAYER(a))->left == 0) return false;
  ps_boosts t = *changes, capped = {.n = 0};
  ps_relay r = run_event_eff(E, cause, EV_ChangeBoost, a, source, mv, (ps_relay){R_BOOSTS, 0, &t});
  if (r.tag == R_BOOSTS) {
    const ps_boosts *q = r.p;
    for (int i = 0; i < q->n; i++)
      if (q->at[i].by) {
        int cur = m->boosts[q->at[i].stat];
        capped.at[capped.n].stat = q->at[i].stat;
        capped.at[capped.n++].by = (int8_t)(clamp_stage(cur + q->at[i].by) - cur);
      }
  }
  r = run_event_eff(E, cause, EV_TryBoost, a, source, mv, (ps_relay){R_BOOSTS, 0, &capped});
  if (r.tag != R_BOOSTS) capped.n = 0;
  else if (r.p != &capped) capped = *(ps_boosts *)r.p;
  bool success = false;
  for (int i = 0; i < capped.n; i++) {
    int s = capped.at[i].stat, cur = m->boosts[s], delta = clamp_stage(cur + capped.at[i].by) - cur;
    m->boosts[s] = (int8_t)(cur + delta);
    if (!delta) continue;
    success = true;
    ps_boosts one = one_boost(s, capped.at[i].by);
    run_event_eff(E, cause, EV_AfterEachBoost, a, source, mv, (ps_relay){R_BOOSTS, 0, &one});
  }
  ps_boosts after = capped;
  run_event_eff(E, cause, EV_AfterBoost, a, source, mv, (ps_relay){R_BOOSTS, 0, &after});
  if (success)
    for (int i = 0; i < capped.n; i++) {
      if (capped.at[i].by > 0) m->stats_raised = 1;
      if (capped.at[i].by < 0) m->stats_lowered = 1;
    }
  return success;
}

void apply_damage(ps_env *E, int a, int source, ps_key eff, int d) { /* 'applyDamage' */
  ps_mon *m = mon_of(E, a);
  if (m->hp <= 0 || d <= 0) return;
  if (m->hp - d > 0) { m->hp = (int16_t)(m->hp - d); return; }
  ps_battle *b = E->b;
  if (!m->fainted && !m->faint_queued) {
    PS_LIMIT(E, b->n_faints < PS_MAX_FAINTS);
    b->faints[b->n_faints++] = (ps_faint){.effect = eff, .target = (int8_t)a, .source = (int8_t)source};
  }
  m->hp = 0;
  m->switch_flag = SW_NONE;
  m->faint_queued = 1;
}
void direct_damage(ps_env *E, int a, int source, ps_key eff, int d) { apply_damage(E, a, source, eff, d); } /* 'directDamage' */
int damage_mon(ps_env *E, int target, int source, const ps_mv *mv, ps_key cause, int amount) { /* 'damageMon' */
  ps_mon *m = mon_of(E, target);
  if (m->hp <= 0) return 0;
  if (!m->active) return DMG_NONE;
  if (amount != 0) amount = max_i(1, amount);
  if (KEY_KIND(cause) == K_WEATHER && !run_status_immunity(E, target, effect_of(E->dx, cause)->sym)) return 0;
  int hp = m->hp;
  ps_relay r = run_event_full(E, false, true, cause, EV_Damage, target, source, mv, RINT(amount), NULL);
  int v = r.tag == R_INT ? r.i : amount;
  /* an integer relay stands even when it is 0 */
  if (r.tag != R_INT && !truthy(r)) return DMG_NONE;
  int requested = v == 0 ? 0 : max_i(1, v), dealt = min_i(requested, hp);
  apply_damage(E, target, source, cause, requested);
  if (dealt) m->hurt_this_turn = (int16_t)max_i(0, hp - dealt);
  return dealt;
}

/* ---- Formes */
static void know_type(ps_mon *m) { m->hidden &= ~(uint32_t)RQ_TYPE_UNKNOWN; } /* 'knowType' */
void set_species_mon(ps_env *E, int a, int species) { /* 'setSpeciesMon' */
  ps_mon *m = mon_of(E, a);
  const ps_species *sp = &E->dx->species[species];
  know_type(m);
  m->apparent_type = -1;
  m->species = (int16_t)species;
  m->type1 = sp->type1;
  m->type2 = sp->type2;
  m->added_type = TY_NONE;
  spread_stats(E, &side_of(E, PLAYER(a))->spreads[a & 7], m->level, species, NULL, m->base_stats);
  memcpy(m->stats, m->base_stats, sizeof m->stats);
  m->speed = m->base_stats[S_SPE];
}
void update_max_hp(ps_env *E, int a) { /* 'updateMaxHpMon' */
  ps_mon *m = mon_of(E, a);
  int hp;
  uint16_t stats[5];
  spread_stats(E, &side_of(E, PLAYER(a))->spreads[a & 7], m->level, m->species, &hp, stats);
  if (hp == m->max_hp) return;
  m->hp = (int16_t)(m->hp <= 0 ? 0 : max_i(1, hp - (m->max_hp - m->hp)));
  m->max_hp = (int16_t)hp;
}
void revert_forme(ps_env *E, int a) { /* 'revertForme' */
  ps_mon *m = mon_of(E, a);
  if (m->species != m->base_species) { set_species_mon(E, a, m->base_species); return; }
  const ps_species *sp = &E->dx->species[m->species];
  know_type(m);
  m->apparent_type = -1;
  m->type1 = sp->type1;
  m->type2 = sp->type2;
  m->added_type = TY_NONE;
  memcpy(m->stats, m->base_stats, sizeof m->stats);
  m->speed = m->base_stats[S_SPE];
}
void revert_ability(ps_mon *m) { /* 'revertAbility' */
  if (m->ability == m->base_ability) return;
  int order = m->ability_state.order;
  m->ability = m->base_ability;
  m->ability_state = no_state;
  m->ability_state.order = order;
}
void regress_forme(ps_env *E, int a) { /* 'regressForme' */
  ps_mon *m = mon_of(E, a);
  bool regress = (m->forme_flags & FORME_REGRESSION) && !m->transformed;
  if (regress) {
    int to = E->dx->species[m->base_species].battle_only;
    m->forme_flags &= (uint16_t)~FORME_REGRESSION;
    if (to >= 0) m->base_species = (int16_t)to;
    m->base_ability = m->set_ability;
  }
  revert_ability(m);
}
void forme_change(ps_env *E, int a, int species, ps_key source, bool permanent) { /* 'formeChangeWith' */
  ps_mon *m = mon_of(E, a);
  set_species_mon(E, a, species);
  if (permanent) {
    if (source == KEY_NONE || KEY_KIND(source) == K_ITEM) m->forme_flags |= FORME_REGRESSION;
    m->base_species = (int16_t)species;
    update_max_hp(E, a);
    int ab = E->dx->species[species].ability0;
    bool keeps = KEY_KIND(source) == K_ABILITY && (KEY_ID(source) == AB_disguise || KEY_ID(source) == AB_iceface);
    if (!keeps && ab >= 0) {
      if (source != KEY_NONE || !ability_effect(E->dx, m->ability)->cant_suppress) set_ability_r(E, a, ab, -1, KEY_NONE, true, false);
      m->base_ability = (int16_t)ab;
    }
  }
  if (m->terastallized) m->apparent_type = (int16_t)apparent_code(m->tera_type, TY_NONE);
}
void restore_move_slots(ps_env *E, int a) { /* 'restoreMoveSlots' over 'baseMoveSlotsOf' */
  ps_mon *m = mon_of(E, a);
  if (!m->n_base_moves && !m->mimic_mask) return;
  if (m->transformed) { memcpy(m->moves, m->base_moves, sizeof m->moves); m->n_moves = m->n_base_moves; }
  else for (int i = 0; i < m->n_moves; i++) if (m->mimic_mask >> i & 1) m->moves[i] = m->base_moves[i];
  m->n_base_moves = 0;
  m->mimic_mask = 0;
}
void clear_volatile_turn_state(ps_env *E, int a) { /* 'clearVolatileTurnState' */
  ps_mon *m = mon_of(E, a);
  restore_move_slots(E, a);
  m->move_this_turn = m->move_last_turn = MR_UNDEFINED;
  ps_side *s = side_of(E, PLAYER(a));
  if (s->att_owner == (a & 7)) s->n_attackers = s->n_forgotten = s->forgotten_before = 0;
  m->newly_switched = 1;
  m->volatile_staleness = 0;
  m->hurt_this_turn = -1;
  m->transformed = 0;
  m->no_tera = 0;
  m->hidden = 0;
}
static bool sworn_species(int base) { return base == SP_ogerpon || base == SP_terapagos; } /* "Ogerpon", "Terapagos" */
bool transform_into(ps_env *E, int self, int target, ps_key eff) { /* 'transformInto' */
  ps_mon *m = mon_of(E, self), *t = mon_of(E, target);
  int base = E->dx->species[t->species].base_species;
  if (t->fainted || m->illusion != -1 || t->illusion != -1 || has_vol(E, target, C_Substitute) || t->transformed || m->transformed || t->species == SP_eternatuseternamax ||
      (sworn_species(base) && (m->terastallized || t->terastallized)) || is_stellar(E, self))
    return false;
  int8_t types[2];
  mon_types_base(E, target, types);
  int ability = t->ability;
  bool focus = has_vol(E, target, C_FocusEnergy);
  ps_move_slot kept[PS_MOVES];
  uint16_t base_stats[5];
  memcpy(kept, m->moves, sizeof kept);
  for (int i = 0; i < m->n_moves; i++) if (m->mimic_mask >> i & 1) kept[i] = m->base_moves[i];
  int n_kept = m->n_moves;
  memcpy(base_stats, m->base_stats, sizeof base_stats);
  set_species_mon(E, self, t->species);
  memcpy(m->base_stats, base_stats, sizeof base_stats);
  set_req_flag(m, RQ_TYPE_UNKNOWN, !m->terastallized);
  m->hidden &= ~255u;
  m->transformed = 1;
  memcpy(m->base_moves, kept, sizeof kept);
  m->n_base_moves = (uint8_t)n_kept;
  m->mimic_mask = 0;
  m->times_attacked = t->times_attacked;
  m->type1 = types[0];
  m->type2 = types[1];
  m->added_type = t->added_type;
  memcpy(m->stats, t->stats, sizeof m->stats);
  memcpy(m->boosts, t->boosts, sizeof m->boosts);
  memset(m->moves, 0, sizeof m->moves);
  m->n_moves = t->n_moves;
  for (int i = 0; i < t->n_moves; i++) {
    uint8_t pp = (uint8_t)min_i(5, E->dx->moves[t->moves[i].move].pp);
    m->moves[i] = (ps_move_slot){.move = t->moves[i].move, .pp = pp, .max_pp = pp};
  }
  m->apparent_type = m->terastallized ? (int16_t)apparent_code(m->tera_type, TY_NONE) : t->apparent_type;
  remove_volatile(E, self, C_FocusEnergy);
  if (focus) {
    if (eff == KEY_NONE) add_volatile(E, self, C_FocusEnergy, -1, &E->dx->moves[MV_transform], MOVE_CAUSE);
    else add_volatile(E, self, C_FocusEnergy, -1, NULL, eff);
  }
  set_ability_r(E, self, ability, self, KEY_NONE, true, true);
  if (sworn_species(base) && !side_of(E, PLAYER(self))->tera_used) m->no_tera = 1;
  return true;
}
void illusion_before_switch_in(ps_env *E, int a) { /* 'illusionBeforeSwitchIn' */
  const ps_side *s = side_of(E, PLAYER(a));
  ps_mon *m = mon_of(E, a);
  m->illusion = -1;
  for (int i = s->n_mons - 1; i >= 1; i--) {
    const ps_mon *o = &s->mons[s->slots[i]];
    if (o->fainted) continue;
    if (!m->terastallized || !sworn_species(E->dx->species[o->species].base_species)) m->illusion = s->slots[i];
    return;
  }
}
void battle_start_species(ps_env *E, int a) { /* 'battleStartSpecies' */
  ps_mon *m = mon_of(E, a);
  int to, move;
  if (m->species == SP_zacian && m->item == IT_rustedsword) { to = SP_zaciancrowned; move = MV_behemothblade; }
  else if (m->species == SP_zamazenta && m->item == IT_rustedshield) { to = SP_zamazentacrowned; move = MV_behemothbash; }
  else return;
  set_species_mon(E, a, to);
  m->base_species = (int16_t)to;
  int ab = E->dx->species[to].ability0;
  if (ab >= 0) {
    set_ability_r(E, a, ab, -1, KEY_NONE, true, false);
    m->base_ability = (int16_t)ab;
  }
  const ps_mv *md = &E->dx->moves[move];
  uint8_t pp = (uint8_t)(md->no_pp_boosts ? md->pp : md->pp * 8 / 5);
  for (int i = 0; i < m->n_moves; i++)
    if (m->moves[i].move == MV_ironhead) { m->moves[i] = (ps_move_slot){.move = (int16_t)move, .pp = pp, .max_pp = pp}; break; }
}

/* ---- Fainting */
void ps_win(ps_env *E, int player) { /* 'win' */
  if (E->b->result) return;
  E->b->result = (uint8_t)(player < 0 ? 3 : player + 1);
  E->b->request = REQ_NONE;
}
bool check_win(ps_env *E, int faint) { /* 'checkWin' */
  int l0 = side_of(E, 0)->left, l1 = side_of(E, 1)->left;
  if (l0 && l1) return false;
  ps_win(E, !l0 && !l1 ? (faint < 0 ? -1 : PLAYER(faint)) : l1 ? 1 : 0);
  return true;
}
void resolve_faints(ps_env *E, bool check_if_none, bool check) { /* 'resolveFaints' */
  ps_battle *b = E->b;
  if (b->result) return;
  int entries = b->n_faints;
  if (!entries) {
    if (check_if_none) check_win(E, -1);
    return;
  }
  bool forced = false;
  ps_faint fd = {0};
  while (b->n_faints) {
    int left = b->n_faints;
    fd = b->faints[0];
    memmove(&b->faints[0], &b->faints[1], sizeof b->faints[0] * (size_t)(left - 1));
    b->n_faints--;
    int a = fd.target;
    ps_mon *m = mon_of(E, a);
    ps_side *s = side_of(E, PLAYER(a));
    if (m->fainted) continue;
    if (s->left > 0) s->left--;
    if (s->total_fainted < 100) s->total_fainted++;
    run_event_eff(E, fd.effect, EV_Faint, a, fd.source, NULL, RNONE);
    end_ability_and_item(E, a, false);
    remove_linked_volatiles(E, a);
    bool regressed = m->forme_flags & FORME_REGRESSION;
    memset(m->boosts, 0, sizeof m->boosts);
    clear_volatiles(E, a);
    m->last_move = m->last_move_used = -1;
    m->last_move_used_type = TY_NONE;
    m->fainted = 1;
    m->active = 0;
    m->terastallized = 0;
    regress_forme(E, a);
    revert_forme(E, a);
    if (m->item == IT_boosterenergy && m->item_state.a == 1) m->item_state.a = -1; /* 'clearItemStarted' */
    clear_volatile_turn_state(E, a);
    m->illusion = -1;
    if (regressed) update_max_hp(E, a);
    heard_mon(E, a);
    s->fainted_this_turn = (int8_t)(a & 7);
    forced |= b->n_faints >= left;
  }
  if ((check || forced) && check_win(E, fd.target)) return;
  run_event_eff(E, fd.effect, EV_AfterFaint, fd.target, fd.source, NULL, RINT(entries));
}

/* ---- A move's own end */
#define CRASH_CAUSE(mv) KEY(K_CRASH, (mv)->ix)
void move_fail(ps_env *E, int user, const ps_mv *mv) { /* 'moveFail' */
  int hp = mon_of(E, user)->max_hp;
  switch (move_native(E, mv, EV_MoveFail)) {
    case N_CrashMoveFail: damage_mon(E, user, user, NULL, CRASH_CAUSE(mv), max_i(1, hp / 2)); break;
    case N_SteelBeamMoveFail: if (mv->hits == HITS_ONE) damage_mon(E, user, user, NULL, CRASH_CAUSE(mv), max_i(1, (2 * hp + 2) / 4)); break;
    default: break;
  }
}
void move_after_move(ps_env *E, int user, int target, const ps_mv *mv) { /* 'moveAfterMove' */
  switch (move_native(E, mv, EV_AfterMove)) {
    case N_BeakBlastAfterMove: remove_volatile_end(E, user, C_BeakBlast); break;
    case N_SpitUpAfterMove: remove_volatile_end(E, user, C_Stockpile); break;
    case N_SparklingAriaAfterMove:
      if (mon_of(E, user)->fainted || mv->has_sheer_force) {
        int at[2], n = get_all_active(E, false, at);
        for (int i = 0; i < n; i++) remove_volatile(E, at[i], C_SparklingAria);
      } else if (mon_of(E, target)->active && mon_of(E, target)->hp > 0 && has_vol(E, target, C_SparklingAria)) {
        remove_volatile(E, target, C_SparklingAria);
        if (mon_of(E, target)->status == ST_BRN) cure_status(E, target);
      }
      break;
    default: break;
  }
}
void move_after_secondary_self(ps_env *E, int user, int target, const ps_mv *mv) { /* 'moveAfterSecondarySelf' */
  const ps_mon *m = mon_of(E, user);
  switch (move_native(E, mv, EV_AfterMoveSecondarySelf)) {
    case N_RelicSongAfterMoveSecondarySelf:
      if (E->dx->species[m->base_species].base_species == SP_meloetta && !m->transformed)
        forme_change(E, user, m->species == SP_meloettapirouette ? SP_meloetta : SP_meloettapirouette, MOVE_CAUSE, false);
      break;
    case N_FellStingerAfterMoveSecondarySelf:
      if (mon_of(E, target)->fainted || mon_of(E, target)->hp <= 0) boost_one(E, user, mv, MOVE_CAUSE, user, S_ATK, 3);
      break;
    default: break;
  }
}
