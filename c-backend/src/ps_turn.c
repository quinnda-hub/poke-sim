/* The turn: Engine.Turn. Comments name the Haskell function each part ports; the event points and their order are Showdown's and may not change. */
#include "ps_internal.h"

static const ps_effect_state no_state = {.a = -1, .b = -1};
static inline const ps_mv *move_data(ps_env *E, int ix) { return &E->dx->moves[ix]; }
static inline int round_div(int n, int d) { return (2 * n + d) / (2 * d); } /* 'roundDiv' */
static inline int from_relay(int dflt, ps_relay r) { return r.tag == R_INT ? r.i : dflt; }
static inline bool is_false(ps_relay r) { return r.tag == R_BOOL && !r.i; }

/* where the use of a move comes from, for the PP: 'PPSource'; a move that another called is PP_OF + the caller */
enum { PP_OWN = -1, PP_LOCKED = -2, PP_DANCER = -3, PP_BOUNCE = -4, PP_OF = 0 };

static bool use_move(ps_env *E, int pp, int user, int target, const ps_mv *mv0);
static bool use_move_hit(ps_env *E, int user, int target, ps_mv *mv);
static void switch_in(ps_env *E, int how, int src, int p, int target);
static void run_switch(ps_env *E, int first);

static void set_active_move(ps_env *E, int user, const ps_mv *mv) { /* 'setActiveMove' */
  E->b->active_move = (ps_active_move){.user = (int8_t)user, .present = 1, .ignore_ability = mv->ignore_ability, .has_sheer_force = mv->has_sheer_force,
                                       .external = mv->external, .type = mv->type, .move = mv->ix};
}
static void clear_active_move(ps_env *E) { /* 'clearActiveMove' */
  ps_battle *b = E->b;
  if (!b->active_move.present) return;
  b->active_move.present = 0;
  b->last_move = b->active_move.move;
}
static inline void clear_active_move_failed(ps_env *E) { E->b->active_move.present = 0; }
static inline void set_move_result(ps_env *E, int a, int r) { mon_of(E, a)->move_this_turn = (uint8_t)r; }

/* ---- Switching */
enum { HOW_SWITCH, HOW_INSTA, HOW_DRAG };

static void copy_volatiles(ps_env *E, bool shed, int old, int new) { /* 'copyVolatileFrom': Baton Pass, Shed Tail */
  ps_side *s = side_of(E, PLAYER(old));
  ps_mon *o = mon_of(E, old), *m = mon_of(E, new);
  int n = 0;
  s->volatile_ids[0] = s->volatile_ids[1] = 0;
  if (s->vol_owner == (old & 7))
    for (int i = 0; i < s->n_volatiles; i++) {
      int c = s->volatiles[i].id;
      if (shed ? c != C_Substitute : E->dx->effects[c].no_copy) continue;
      s->volatiles[n] = s->volatiles[i];
      s->volatiles[n++].order = 0;
      s->volatile_ids[c >> 6] |= 1ULL << (c & 63);
    }
  s->n_volatiles = (uint8_t)n;
  s->vol_owner = (int8_t)(new & 7);
  if (!shed) memcpy(m->boosts, o->boosts, sizeof m->boosts);
  heard_mon(E, new);
  if (has_vol(E, new, C_PowerTrick)) { uint16_t t = m->stats[S_ATK]; m->stats[S_ATK] = m->stats[S_DEF]; m->stats[S_DEF] = t; }
  if (has_vol(E, new, C_GastroAcid) && ability_effect(E->dx, m->ability)->cant_suppress) remove_volatile_end(E, new, C_GastroAcid);
}

static void leave_field(ps_env *E, int o, int how, int src, int tgt) { /* what 'switchInWith' does to the Pokemon that leaves alive */
  ps_mon *m = mon_of(E, o);
  if (how == HOW_SWITCH) { clear_active_move(E); each_event(E, EV_Update); }
  run_event(E, EV_SwitchOut, o, -1, NULL, RNONE);
  int8_t illusion = m->illusion;
  end_ability_and_item(E, o, true);
  remove_linked_volatiles(E, o);
  m->illusion = illusion;
  if (src == MV_batonpass || src == MV_shedtail) copy_volatiles(E, src == MV_shedtail, o, tgt);
  memset(m->boosts, 0, sizeof m->boosts);
  clear_volatiles(E, o);
  m->last_move = m->last_move_used = -1;
  m->last_move_used_type = TY_NONE;
  m->switch_flag = SW_NONE;
  m->force_switch = 0;
  revert_ability(m);
  revert_forme(E, o);
  if (m->item == IT_boosterenergy && m->item_state.a == 1) m->item_state.a = -1; /* 'clearItemStarted' */
  clear_volatile_turn_state(E, o);
  cancel_actions(E, o);
}

static void switch_in(ps_env *E, int how, int src, int p, int target) { /* 'switchInWith' */
  ps_battle *b = E->b;
  ps_side *s = side_of(E, p);
  int tgt = ACTOR(p, target), old = s->has_active ? active_actor(E, p) : -1;
  ps_mon *t = mon_of(E, tgt);
  if (t->active) return;
  if (old >= 0) {
    ps_mon *m = mon_of(E, old);
    if (m->hp > 0) leave_field(E, old, how, src, tgt);
    m->used_item = m->stats_raised = m->stats_lowered = 0;
    m->active = 0;
    if (m->fainted) m->status = ST_NONE;
    heard_mon(E, old);
    if (s->att_owner == (old & 7) && s->n_attackers) {
      PS_LIMIT(E, s->n_attackers == 1);
      m->has_killer = 1;
      m->killer = s->attackers[0];
      s->n_attackers = s->n_forgotten = s->forgotten_before = 0;
    }
    for (int i = 1; i < s->n_mons; i++) if (s->slots[i] == target) { s->slots[i] = s->slots[0]; s->slots[0] = (int8_t)target; break; }
  }
  t->active_move_actions = 0;
  t->active = 1;
  t->active_turns = 0;
  for (int i = 0; i < t->n_moves; i++) t->moves[i].used = 0;
  s->has_active = 1;
  take_killer(s, target);
  t->ability_state = t->item_state = no_state;
  t->ability_state.order = b->effect_order++;
  if (t->item >= 0) t->item_state.order = b->effect_order++;
  heard_reach(E, p);
  if (has_ability(E, tgt, AB_illusion)) illusion_before_switch_in(E, tgt);
  if (how == HOW_DRAG) { run_switch(E, tgt); return; }
  t->speed = get_action_speed(E, tgt);
  ps_action ac = {.kind = A_RUNSWITCH, .actor = (int8_t)tgt, .source = -1};
  resolve_action(E, &ac);
  insert_choice(E, ac);
}

static void run_switch(ps_env *E, int first) { /* 'runSwitch' */
  ps_battle *b = E->b;
  int in[2] = {first, -1}, n_in = 1, at[2], n;
  while (b->n_queue && b->queue[0].kind == A_RUNSWITCH) {
    PS_LIMIT(E, n_in < 2);
    in[n_in++] = b->queue[0].actor;
    queue_drop(b, 0);
  }
  n = get_all_active(E, true, at);
  speed_sort_actors(E, at, n);
  b->n_speed_order = (uint8_t)n;
  for (int i = 0; i < n; i++) b->speed_order[i] = (int8_t)PLAYER(at[i]);
  field_event(E, EV_SwitchIn, in[0], in[1]);
}

static void drag_in(ps_env *E, int p) { /* 'dragIn' */
  const ps_side *s = side_of(E, p);
  int cands[PS_TEAM], n = 0;
  if (s->left) for (int i = 1; i < s->n_mons; i++) if (switch_candidate(E->b, p, s->slots[i])) cands[n++] = s->slots[i];
  if (!n) return;
  int target = cands[roll(E, 0, n)], old = active_actor(E, p);
  if (mon_of(E, old)->hp > 0 && truthy(run_event(E, EV_DragOut, old, -1, NULL, RNONE))) switch_in(E, HOW_DRAG, -1, p, target);
}
static void phazing(ps_env *E) { /* 'phazing' */
  for (int p = 0; p < 2; p++) {
    if (!side_of(E, p)->has_active) continue;
    ps_mon *m = active_mon(E, p);
    if (!m->force_switch) continue;
    if (m->hp > 0) drag_in(E, p);
    m->force_switch = 0;
  }
}

/* ---- The hit */
static void set_self_switch(ps_env *E, int user, const ps_mv *mv) { /* 'setSelfSwitchFlag' */
  bool revive = mv->ix == MV_revivalblessing;
  ps_mon *m = mon_of(E, user);
  if (m->hp <= 0 || !(revive || can_switch(E->b, PLAYER(user)) > 0)) return;
  m->switch_flag = revive ? SW_REVIVE : SW_MOVE;
  m->switch_move = revive ? 0 : mv->ix;
}
static void force_switch_step(ps_env *E, int user, int target, const ps_mv *mv) { /* 'forceSwitchStep' */
  if (!mv->force_switch || mon_of(E, target)->hp <= 0 || mon_of(E, user)->hp <= 0 || !can_switch(E->b, PLAYER(target))) return;
  if (truthy(run_event(E, EV_DragOut, target, user, mv, RNONE))) mon_of(E, target)->force_switch = 1;
}
static ps_boosts boosts_of(const ps_moveeffect *e) {
  ps_boosts t = {.n = e->n_boosts};
  memcpy(t.at, e->boosts, sizeof e->boosts);
  return t;
}
static bool boost_by(ps_env *E, int user, const ps_mv *mv, int a, const ps_moveeffect *e) {
  ps_boosts t = boosts_of(e);
  return boost_mon(E, user, mv, MOVE_CAUSE, a, &t);
}
static void apply_effect(ps_env *E, int user, const ps_mv *mv, int a, const ps_moveeffect *e) { /* 'applyEffect' */
  switch (e->kind) {
    case FX_BOOST: boost_by(E, user, mv, a, e); break;
    case FX_STATUS: set_status_r(E, a, e->a, user, MOVE_CAUSE, mv, true); break;
    case FX_FLINCH: add_volatile(E, a, C_Flinch, -1, NULL, KEY_NONE); break;
    case FX_ROOST: add_volatile(E, a, C_Roost, -1, NULL, KEY_NONE); break;
    case FX_OWNVOLATILE: if (mv->own_volatile >= 0) add_volatile(E, a, mv->own_volatile, user, mv, MOVE_CAUSE); break;
    case FX_CONFUSE: add_volatile(E, a, C_Confusion, user, mv, MOVE_CAUSE); break;
    case FX_SECONDARYHIT: move_secondary_hit(E, user, a, mv); break;
    default: break;
  }
}

/* 'getDamage' in two halves, before and after the draw of the damage roll. The damage query runs the second one once for all sixteen rolls ('hit_rolls'). */
typedef struct {
  int base, stab, type_mod;
  bool crit, guts;
} hit_calc;
static inline bool before_roll(ps_env *E, int user, int target, ps_mv *mv, hit_calc *h) { /* false: no damage */
  static const uint8_t event_of[5] = {EV_ModifyAtk, EV_ModifyDef, EV_ModifySpA, EV_ModifySpD, EV_ModifySpe}, denominators[5] = {0, 24, 8, 2, 1};
  ps_battle *b = E->b;
  ps_mon *u = mon_of(E, user), *t = mon_of(E, target);
  /* the stats and stages are those from before the base power callback */
  const ps_mon *attacker = mv->override_off_pokemon ? t : u;
  bool wonder = b->n_pseudo && has_pseudo(E, FC_wonderroom);
#define SWAP_DEF(s) (wonder ? ((s) == S_DEF ? S_SPD : (s) == S_SPD ? S_DEF : (s)) : (s))
  int atk_sel = mv->override_off_stat >= 0 ? SWAP_DEF(mv->override_off_stat) : mv->physical ? S_ATK : S_SPA;
  int def_sel = mv->override_def_stat >= 0 ? mv->override_def_stat : mv->physical ? S_DEF : S_SPD;
  int atk_stage = attacker->boosts[atk_sel], def_stage = t->boosts[def_sel];
  int atk_stat = attacker->stats[SWAP_DEF(atk_sel)], def_stat = t->stats[SWAP_DEF(def_sel)];
#undef SWAP_DEF

  int bp0 = base_power_callback(E, user, target, mv);
  if (bp0 == 0 && (mv->ix == MV_fling || (mv->power == 0 && !move_spec(E, mv, EV_BasePowerCallback)))) return false;
  int ratio = from_relay(mv->crit_ratio, run_event(E, EV_ModifyCritRatio, user, target, mv, RINT(mv->crit_ratio)));
  int den = denominators[ratio < 0 ? 0 : ratio > 4 ? 4 : ratio];
  bool crit = mv->will_crit || (den && random_chance(E, 1, den));
  if (crit) crit = truthy(run_event(E, EV_CriticalHit, target, -1, mv, RNONE));
  bp0 = max_i(1, bp0);
  ps_relay r = run_event_full(E, false, true, KEY_NONE, EV_BasePower, user, target, mv, RINT(bp0), NULL);
  int power = tera_floor(E, user, mv, r.tag == R_INT ? max_i(1, r.i) : bp0);
  if (crit && atk_stage < 0) atk_stage = 0;
  if (mv->ignore_defensive || (crit && def_stage > 0)) def_stage = 0;
  atk_stage = modify_boost(E, user, atk_sel, atk_stage);
  def_stage = modify_boost(E, target, def_sel, def_stage);
  int attack = boosted_stat(atk_stat, atk_stage), defense = boosted_stat(def_stat, def_stage);
  attack = from_relay(attack, run_event_full(E, false, false, KEY_NONE, mv->physical ? EV_ModifyAtk : EV_ModifySpA, user, target, mv, RINT(attack), mv));
  defense = from_relay(defense, run_event(E, event_of[def_sel], target, user, mv, RINT(defense)));
  int base = base_damage(u->level, power, attack, defense) + 2;
  h->base = from_relay(base, run_event(E, EV_WeatherModifyDamage, user, target, mv, RINT(base)));
  h->crit = crit;
  return true;
}
static inline void after_roll(ps_env *E, int user, int target, ps_mv *mv, hit_calc *h) { /* what the roll does not change */
  ps_mon *t = mon_of(E, target);
  int stab = stab_modifier(E, user, mv);
  if (mv->type >= 0 && !is_stellar(E, user)) stab = from_relay(stab, run_event(E, EV_ModifySTAB, user, target, mv, RINT(stab)));

  if (ps_unlikely(tera_shell_active(E, target))) {
    if (mv->hit == 1) t->ability_state.a = -1;
    bool immune = !mv->ignore_immunity && !(mv->type >= 0 && mv->ignore_immunity_types >> mv->type & 1) && is_immune_ev(E, target, mv->type);
    int tm = move_type_mod(E, mv, target);
    if (t->ability_state.a != 1 && !mv->status && mv->ix != MV_struggle && !immune && tm >= 0 && t->hp >= t->max_hp) t->ability_state.a = 1;
  }
  h->stab = stab;
  h->type_mod = hit_type_mod(E, target, mv);
  h->guts = has_ability(E, user, AB_guts);
}
static inline void mark_hit(ps_env *E, int user, ps_mv *mv, const hit_calc *h) {
  ps_mon *u = mon_of(E, user);
  mv->hit_type_mod = (int8_t)h->type_mod;
  mv->hit_crit = h->crit;
  if (ps_unlikely(stellar_boosts(E, user, mv))) {
    if (u->species != SP_terapagosstellar) u->stellar_boosted |= 1 << mv->type;
    mv->stellar_boosted = true;
  }
}
/* 'getDamage': the damage, or NO_DAMAGE_HIT. The move comes back with what the hit marked on it. */
static int get_damage(ps_env *E, int user, int target, ps_mv *mv) {
  hit_calc h;
  if (!before_roll(E, user, target, mv, &h)) return NO_DAMAGE_HIT;
  int roll16 = roll(E, 0, 16);
  after_roll(E, user, target, mv, &h);
  int pre = modify_damage(E, user, h.type_mod, mv, h.crit, h.guts, h.stab, roll16, h.base);
  int damage = final_damage(from_relay(pre, run_event_full(E, h.crit, false, KEY_NONE, EV_ModifyDamage, user, target, mv, RINT(pre), NULL)));
  mark_hit(E, user, mv, &h);
  return damage;
}

static inline bool without_formula(ps_env *E, int user, int target, const ps_mv *mv, int *damage) { /* the cases of 'hitDamage' before 'getDamage' */
  int max_hp = mon_of(E, target)->max_hp, by_callback = damage_callback(E, user, target, mv);
  if (mv->ohko) *damage = max_hp;
  else if (by_callback != DEALT_NOTHING) *damage = by_callback;
  else if (mv->damage == DAMAGE_LEVEL) *damage = mon_of(E, user)->level;
  else if (mv->damage != DAMAGE_NONE) *damage = mv->damage;
  else return false;
  return true;
}
int hit_damage(ps_env *E, int user, int target, ps_mv *mv) { /* 'hitDamage' */
  int damage;
  return without_formula(E, user, target, mv, &damage) ? damage : get_damage(E, user, target, mv);
}
/* 'hitDamage' for several values of the damage roll at once, for the damage query: for all sixteen (*n is 16), or for the two that have the greatest and the least damage, draws 0 and 15
 * (*n is 2), which becomes all sixteen where a truncation could come between them: of the damage to 16 bits, or of a product to 32 ('steadyFrom' of Engine.Turn has the bounds: from a base
 * below 8,192 no product reaches 2^32 before ModifyDamage, and the damage falls with the roll). Every handler of ModifyDamage answers with a modifier and none reads the
 * damage or acts by it, so the event runs once, on 4096: what comes back is the modifier (whole below 256 times, and those that can meet come to far less than 64 times). A test build runs each
 * roll by itself too (ps_query.c). */
int hit_rolls(ps_env *E, int user, int target, ps_mv *mv, int *n, int32_t out[16]) {
  int damage;
  hit_calc h;
  if (without_formula(E, user, target, mv, &damage)) {
    for (int i = 0; i < *n; i++) out[i] = damage;
    return HIT_FIXED;
  }
  if (!before_roll(E, user, target, mv, &h)) return HIT_NONE;
  if (E->ask->rolled) PS_BUG(E);
  E->ask->rolled = true;
  after_roll(E, user, target, mv, &h);
#define ROLL(roll16) modify_damage(E, user, h.type_mod, mv, h.crit, h.guts, h.stab, roll16, h.base)
  if (*n == 2) {
    out[0] = ROLL(0);
    out[1] = ROLL(15);
    if (ps_unlikely(h.base >= 1 << 13 || out[0] >= 1 << 10)) *n = 16; /* 64 times 1,024 would be 65,536 */
  }
  if (*n == 16) for (int i = 0; i < 16; i++) out[i] = ROLL(i);
#undef ROLL
  ps_relay r = run_event_full(E, h.crit, false, KEY_NONE, EV_ModifyDamage, user, target, mv, RINT(4096), NULL);
  if (r.tag != R_INT) PS_BUG(E);
  if (r.i > 64 * 4096) PS_BUG(E);
  for (int i = 0; i < *n; i++) out[i] = final_damage(r.i != 4096 || out[i] >= 1 << 20 ? modify(out[i], r.i) : out[i]);
  mark_hit(E, user, mv, &h);
  return HIT_ROLLED;
}

#define RECOIL KEY(K_RECOIL, 0)
#define CRASH_CAUSE(mv) KEY(K_CRASH, (mv)->ix)
static int hit_substitute(ps_env *E, int user, int target, ps_mv *mv) { /* 'hitSubstitute' */
  int damage = hit_damage(E, user, target, mv);
  if (damage == NO_DAMAGE_HIT) return 0;
  ps_effect_state *st = vol_state(E, target, C_Substitute);
  int sub_hp = st ? st->a : 0, dealt = min_i(damage, sub_hp), max_hp = mon_of(E, user)->max_hp;
  if (sub_hp - dealt <= 0) remove_volatile_end(E, target, C_Substitute);
  else st->a = sub_hp - dealt;
  if (dealt > 0) {
    if (mv->struggle_recoil) direct_damage(E, user, user, RECOIL, max_i(1, round_div(max_hp, 4)));
    else if (mv->recoil_d) damage_mon(E, user, user, NULL, RECOIL, max_i(1, round_div(dealt * mv->recoil_n, mv->recoil_d)));
    if (mv->mind_blown_recoil) damage_mon(E, user, user, NULL, CRASH_CAUSE(mv), max_i(1, round_div(max_hp, 2)));
    if (mv->chloroblast_recoil) damage_mon(E, user, user, NULL, RECOIL, max_i(1, round_div(max_hp, 2)));
  }
  if (mv->drain_d) battle_heal(E, user, target, NULL, DRAIN_CAUSE, (dealt * mv->drain_n + mv->drain_d - 1) / mv->drain_d);
  move_after_sub_damage(E, user, target, mv, dealt);
  if (mv->self_switch) set_self_switch(E, user, mv);
  return 0;
}

static int hit_target(ps_env *E, int user, int target, ps_mv *mv) { /* 'hitTarget' to 'hitTargetRest'' */
  int dealt = hit_damage(E, user, target, mv);
  if (dealt != NO_DAMAGE_HIT) {
    dealt = damage_mon(E, target, user, mv, mv->future_move ? FUTURE_MOVE_CAUSE : MOVE_CAUSE, dealt);
    if (dealt == DMG_NONE) return DEALT_NOTHING;
  }
  const ps_moveeffect *e = mv->on_hit_n == 1 ? &E->dx->moveeffects[mv->on_hit] : NULL;
  if (e && e->kind == FX_HEAL) {
    const ps_mon *t = mon_of(E, target);
    if (!t->fainted && (t->hp >= t->max_hp || !battle_heal(E, target, user, mv, MOVE_CAUSE, round_div(t->max_hp * e->a, e->b)))) return DEALT_NOTHING;
  }
  if (mv->drain_d && dealt > 0) battle_heal(E, user, target, NULL, DRAIN_CAUSE, round_div(dealt * mv->drain_n, mv->drain_d));
  if (e && e->kind == FX_OWNVOLATILE && mv->own_volatile >= 0) add_volatile(E, target, mv->own_volatile, user, mv, MOVE_CAUSE);
  if (e && e->kind == FX_OWNHIT) move_own_hit(E, user, target, mv);
  run_event(E, EV_Hit, target, user, mv, RNONE);
  if (mv->self_switch) set_self_switch(E, user, mv);
  return dealt;
}

static int hit_move(ps_env *E, int user, int target, ps_mv *mv, bool *on_sub) { /* 'hitMove' */
  move_try_hit(E, user, target, mv);
  ps_relay r = run_event(E, EV_TryPrimaryHit, target, user, mv, RNONE);
  *on_sub = r.tag == R_INT && r.i == 0;
  return *on_sub ? hit_substitute(E, user, target, mv) : hit_target(E, user, target, mv);
}

static void hit_effects(ps_env *E, int user, int target, const ps_mv *mv, bool on_sub, int dealt) { /* 'hitEffects' */
  const ps_moveeffect *fx = E->dx->moveeffects;
  for (int i = 0; i < mv->self_n; i++) {
    const ps_moveeffect *e = &fx[mv->self + i];
    switch (e->kind) {
      case FX_BOOST: {
        int r = roll(E, 0, 100);
        if (mv->self_chance < 0 || r < mv->self_chance) boost_by(E, user, mv, user, e);
        break;
      }
      case FX_LOCKEDMOVE: add_volatile(E, user, C_LockedMove, user, mv, MOVE_CAUSE); break;
      case FX_MUSTRECHARGE: add_volatile(E, user, C_MustRecharge, user, mv, MOVE_CAUSE); break;
      case FX_OWNSELFVOLATILE: if (mv->own_volatile >= 0) add_volatile(E, user, mv->own_volatile, user, mv, MOVE_CAUSE); break;
      default: break;
    }
  }
  move_self_hit(E, user, mv);
  if (mv->secondaries_n) {
    const ps_mv *with = mv;
    ps_mv edited;
    if (!on_sub && event_heard(E, EV_ModifySecondaries, target, user)) {
      edited = *mv;
      ps_relay r = run_event(E, EV_ModifySecondaries, target, user, mv, (ps_relay){R_SECONDARIES, 0, &edited});
      with = &edited;
      if (r.tag != R_SECONDARIES) edited.secondaries_n = 0;
    }
    for (int i = 0; i < with->secondaries_n; i++) {
      const ps_secondary *s = &with->secondaries[i];
      if (roll(E, 0, 100) >= s->chance) continue;
      if (!on_sub) for (int k = 0; k < s->n_target; k++) apply_effect(E, user, mv, target, &fx[s->target + k]);
      for (int k = 0; k < s->n_self; k++) apply_effect(E, user, mv, user, &fx[s->self + k]);
    }
  }
  if (on_sub) return;
  force_switch_step(E, user, target, mv);
  if (dealt < 0) return;
  run_event(E, EV_DamagingHit, target, user, mv, RINT(dealt));
  if (mon_of(E, user)->hp > 0) move_after_hit(E, user, target, mv);
}

static bool multi_accuracy(ps_env *E, int user, int target, const ps_mv *mv) { /* 'multiAccuracy': the later hits of Triple Axel and its like */
  static const double table[7] = {1, 4.0 / 3, 5.0 / 3, 2, 7.0 / 3, 8.0 / 3, 3};
  if (mv->accuracy < 0) return true;
  int8_t acc0 = mon_of(E, user)->boosts[S_ACC], eva0 = mon_of(E, target)->boosts[S_EVA];
  int acc = clamp_stage(modify_boost(E, user, S_ACC, acc0));
  double v = acc > 0 ? mv->accuracy * table[acc] : mv->accuracy / table[-acc];
  if (!mv->rule_ignore_evasion && !mv->ignore_evasion) {
    int eva = clamp_stage(modify_boost(E, target, S_EVA, eva0));
    if (eva > 0) v /= table[eva];
    else if (eva < 0) v *= table[-eva];
  }
  if (v == (double)(int)v) {
    ps_relay r = run_event(E, EV_ModifyAccuracy, target, user, mv, RINT((int)v));
    if (r.tag == R_INT) v = r.i;
  }
  ps_relay r = run_event(E, EV_Accuracy, target, user, mv, RINT((int)v));
  if (r.tag == R_BOOL && r.i) return true;
  return roll(E, 0, 100) < v;
}

static void after_hits(ps_env *E, int user, int target, const ps_mv *mv, int total, bool last_sub, int last_dealt, int hits) { /* 'afterHits' */
  int max_hp = mon_of(E, user)->max_hp;
  resolve_faints(E, false, mon_of(E, user)->hp <= 0);
  if (mv->struggle_recoil && !last_sub) direct_damage(E, user, user, RECOIL, max_i(1, round_div(max_hp, 4)));
  else if (mv->recoil_d && total > 0) damage_mon(E, user, user, NULL, RECOIL, max_i(1, round_div(total * mv->recoil_n, mv->recoil_d)));
  else if (mv->mind_blown_recoil && total > 0) damage_mon(E, user, user, NULL, CRASH_CAUSE(mv), max_i(1, round_div(max_hp, 2)));
  else if (mv->chloroblast_recoil && total > 0) damage_mon(E, user, user, NULL, RECOIL, max_i(1, round_div(max_hp, 2)));
  if (!last_sub) {
    if (last_dealt >= 0) mon_of(E, target)->times_attacked = (int16_t)(mon_of(E, target)->times_attacked + hits);
    ps_attacker at = {.damage = (int16_t)max_i(0, last_dealt), .move = mv->ix, .source = (int8_t)user, .numeric = last_dealt >= 0, .this_turn = 1, .physical = mv->physical};
    add_attacker(E, target, &at);
  }
  each_event(E, EV_Update);
  if (!last_sub && !suppressing_secondaries(E)) run_event(E, EV_AfterMoveSecondary, target, user, mv, RINT(total));
}

static bool hit_loop(ps_env *E, int user, int target, const ps_mv *mv, int *total) { /* 'hitLoop' */
  int n = 1;
  if (mv->hits > 0) {
    n = mv->hits;
    if (n == 10 && has_item(E, user, IT_loadeddice)) n -= roll(E, 0, 7);
  } else if (mv->hits == HITS_TWO_TO_FIVE) {
    int i = roll(E, 0, 20);
    n = i < 7 ? 2 : i < 14 ? 3 : i < 17 ? 4 : 5;
    if (n < 4 && has_item(E, user, IT_loadeddice)) n = 5 - roll(E, 0, 2);
  }
  bool asleep = mon_of(E, user)->status == ST_SLP, last_sub = false;
  ps_mv m = *mv;
  int last = 0, hit = 1, done = 0;
  *total = 0;
  for (; hit <= n; hit++) {
    if ((hit > 1 && mon_of(E, user)->status == ST_SLP && !asleep && !m.sleep_usable) || mon_of(E, target)->hp <= 0) break;
    m.hit = (uint8_t)hit;
    if (m.multi_accuracy && hit > 1 && !multi_accuracy(E, user, target, &m)) break;
    bool on_sub;
    int dealt = hit_move(E, user, target, &m, &on_sub);
    if (dealt == DEALT_NOTHING) {
      last_sub = true;
      if (hit == 1) return false;
      break;
    }
    hit_effects(E, user, target, &m, on_sub, dealt);
    each_event(E, EV_Update);
    *total += max_i(0, dealt);
    last_sub = on_sub;
    last = dealt;
    done = hit;
    if (mon_of(E, user)->hp <= 0) break;
  }
  after_hits(E, user, target, mv, *total, last_sub, last, done);
  return true;
}

/* ---- Status moves and moves at a side */
static void bounce_move(ps_env *E, int bouncer, int source, const ps_mv *mv) { /* 'bounceMove' */
  if (mv->ix < 0) return;
  ps_mv m = *move_data(E, mv->ix);
  m.priority = mv->priority;
  m.has_bounced = true;
  m.prankster_boosted = false;
  m.ignore_ability = false;
  use_move(E, PP_BOUNCE, bouncer, source, &m);
}

static void instruct(ps_env *E, int target, int ix) { /* 'statusMoveHit' at HitInstruct */
  const ps_mon *t = mon_of(E, target);
  int slot = -(3 + ix);
  for (int i = t->n_moves - 1; i >= 0; i--) if (t->moves[i].move == ix) slot = i;
  ps_action ac = {.kind = A_MOVE, .actor = (int8_t)target, .arg = slot, .source = -1};
  resolve_action(E, &ac);
  const ps_mv *mv = move_data(E, ix);
  ac.kind = move_spec(E, mv, EV_PriorityChargeCallback) ? A_PRIORITYCHARGE : move_spec(E, mv, EV_BeforeTurnCallback) ? A_BEFORETURNMOVE : A_MOVE;
  ac.order = 3;
  queue_put(E, 0, &ac);
}

static bool primary_effect(ps_env *E, int user, int tgt, ps_mv *mv) { /* the cases of 'statusMoveHit' on what the move does; whether it did */
  const ps_moveeffect *e = &E->dx->moveeffects[mv->on_hit];
  int n = mv->on_hit_n, k0 = n > 0 ? e[0].kind : -1, k1 = n > 1 ? e[1].kind : -1;
  if (n == 1) switch (k0) {
    case FX_HEAL: {
      const ps_mon *t = mon_of(E, tgt);
      if (t->hp >= t->max_hp || !battle_heal(E, tgt, user, mv, MOVE_CAUSE, round_div(t->max_hp * e->a, e->b))) return false;
      for (int i = 0; i < mv->self_n; i++) apply_effect(E, user, mv, tgt, &E->dx->moveeffects[mv->self + i]);
      return true;
    }
    case FX_BOOST: return boost_by(E, user, mv, tgt, e);
    case FX_CONFUSE: {
      bool ok = add_volatile(E, tgt, C_Confusion, user, mv, MOVE_CAUSE);
      run_event(E, EV_Hit, tgt, user, mv, RNONE);
      return ok;
    }
    case FX_OWNHIT: {
      int caller = mv->ix, r = move_own_hit(E, user, tgt, mv), ix = r >> 3;
      r &= 7;
      if (r == HIT_INSTRUCT) instruct(E, tgt, ix);
      if (r == HIT_CALL) {
        ps_mv m = *move_data(E, ix);
        m.priority = mv->priority;
        m.prankster_boosted = mv->prankster_boosted;
        m.source_effect = mv->ix;
        m.ignore_ability = mv->ignore_ability;
        use_move(E, PP_OF + caller, user, active_actor(E, !PLAYER(user)), &m);
      }
      return r != HIT_FAIL && r != HIT_NULL;
    }
    case FX_OWNVOLATILE: return mv->own_volatile >= 0 && add_volatile(E, tgt, mv->own_volatile, user, mv, MOVE_CAUSE);
    case FX_STATUS: return set_status_r(E, tgt, e->a, user, MOVE_CAUSE, mv, true) == AT_OK;
    default: return false;
  }
  if (n == 2) {
    if (k0 == FX_BOOST && k1 == FX_OWNVOLATILE) {
      bool raised = boost_by(E, user, mv, tgt, e), added = mv->own_volatile >= 0 && add_volatile(E, tgt, mv->own_volatile, user, mv, MOVE_CAUSE);
      return raised || added;
    }
    if (k0 == FX_BOOST && k1 == FX_CONFUSE) {
      bool raised = boost_by(E, user, mv, tgt, e), confused = add_volatile(E, tgt, C_Confusion, user, mv, MOVE_CAUSE);
      run_event(E, EV_Hit, tgt, user, mv, RNONE);
      return raised || confused;
    }
    if (k0 == FX_OWNVOLATILE && k1 == FX_OWNHIT) {
      bool added = mv->own_volatile >= 0 && add_volatile(E, tgt, mv->own_volatile, user, mv, MOVE_CAUSE);
      int r = move_own_hit(E, user, tgt, mv) & 7;
      return added || (r != HIT_FAIL && r != HIT_NULL);
    }
    if (k0 == FX_BOOST && k1 == FX_STATUS) {
      boost_by(E, user, mv, tgt, e);
      return set_status_r(E, tgt, e[1].a, user, MOVE_CAUSE, mv, true) == AT_OK;
    }
    return false;
  }
  if (n) return false;
  if (mv->slot_condition >= 0) {
    bool added = add_slot_condition(E, PLAYER(tgt), mv->slot_condition, user);
    if (mv->self_destruct == DESTRUCT_IF_HIT) faint_mon(E, user, user, MOVE_CAUSE);
    return added;
  }
  if (mv->force_switch) return can_switch(E->b, PLAYER(tgt)) > 0;
  return mv->self_n || (mv->target == T_SELF && !mv->self_switch);
}

static bool status_move(ps_env *E, int user, int tgt, const ps_mv *mv0) { /* 'statusMove', 'statusMoveHit' */
  ps_mv m = *mv0, *mv = &m;
  if (!move_status_try_hit(E, user, tgt, mv)) return false;
  bool blocked = user != tgt && is_false(run_event(E, EV_TryPrimaryHit, tgt, user, mv, RNONE));
  bool done = blocked || primary_effect(E, user, tgt, mv);
  if (blocked) done = true;
  if (mv->self_destruct == DESTRUCT_IF_HIT && !blocked) faint_mon(E, user, user, MOVE_CAUSE);
  if (mv->self_switch && !blocked) {
    set_self_switch(E, user, mv);
    done |= can_switch(E->b, PLAYER(user)) > 0;
  }
  if (!done) return false;
  if (!blocked) {
    for (int i = 0; i < mv->self_n; i++) {
      const ps_moveeffect *e = &E->dx->moveeffects[mv->self + i];
      if (e->kind != FX_BOOST) continue;
      roll(E, 0, 100);
      boost_by(E, user, mv, user, e);
    }
    force_switch_step(E, user, tgt, mv);
  }
  each_event(E, EV_Update);
  resolve_faints(E, false, mon_of(E, user)->hp <= 0);
  each_event(E, EV_Update);
  if (user != tgt && !blocked) {
    const ps_mon *t = mon_of(E, tgt);
    bool unknown = t->hidden & RQ_TYPE_UNKNOWN;
    for (int i = 0; i < t->n_moves; i++) unknown |= move_data(E, t->moves[i].move)->type_unknown_maker;
    if (unknown) add_attacker(E, tgt, &(ps_attacker){.damage = 0, .move = mv->ix, .source = (int8_t)user, .numeric = 0, .this_turn = 1, .physical = 0}); /* 'gotAttackedNoDamage' */
  }
  return true;
}

enum { SR_UNDEF = -2, SR_NOTFAIL = -1 }; /* 'SideResult'; 0 and 1 are DBool */
static inline int combine_side(int l, int r) { return l == SR_UNDEF ? r : r == SR_UNDEF ? l : l == SR_NOTFAIL ? r : r == SR_NOTFAIL ? l : l | r; }
static inline int side_result(int hit) { hit &= 7; return hit == HIT_NOTFAIL ? SR_NOTFAIL : hit != HIT_FAIL && hit != HIT_NULL; }
static int move_hit_side(ps_env *E, int user, int target, ps_mv *mv) { /* 'moveHitSide' */
  const ps_moveeffect *e = &E->dx->moveeffects[mv->on_hit];
  int r = SR_UNDEF;
  bool own_side = false;
  if (mv->side_condition >= 0) r = combine_side(r, add_side_condition(E, PLAYER(target), mv->side_condition, user));
  if (mv->pseudo_weather >= 0) r = combine_side(r, add_pseudo_weather(E, mv->pseudo_weather, user));
  if (mv->weather >= 0) r = combine_side(r, set_weather(E, mv->weather, user, false));
  if (mv->terrain >= 0) r = combine_side(r, set_terrain(E, mv->terrain, user, KEY_NONE));
  if (mv->on_hit_n == 1 && e->kind == FX_OWNHITFIELD) r = combine_side(r, side_result(move_field_hit(E, user, mv)));
  for (int i = 0; i < mv->on_hit_n; i++) own_side |= e[i].kind == FX_OWNHITSIDE;
  if (mv->target == T_ALLY_TEAM && mv->on_hit_n == 1 && e->kind == FX_OWNHIT) { ps_mv m = *mv; r = combine_side(r, side_result(move_own_hit(E, user, user, &m))); }
  if (own_side && (mv->target == T_FOE_SIDE || mv->target == T_ALLY_SIDE)) r = combine_side(r, side_result(move_side_hit(E, user, mv)));
  if (mv->self_switch) {
    bool can = can_switch(E->b, PLAYER(user)) > 0;
    set_self_switch(E, user, mv);
    r = can ? 1 : combine_side(r, 0);
  }
  return r == SR_NOTFAIL ? HIT_NOTFAIL : r == 0 ? HIT_FAIL : HIT_OK;
}
static bool side_move(ps_env *E, int user, int target, ps_mv *mv) { /* 'sideMove' */
  set_active_move(E, user, mv);
  if (!move_try(E, user, target, mv) || !truthy(run_event(E, EV_PrepareHit, user, target, mv, RNONE))) return false;
  ps_relay r = run_event(E, mv->target == T_ALL ? EV_TryHitField : EV_TryHitSide, target, user, mv, RNONE);
  if (r.tag == R_BOUNCE) bounce_move(E, target, user, mv);
  if (!truthy(r)) return false;
  int hit = move_hit_side(E, user, target, mv);
  if (hit == HIT_NOTFAIL) set_move_result(E, user, MR_NULL);
  return hit == HIT_OK;
}

static void break_protect(ps_env *E, int target) { /* 'breakProtect' */
  static const uint8_t ids[5] = {C_BanefulBunker, C_BurningBulwark, C_Protect, C_SilkTrap, C_SpikyShield};
  int p = PLAYER(target);
  ps_side *s = side_of(E, p);
  int kept = 0;
  bool broke = false;
  for (int i = 0; i < s->n_conds; i++)
    if (s->conds[i].id == FC_quickguard || s->conds[i].id == FC_wideguard) broke = true;
    else s->conds[kept++] = s->conds[i];
  if (broke) { s->n_conds = (uint8_t)kept; heard_side(E, p); }
  for (int i = 0; i < 5; i++) broke |= remove_volatile(E, target, ids[i]);
  if (broke) remove_volatile(E, target, C_Stall);
}

static bool after_secondary_self(ps_env *E, int u, int t, const ps_mv *mv, bool r) { /* 'afterSecondarySelf' */
  if (r && !suppressing_secondaries(E)) {
    move_after_secondary_self(E, u, t, mv);
    run_event(E, EV_AfterMoveSecondarySelf, u, t, mv, RNONE);
  }
  return r;
}

static int staged_accuracy(int acc, int user_stage, int target_stage) { /* 'stagedAccuracy' */
  int stage = clamp_stage(clamp_stage(user_stage) - target_stage);
  return stage > 0 ? acc * (3 + stage) / 3 : stage < 0 ? acc * 3 / (3 - stage) : acc;
}

static bool self_move(ps_env *E, int user, ps_mv *mv) { /* 'useMoveHit' at TargetSelf */
  if (!move_try(E, user, user, mv) || !move_prepare_hit(E, user, mv) || !truthy(run_event(E, EV_PrepareHit, user, user, mv, RNONE))) return false;
  if (mv->accuracy_on_user) {
    run_event(E, EV_ModifyAccuracy, user, user, mv, RBOOL(1));
    run_event(E, EV_Accuracy, user, user, mv, RBOOL(1));
  }
  return after_secondary_self(E, user, user, mv, status_move(E, user, user, mv));
}

static bool foe_move(ps_env *E, int user, int target, ps_mv *mv) { /* 'useMoveHit' at TargetFoe */
  const ps_mon *u = mon_of(E, user), *t = mon_of(E, target);
  if (t->fainted) return false;
  int acc_stage = u->boosts[S_ACC], eva_stage = t->boosts[S_EVA];
  bool toxic = mv->ix == MV_toxic, prepared = false, invulnerable = false;
  if (move_try(E, user, target, mv)) prepared = truthy(run_event(E, EV_PrepareHit, user, target, mv, RNONE));
  if (!prepared) return false;
  if (!(toxic && has_type(E, user, TY_Poison))) invulnerable = is_false(run_event(E, EV_Invulnerability, target, user, mv, RNONE));
  if (invulnerable) return false;
  ps_relay r = run_event(E, EV_TryHit, target, user, mv, RNONE);
  if (r.tag == R_BOUNCE) bounce_move(E, target, user, mv);
  if (!truthy(r)) {
    if (r.tag == R_TEXT) set_move_result(E, user, MR_NULL); /* the empty text */
    return false;
  }
  if (!mv->ignore_immunity && !(mv->type >= 0 && mv->ignore_immunity_types >> mv->type & 1) && is_immune_ev(E, target, mv->type)) return false;
  if (mv->powder && type_immune_to(E, target, SYM_powder)) return false;
  if (!move_try_immunity(E, user, target, mv)) return false;
  if (mv->prankster_boosted && has_ability(E, user, AB_prankster) && type_immune_to(E, target, SYM_prankster)) return false;

  bool hits;
  if (mv->ohko) {
    int type = mv->ohko - OHKO_IMMUNE_TYPE; /* -1 for any */
    bool away = is_semi_invulnerable(E, target);
    if (!away && (u->level < t->level || (type >= 0 && has_type(E, target, type)))) hits = false;
    else {
      int acc = away ? mv->accuracy : (type == TY_Ice && !has_type(E, user, TY_Ice) ? 20 : 30) + (u->level - t->level);
      r = run_event(E, EV_Accuracy, target, user, mv, RINT(acc));
      hits = r.tag != R_INT || random_chance(E, r.i, 100);
    }
  } else {
    r = run_event(E, EV_ModifyAccuracy, target, user, mv, mv->accuracy < 0 ? RBOOL(1) : RINT(mv->accuracy));
    ps_relay staged = RBOOL(1);
    if (mv->accuracy >= 0) {
      int acc = r.tag == R_INT ? r.i : mv->accuracy, a = modify_boost(E, user, S_ACC, acc_stage), e = mv->rule_ignore_evasion || mv->ignore_evasion ? 0 : modify_boost(E, target, S_EVA, eva_stage);
      staged = RINT(staged_accuracy(acc, a, e));
    }
    if (toxic && has_type(E, user, TY_Poison)) hits = true;
    else {
      r = run_event(E, EV_Accuracy, target, user, mv, staged);
      hits = r.tag != R_INT || random_chance(E, r.i, 100);
    }
  }
  if (!hits) {
    if (!mv->ohko && has_item(E, user, IT_blunderpolicy) && use_item(E, user, KEY_NONE)) boost_one(E, -1, NULL, KEY_NONE, user, S_SPE, 2);
    return false;
  }
  if (mv->breaks_protect) break_protect(E, target);
  if (!mv->damaging) return after_secondary_self(E, user, target, mv, status_move(E, user, target, mv));
  int total;
  bool ok = hit_loop(E, user, target, mv, &total);
  if (ok && mv->self_boost >= 0) boost_by(E, user, mv, user, &E->dx->moveeffects[mv->self_boost]);
  if (ok && !mv->future_move) {
    mv->total_damage = total;
    after_secondary_self(E, user, target, mv, true);
  }
  return ok;
}

static bool use_move_hit(ps_env *E, int user, int target, ps_mv *mv) { /* 'useMoveHit' */
  switch (mv->target) {
    case T_SELF: return self_move(E, user, mv);
    case T_FOE_SIDE: return after_secondary_self(E, user, target, mv, side_move(E, user, target, mv));
    case T_ALLY_SIDE: case T_ALLY_TEAM: case T_ALL: return after_secondary_self(E, user, user, mv, side_move(E, user, user, mv));
    case T_FOE: return foe_move(E, user, target, mv);
    default: return false;
  }
}
static bool use_move_with(ps_env *E, int user, int target, ps_mv *mv) { /* 'useMoveWith'' */
  if (move_native(E, mv, EV_PrepareHit) == N_FlingPrepareHit && !mon_of(E, target)->fainted && !fling_prepare(E, user, mv)) return false;
  return use_move_hit(E, user, target, mv);
}
void future_hit(ps_env *E, int source, int target, const ps_mv *mv) { /* 'futureHit' */
  ps_mv m = *mv;
  set_active_move(E, source, &m);
  use_move_with(E, source, target, &m);
}

/* ---- Using a move */
static ps_relay edit_move(ps_env *E, int ev, int user, int target, ps_mv *mv) { /* an event whose handlers edit the move */
  if (!event_heard(E, ev, user, target)) return RNONE;
  ps_mv work = *mv;
  ps_relay r = run_event(E, ev, user, target, mv, (ps_relay){R_MOVEEDITS, 0, &work});
  if (r.tag == R_MOVEEDITS) *mv = work;
  return r;
}
bool prepare_move_in_use(ps_env *E, int user, int target, ps_mv *mv) { /* 'prepareMoveInUse'; false when a handler stopped the move */
  int at = own_side_target(mv) ? user : target;
  set_active_move(E, user, mv);
  single_move_event(E, EV_ModifyType, user, at, mv);
  single_move_event(E, EV_ModifyMove, user, at, mv);
  edit_move(E, EV_ModifyType, user, at, mv);
  ps_relay r = edit_move(E, EV_ModifyMove, user, at, mv);
  set_active_move(E, user, mv);
  mon_of(E, user)->last_move_used_type = mv->type;
  return !is_false(r);
}

static bool use_move_pressure(ps_env *E, int pp, int user, int target, ps_mv *mv) { /* 'useMovePressure' */
  bool foe_alive = !mon_of(E, target)->fainted;
  if (pp >= PP_OWN) {
    int at[2], n = 0, extra = 0;
    switch (mv->must_pressure ? T_FOE : mv->target) {
      case T_FOE: if (foe_alive) at[n++] = target; break;
      case T_SELF: case T_ALLY_SIDE: case T_ALLY_TEAM: at[n++] = user; break;
      case T_ALL: at[n++] = user; at[n++] = target; break;
      default: break;
    }
    int payer = pp >= PP_OF ? pp - PP_OF : mv->ix;
    ps_mon *m = mon_of(E, user);
    int slot = -1;
    for (int i = m->n_moves - 1; i >= 0; i--) if (m->moves[i].move == payer) slot = i;
    for (int i = 0; i < n; i++) extra += from_relay(0, run_event(E, EV_DeductPP, at[i], user, mv, RNONE));
    if (extra > 0 && slot >= 0 && m->moves[slot].pp > 0) m->moves[slot].pp = (uint8_t)max_i(0, m->moves[slot].pp - extra);
  }
  ps_relay tried = move_try_move(E, user, target, mv);
  if (!truthy(tried)) {
    if (tried.tag == R_NULL) set_move_result(E, user, MR_NULL);
    return false;
  }
  if (mv->self_destruct == DESTRUCT_ALWAYS) faint_mon(E, user, user, MOVE_CAUSE);
  bool of_foe = mv->target == T_FOE;
  bool ok = move_native(E, mv, EV_Try) == N_FutureSightTry ? future_sight_try(E, user, target, mv) : use_move_with(E, user, target, mv);
  if (!ok && (foe_alive || !of_foe)) move_fail(E, user, mv);
  return ok;
}

static bool use_move(ps_env *E, int pp, int user, int target, const ps_mv *mv0) { /* 'useMove', 'useMoveInner' */
  ps_mon *m = mon_of(E, user);
  ps_mv mv = *mv0;
  m->move_this_turn = MR_UNDEFINED;
  m->last_move_used = mv.ix;
  m->last_move_used_type = mv.type;
  bool ok = prepare_move_in_use(E, user, target, &mv) && !m->fainted && mv.target != T_NONE && use_move_pressure(E, pp, user, target, &mv);
  if (m->move_this_turn == MR_UNDEFINED) m->move_this_turn = ok ? MR_TRUE : MR_FALSE;
  return ok;
}

static void run_move(ps_env *E, int user, int slot, const ps_action *ac, int src, bool ext);
static void dancers(ps_env *E, int from, const ps_mv *mv) { /* 'dancers' */
  int q = !PLAYER(from), foe = active_actor(E, q);
  if (mv->ix < 0 || !side_of(E, q)->has_active || mon_of(E, foe)->fainted || !has_ability(E, foe, AB_dancer) || is_semi_invulnerable(E, foe)) return;
  int before = E->b->result;
  resolve_faints(E, false, true);
  if (!before && E->b->result) return;
  if (!mon_of(E, foe)->fainted) run_move(E, foe, -(3 + mv->ix), NULL, -1, true);
}

/* 'runMoveFull': ac is the queued action, for its priority; src the move that ordered this one; ext a dance that Dancer copies */
static void run_move(ps_env *E, int user, int slot, const ps_action *ac, int src, bool ext) {
  ps_battle *b = E->b;
  ps_mon *m = mon_of(E, user);
  m->active_move_actions++;
  int target = active_actor(E, !PLAYER(user)), at = -1;
  ps_mv mv;
  if (slot >= 0) {
    if (slot >= m->n_moves) return;
    at = slot;
    mv = *move_data(E, m->moves[slot].move);
  } else if (slot == SLOT_STRUGGLE || slot == SLOT_RECHARGE) mv = *move_data(E, E->dx->n_moves);
  else if (slot == SLOT_UNKNOWN) return;
  else mv = *move_data(E, -(slot + 3));
  if (ac) {
    mv.priority = (int8_t)((ac->priority - ac->fractional) / 10);
    mv.prankster_boosted = ac->prankster;
  } else mv.prankster_boosted = false;
  if (slot == SLOT_RECHARGE) { mv.sym = SYM_recharge; mv.ix = -1; }
  int mix = slot == SLOT_STRUGGLE ? MV_struggle : mv.ix;
  if (slot >= 0 && !ext) {
    ps_relay r = run_event(E, EV_OverrideAction, user, target, &mv, RNONE);
    if (r.tag == R_TEXT && E->dx->sym_move[r.i] >= 0) {
      int8_t priority = mv.priority;
      bool prankster = mv.prankster_boosted;
      mix = E->dx->sym_move[r.i];
      mv = *move_data(E, mix);
      mv.priority = priority;
      mv.prankster_boosted = prankster;
      at = -1;
      for (int i = m->n_moves - 1; i >= 0; i--) if (m->moves[i].move == mix) at = i;
    }
  }
  mv.external = ext;
  mv.source_effect = (int16_t)src;

  int event_target = own_side_target(&mv) ? user : target;
  set_active_move(E, user, &mv);
  ps_relay before = run_event(E, EV_BeforeMove, user, event_target, &mv, RNONE);
  if (!truthy(before)) {
    run_event(E, EV_MoveAborted, user, event_target, &mv, RNONE);
    clear_active_move_failed(E);
    set_move_result(E, user, before.tag == R_NULL ? MR_NULL : MR_FALSE);
    return;
  }
  if (move_before_move_callback(E, user, &mv)) {
    clear_active_move_failed(E);
    set_move_result(E, user, MR_FALSE);
    return;
  }
  bool locked = !ext && get_locked_move(E, user) >= 0;
  if (!locked && !ext) {
    if (at >= 0) m->moves[at].used = 1;
    if (slot != SLOT_STRUGGLE && !(at >= 0 && m->moves[at].pp > 0)) {
      clear_active_move_failed(E);
      set_move_result(E, user, MR_FALSE);
      return;
    }
    if (at >= 0) m->moves[at].pp--;
  }
  if (!ext) m->last_move = (int16_t)mix;
  bool no_lock = ext && !has_vol(E, user, C_LockedMove);
  if (locked || ext) mv.ignore_ability = false;
  bool did = use_move(E, ext ? PP_DANCER : locked ? PP_LOCKED : src >= 0 ? PP_OF + src : PP_OWN, user, target, &mv);
  b->last_successful = did && b->active_move.present ? b->active_move.move : -1;
  if (b->active_move.present) {
    if (b->active_move.move >= 0 && b->active_move.move != mv.ix) mv = *move_data(E, b->active_move.move);
    mv.type = b->active_move.type;
  }
  move_after_move(E, user, target, &mv);
  run_event(E, EV_AfterMove, user, target, &mv, RNONE);
  if (did && mv.flags >> MF_Dance & 1 && !mv.external) dancers(E, user, &mv);
  if (no_lock) remove_volatile(E, user, C_LockedMove);
  resolve_faints(E, false, true);
  check_win(E, -1);
}

/* ---- Actions */
void terastallize(ps_env *E, int a) { /* 'terastallize' */
  ps_mon *m = mon_of(E, a);
  const ps_species *sp = &E->dx->species[m->species];
  int shown = m->illusion < 0 ? -1 : E->dx->species[mon_of(E, ACTOR(PLAYER(a), m->illusion))->species].base_species;
  bool ogerpon = sp->base_species == SP_ogerpon, sworn = m->tera_type == TY_Fire || m->tera_type == TY_Grass || m->tera_type == TY_Rock || m->tera_type == TY_Water;
  if (ogerpon && !sworn && (shown < 0 || shown == SP_ogerpon)) return;
  if (shown == SP_ogerpon || shown == SP_terapagos) single_event(E, EV_End, KEY(K_ABILITY, m->ability), a, -1, NULL, RNONE);
  side_of(E, PLAYER(a))->tera_used = 1;
  m->hidden &= ~(uint32_t)RQ_TYPE_UNKNOWN;
  m->apparent_type = (int16_t)apparent_code(m->tera_type, TY_NONE);
  m->terastallized = 1;
  m->added_type = TY_NONE;
  if (ogerpon) { /* 'formeChangeTera' */
    int to = -1;
    sp = &E->dx->species[m->species];
    switch (sp->battle_only < 0 ? m->species : sp->battle_only) {
      case SP_ogerpon: to = SP_ogerpontealtera; break;
      case SP_ogerponwellspring: to = SP_ogerponwellspringtera; break;
      case SP_ogerponhearthflame: to = SP_ogerponhearthflametera; break;
      case SP_ogerponcornerstone: to = SP_ogerponcornerstonetera; break;
      default: break;
    }
    if (to >= 0) forme_change(E, a, to, KEY_NONE, true);
  }
  if (m->species == SP_terapagosterastal) forme_change(E, a, SP_terapagosstellar, KEY_NONE, true);
  if (E->dx->species[m->species].base_species == SP_morpeko && !m->transformed && m->base_species != m->species) {
    m->forme_flags |= FORME_REGRESSION;
    m->base_species = m->species;
  }
  run_event(E, EV_AfterTerastallization, a, -1, NULL, RNONE);
}

static void revival_blessing(ps_env *E, const ps_action *ac) { /* 'revivalBlessing' */
  int p = PLAYER(ac->actor), target = ACTOR(p, ac->arg);
  ps_mon *m = mon_of(E, target);
  side_of(E, p)->left++;
  m->fainted = m->faint_queued = 0;
  m->status = ST_NONE;
  m->hp = (int16_t)min_i(m->max_hp, max_i(1, m->max_hp / 2));
  heard_mon(E, target);
  remove_slot_condition(E, p, FC_revivalblessing, false);
}

static void check_fainted(ps_env *E) { /* 'checkFainted' */
  for (int p = 0; p < 2; p++) {
    if (!side_of(E, p)->has_active || !active_mon(E, p)->fainted || !can_switch(E->b, p)) continue;
    ps_mon *m = active_mon(E, p);
    m->switch_flag = SW_FORCED;
    m->status = ST_FAINTED;
    heard_mon(E, active_actor(E, p));
  }
}
static bool switch_requests(ps_env *E) { /* 'switchRequests': whether either player must switch */
  bool any = false;
  for (int p = 0; p < 2; p++) {
    if (!side_of(E, p)->has_active) continue;
    ps_mon *m = active_mon(E, p);
    if (m->switch_flag == SW_NONE) continue;
    bool reviving = m->switch_flag == SW_REVIVE, copying = m->switch_flag == SW_MOVE && (m->switch_move == MV_batonpass || m->switch_move == MV_shedtail);
    if (!reviving && !can_switch(E->b, p)) { m->switch_flag = SW_NONE; continue; }
    if (!reviving && !copying && m->hp > 0) { clear_active_move(E); each_event(E, EV_Update); }
    any = true;
  }
  return any;
}

static void after_action(ps_env *E, int kind) { /* 'afterAction' */
  ps_battle *b = E->b;
  phazing(E);
  clear_active_move(E);
  resolve_faints(E, true, true);
  if (b->result) return;
  if (!b->n_queue) check_fainted(E);
  if (kind != A_START && !(b->n_queue && b->queue[0].kind == A_INSTASWITCH)) each_event(E, EV_Update);
  if (switch_requests(E)) { b->request = REQ_SWITCH; return; }
  if (!b->n_queue || b->queue[0].kind != A_MOVE) return;
  update_speed_all(E);
  for (int i = 0; i < b->n_queue; i++) if (b->queue[i].actor >= 0) action_speed_of(E, &b->queue[i]);
  sort_queue(E, b->queue, b->n_queue);
}

static void start_action(ps_env *E) { /* 'startAction' */
  for (int p = 0; p < 2; p++) if (side_of(E, p)->left) side_of(E, p)->left = side_of(E, p)->n_mons;
  for (int p = 0; p < 2; p++) for (int i = 0; i < side_of(E, p)->n_mons; i++) battle_start_species(E, ACTOR(p, side_of(E, p)->slots[i]));
  for (int p = 0; p < 2; p++) switch_in(E, HOW_SWITCH, -1, p, side_of(E, p)->slots[0]);
  E->b->mid_turn = 1;
}

void run_action(ps_env *E, const ps_action *ac) { /* 'runAction' */
  int a = ac->actor;
  bool acts = a >= 0 && mon_of(E, a)->active && !mon_of(E, a)->fainted;
  switch (ac->kind) {
    case A_TEAM: side_of(E, PLAYER(a))->slots[ac->arg] = (int8_t)(a & 7); return;
    case A_START: start_action(E); break;
    case A_MOVE:
      if (!acts) return;
      run_move(E, a, ac->arg, ac, ac->source, false);
      break;
    case A_INSTASWITCH: switch_in(E, HOW_INSTA, ac->source, PLAYER(a), ac->arg); break;
    case A_SWITCH: switch_in(E, HOW_SWITCH, ac->source, PLAYER(a), ac->arg); break;
    case A_PRIORITYCHARGE: case A_BEFORETURNMOVE: {
      const ps_mv *mv = acts && ac->arg != SLOT_STRUGGLE ? move_in_slot(E, a, ac->arg) : NULL;
      if (!mv) return;
      if (ac->kind == A_PRIORITYCHARGE) move_priority_charge(E, a, mv);
      else move_before_turn(E, a, mv);
      break;
    }
    case A_RUNSWITCH: run_switch(E, a); break;
    case A_REVIVAL: revival_blessing(E, ac); break;
    case A_TERASTALLIZE: terastallize(E, a); break;
    case A_BEFORETURN: each_event(E, EV_BeforeTurn); break;
    case A_RESIDUAL:
      clear_active_move_failed(E);
      update_speed_all(E);
      field_event(E, EV_Residual, -2, -2);
      break;
    default: PS_BUG(E);
  }
  after_action(E, ac->kind);
}

/* ---- The end of a turn */
static bool restorative(int item) {
  switch (item) {
    case IT_leppaberry: case IT_aguavberry: case IT_enigmaberry: case IT_figyberry: case IT_iapapaberry: case IT_magoberry: case IT_sitrusberry: case IT_wikiberry: case IT_oranberry: return true;
    default: return false;
  }
}
static bool endless_battle(ps_env *E, const bool trapped[2], const int stale[2]) { /* 'endlessBattleClause' */
  int t = E->b->turn;
  if (t <= 100) return false;
  if (t > 1000) { ps_win(E, -1); return true; }
  if (stale[0] == STALE_NONE || stale[1] == STALE_NONE || (stale[0] != STALE_EXTERNAL && stale[1] != STALE_EXTERNAL)) return false;
  bool all_can = true, loses[2] = {false, false};
  for (int p = 0; p < 2; p++) {
    const ps_side *s = side_of(E, p);
    bool can = false, cycles = false;
    for (int i = 0; i < s->n_mons; i++) {
      int o = s->slots[i];
      const ps_mon *m = &s->mons[o];
      can |= !m->fainted && !m->volatile_staleness && m->staleness == STALE_NONE;
      cycles |= m->set_ability == AB_harvest || m->set_ability == AB_pickup || s->spreads[o].has_recycle;
      loses[p] |= cycles && restorative(s->set_items[o]);
    }
    all_can &= can && !trapped[p];
  }
  if (all_can) return false;
  ps_win(E, loses[0] == loses[1] ? -1 : loses[0] ? 1 : 0);
  return true;
}

/* The end of 'attackedBy's turn: of what stays, only the entries that can still be read are kept (the newest, and the newest whose damage was a number). The others
 * that stay follow them in the array, for a caller that wants the reference's whole list (ps_side.n_forgotten). */
static void forget_attackers(ps_env *E, ps_side *s) {
  ps_attacker gone[PS_MAX_ATTACKERS];
  int last = -1, number = -1, n = 0, n_gone = 0, before = 0;
  for (int i = s->n_attackers - 1; i >= 0 && number < 0; i--) {
    if (!mon_of(E, s->attackers[i].source)->active) continue;
    if (last < 0) last = i;
    if (s->attackers[i].numeric) number = i;
  }
  for (int i = 0; i < s->n_attackers; i++) {
    ps_attacker at = s->attackers[i];
    if (!mon_of(E, at.source)->active) continue;
    at.this_turn = 0;
    if (i == last || i == number) s->attackers[n++] = at;
    else {
      before += number < 0 || number == last || i < number;
      gone[n_gone++] = at;
    }
  }
  memcpy(&s->attackers[n], gone, sizeof *gone * (size_t)n_gone);
  s->n_attackers = (uint8_t)n;
  s->n_forgotten = (uint8_t)n_gone;
  s->forgotten_before = (uint8_t)before;
}

void end_turn(ps_env *E) { /* 'endTurn' */
  ps_battle *b = E->b;
  b->turn++;
  b->last_successful = -1;
  bool trapped[2] = {true, true}, first = b->turn == 1;
  int stale[2] = {STALE_NONE, STALE_NONE};
  for (int p = 0; p < 2; p++) {
    ps_side *s = side_of(E, p);
    if (!s->has_active) continue;
    int a = active_actor(E, p);
    ps_mon *m = mon_of(E, a);
    m->newly_switched = 0;
    m->move_last_turn = m->move_this_turn;
    m->move_this_turn = MR_UNDEFINED;
    if (!first) { m->used_item = m->stats_raised = m->stats_lowered = 0; m->hurt_this_turn = -1; }
    m->hidden &= ~(uint32_t)(255 | RQ_MAYBE_DISABLED);
    for (int i = 0; i < m->n_moves; i++) m->moves[i].disabled = 0;
    run_event(E, EV_DisableMove, a, -1, NULL, RNONE);
    for (int i = 0; i < m->n_moves; i++) {
      const ps_mv *mv = move_data(E, m->moves[i].move);
      if (!(mv->cant_use_twice && m->last_move == m->moves[i].move) && !move_own_disable(E, a, mv)) continue;
      m->moves[i].disabled = 1;
      m->hidden &= ~(1u << i);
    }
    bool hit = s->att_owner == (a & 7) && s->n_attackers;
    if (hit) { m->hidden &= ~(uint32_t)RQ_TYPE_UNKNOWN; forget_attackers(E, s); }
    m->hidden &= ~(uint32_t)(RQ_MAYBE_TRAPPED | RQ_TRAP_HIDDEN);
    m->trapped = 0;
    if (!m->fainted) m->active_turns++;
    run_event(E, EV_TrapPokemon, a, -1, NULL, RNONE);
    run_event(E, EV_MaybeTrapPokemon, a, -1, NULL, RNONE);
    if (m->apparent_type >= 0 || m->illusion >= 0 || m->ability == AB_multitype) apparent_type_lines(E, a);
    if (m->fainted) continue;
    trapped[p] = m->trapped;
    stale[p] = m->volatile_staleness ? STALE_EXTERNAL : m->staleness;
  }
  for (int p = 0; p < 2; p++) {
    ps_side *s = side_of(E, p);
    s->fainted_last_turn = s->fainted_this_turn;
    s->fainted_this_turn = -1;
  }
  if (endless_battle(E, trapped, stale)) return;
  b->request = REQ_MOVE;
  for (int p = 0; p < 2; p++) {
    if (!side_of(E, p)->has_active) continue;
    int a = active_actor(E, p);
    if (get_locked_move(E, a) < 0) continue;
    ps_mon *m = mon_of(E, a);
    m->trapped = 1;
    m->hidden &= ~(uint32_t)(RQ_MAYBE_DISABLED | RQ_MAYBE_TRAPPED | RQ_TRAP_HIDDEN);
  }
}

static void turn_loop(ps_env *E) { /* 'turnLoop' */
  ps_battle *b = E->b;
  if (!b->mid_turn) {
    ps_action before = {.kind = A_BEFORETURN, .actor = -1, .source = -1}, residual = {.kind = A_RESIDUAL, .actor = -1, .source = -1};
    resolve_action(E, &before);
    resolve_action(E, &residual);
    insert_choice(E, before);
    queue_put(E, b->n_queue, &residual);
    b->mid_turn = 1;
  }
  while (b->n_queue) {
    ps_action ac = b->queue[0];
    queue_drop(b, 0);
    run_action(E, &ac);
    if (b->request || b->result) return;
  }
  end_turn(E);
  b->mid_turn = 0;
  b->n_queue = 0;
}

/* ---- Requests and choices: Engine.Choice */
static const ps_mon *active_of(const ps_battle *b, int p) { return &b->sides[p].mons[b->sides[p].slots[0]]; }
bool hard_locked(const ps_battle *b, int p) { /* 'hardLocked' */
  static const uint8_t locks[5] = {C_LockedMove, C_TwoTurnMove, C_MustRecharge, C_Rollout, C_Uproar};
  const ps_side *s = &b->sides[p];
  uint64_t in[2] = {0, 0};
  if (!s->has_active || s->vol_owner != s->slots[0]) return false;
  for (int i = 0; i < 5; i++) in[locks[i] >> 6] |= 1ull << (locks[i] & 63);
  return (s->volatile_ids[0] & in[0]) || (s->volatile_ids[1] & in[1]);
}
static bool switch_asked(const ps_battle *b, int p) { return b->sides[p].left > 0 && active_of(b, p)->switch_flag != SW_NONE; }

int ps_request(const ps_battle *b, int *p1, int *p2) { /* 'request' */
  *p1 = *p2 = 0;
  if (b->result) return b->result;
  switch (b->request) {
    case REQ_TEAM: *p1 = *p2 = 1; return PS_REQ_TEAM;
    case REQ_SWITCH: *p1 = switch_asked(b, 0); *p2 = switch_asked(b, 1); return PS_REQ_SWITCH;
    case REQ_MOVE: *p1 = *p2 = 1; return PS_REQ_MOVE;
    default: return PS_REQ_MOVE;
  }
}
int ps_must_struggle(const ps_battle *b, int p) { /* 'mustStruggle' */
  if (p < 0 || p > 1) return 0;
  const ps_mon *m = active_of(b, p);
  for (int i = 0; i < m->n_moves; i++) if (m->moves[i].pp && !m->moves[i].disabled) return 0;
  return 1;
}
int ps_legal_choices(const ps_battle *b, int p, ps_choice *out) { /* 'legalChoices' */
  if (p < 0 || p > 1) return 0;
  const ps_side *s = &b->sides[p];
  const ps_mon *m = active_of(b, p);
  int asked[2], n = 0, kind = ps_request(b, &asked[0], &asked[1]);
  bool switches = false;
  if (b->result) return 0;
  if (kind == PS_REQ_TEAM) {
    for (int lead = 1; lead <= s->n_mons; lead++) {
      int order = lead, at = 3;
      for (int i = 1; i <= s->n_mons; i++) if (i != lead) { order |= i << at; at += 3; }
      out[n++] = PS_CHOICE(PS_CHOICE_TEAM, order);
    }
    return n;
  }
  if (kind == PS_REQ_MOVE) {
    bool locked = hard_locked(b, p), tera = !s->tera_used && !m->no_tera, shows = false, usable = false;
    for (int i = 0; i < m->n_moves; i++) {
      if (!m->moves[i].pp) continue;
      shows |= !m->moves[i].disabled || (m->hidden >> i & 1);
      usable |= !m->moves[i].disabled;
    }
    if (locked || !shows) out[n++] = PS_CHOICE(PS_CHOICE_MOVE, 1);
    else
      for (int i = 0; i < m->n_moves; i++) {
        if (usable && !(m->moves[i].pp && !m->moves[i].disabled)) continue;
        out[n++] = PS_CHOICE(PS_CHOICE_MOVE, i + 1);
        if (tera) out[n++] = PS_CHOICE(PS_CHOICE_MOVE_TERA, i + 1);
      }
    switches = !locked && !m->trapped;
  } else if (asked[p]) {
    switches = m->switch_flag != SW_REVIVE;
    if (!switches) for (int i = 0; i < s->n_mons; i++) if (s->mons[s->slots[i]].fainted) out[n++] = PS_CHOICE(PS_CHOICE_SWITCH, i + 1);
  }
  if (switches) for (int i = 1; i < s->n_mons; i++) if (s->mons[s->slots[i]].hp > 0) out[n++] = PS_CHOICE(PS_CHOICE_SWITCH, i + 1);
  return n;
}

static bool team_order(const ps_battle *b, int p, ps_choice c) { /* 'isLegal' at team preview: any order of the whole team */
  int order = PS_CHOICE_ARG(c), seen = 0, n = b->sides[p].n_mons;
  for (int i = 0; i < n; i++, order >>= 3) seen |= 1 << (order & 7);
  return PS_CHOICE_KIND(c) == PS_CHOICE_TEAM && !order && seen == (1 << (n + 1)) - 2;
}
/* The common cases without the list of 'ps_legal_choices', which stays the definition: true only for a choice of that list. */
static bool plainly_legal(const ps_battle *b, int p, ps_choice c) {
  const ps_side *s = &b->sides[p];
  const ps_mon *m = active_of(b, p);
  int kind = PS_CHOICE_KIND(c), i = PS_CHOICE_ARG(c) - 1;
  if (b->request != REQ_MOVE || i < 0 || hard_locked(b, p)) return false;
  if (kind == PS_CHOICE_SWITCH) return i > 0 && i < s->n_mons && !m->trapped && s->mons[s->slots[i]].hp > 0;
  if (kind == PS_CHOICE_MOVE_TERA && (s->tera_used || m->no_tera)) return false;
  return (kind == PS_CHOICE_MOVE || kind == PS_CHOICE_MOVE_TERA) && i < m->n_moves && m->moves[i].pp && !m->moves[i].disabled;
}
static int check_choice(const ps_battle *b, int p, bool asked, ps_choice *c) { /* 'validate' */
  if (!asked) return *c == PS_CHOICE_NONE ? PS_OK : PS_ERR_UNEXPECTED;
  if (*c == PS_CHOICE_NONE) return PS_ERR_MISSING;
  if (b->request == REQ_TEAM) return team_order(b, p, *c) ? PS_OK : PS_ERR_ILLEGAL;
  if (plainly_legal(b, p, *c)) return PS_OK;
  ps_choice legal[PS_MAX_CHOICES];
  int n = ps_legal_choices(b, p, legal);
  for (int i = 0; i < n; i++) if (legal[i] == *c) return PS_OK;
  if (*c == PS_CHOICE_TESTFIGHT && b->request == REQ_MOVE && (hard_locked(b, p) || ps_must_struggle(b, p))) { *c = PS_CHOICE(PS_CHOICE_MOVE, 1); return PS_OK; }
  return PS_ERR_ILLEGAL;
}

static int choice_actions(ps_env *E, int p, ps_choice c, int lock, ps_action *out) { /* 'choiceActions'; -1 for none */
  const ps_battle *b = E->b;
  const ps_side *s = side_of(E, p);
  int kind = PS_CHOICE_KIND(c), arg = PS_CHOICE_ARG(c), n = 0, a = active_actor(E, p);
  const ps_mon *m = mon_of(E, a);
#define ACTION(k, who, x) (ps_action){.kind = (k), .actor = (int8_t)(who), .arg = (x), .source = -1}
  if (kind == PS_CHOICE_TEAM) {
    for (; n < s->n_mons; n++, arg >>= 3) { out[n] = ACTION(A_TEAM, ACTOR(p, (arg & 7) - 1), n); out[n].priority = -n; }
    return n;
  }
  if (kind == PS_CHOICE_SWITCH) {
    out[0] = ACTION(b->request == REQ_MOVE ? A_SWITCH : m->switch_flag == SW_REVIVE ? A_REVIVAL : A_INSTASWITCH, a, s->slots[arg - 1]);
    return 1;
  }
  int slot = arg - 1;
  const ps_mv *mv = NULL;
  if (lock >= 0) {
    if (lock == SYM_recharge) slot = SLOT_RECHARGE;
    else {
      int ix = E->dx->sym_move[lock];
      if (ix < 0) return -1;
      slot = -(3 + ix);
      for (int i = m->n_moves - 1; i >= 0; i--) if (m->moves[i].move == ix) slot = i;
    }
  } else if (ps_must_struggle(b, p)) { slot = SLOT_STRUGGLE; kind = PS_CHOICE_MOVE; }
  else mv = move_in_slot(E, a, slot);
  if (mv && move_spec(E, mv, EV_PriorityChargeCallback)) out[n++] = ACTION(A_PRIORITYCHARGE, a, slot);
  if (kind == PS_CHOICE_MOVE_TERA && !m->terastallized) out[n++] = ACTION(A_TERASTALLIZE, a, 0);
  if (mv && move_spec(E, mv, EV_BeforeTurnCallback)) out[n++] = ACTION(A_BEFORETURNMOVE, a, slot);
  out[n++] = ACTION(A_MOVE, a, slot);
  return n;
}

/* ---- The calls */
static _Thread_local int error_detail, error_code;
void ps_error_set(int code, int detail) { error_code = code; error_detail = detail; }
int ps_error_detail(void) { return error_detail; }
int ps_error_code(void) { return error_code; }

void commit_actions(ps_env *E, ps_action *ac, int n) { /* 'commitChoices' */
  ps_battle *b = E->b;
  for (int p = 0; p < 2; p++) b->sides[p].n_forgotten = b->sides[p].forgotten_before = 0; /* what an earlier step forgot */
  update_speed_all(E);
  for (int i = 0; i < n; i++) resolve_action(E, &ac[i]);
  sort_queue(E, ac, n);
  PS_LIMIT(E, b->n_queue + n <= PS_MAX_QUEUE);
  memmove(&b->queue[n], &b->queue[0], sizeof *ac * b->n_queue);
  memcpy(&b->queue[0], ac, sizeof *ac * (size_t)n);
  b->n_queue = (uint8_t)(b->n_queue + n);
  b->request = REQ_NONE;
  turn_loop(E);
}

/* A failure leaves by longjmp ('ps_fail'). What can fail is out of line, so that nothing of it lives in the function that calls setjmp. */
static __attribute__((noinline)) int step_in(ps_env *E, ps_choice p1, ps_choice p2) {
  ps_battle *b = E->b;
  ps_action ac[2 * PS_TEAM];
  int n = 0;
  for (int p = 0; p < 2; p++) {
    ps_choice c = p ? p2 : p1;
    if (c == PS_CHOICE_NONE) continue;
    int lock = b->request == REQ_MOVE && PS_CHOICE_KIND(c) != PS_CHOICE_SWITCH ? get_locked_move(E, active_actor(E, p)) : -1, k = choice_actions(E, p, c, lock, ac + n);
    if (k < 0) return PS_ERR_ILLEGAL;
    n += k;
  }
  commit_actions(E, ac, n);
  return PS_OK;
}
static int step_guarded(ps_env *E, ps_choice p1, ps_choice p2) {
  jmp_buf out;
  E->out = &out;
  if (setjmp(out)) return error_code;
  return step_in(E, p1, p2);
}
int ps_step(ps_battle *b, const ps_dex *dx, ps_choice p1, ps_choice p2, ps_rng *rng) { /* 'step' */
  int a1, a2, r;
  error_detail = 0;
  ps_request(b, &a1, &a2);
  if (b->result) return PS_ERR_FINISHED;
  if ((r = check_choice(b, 0, a1, &p1)) || (r = check_choice(b, 1, a2, &p2))) return r;
  ps_env E = {.b = b, .dx = dx, .rng = rng};
  return step_guarded(&E, p1, p2);
}

static void build_mon(ps_env *E, int a, const ps_set *t) { /* 'buildMon' */
  const ps_dex *dx = E->dx;
  const ps_species *sp = &dx->species[t->species];
  ps_mon *m = mon_of(E, a);
  int gender = t->gender >= 0 ? t->gender : sp->gender == 3 ? roll(E, 0, 2) : sp->gender, hp;
  spread_stats(E, &side_of(E, PLAYER(a))->spreads[a & 7], t->level, t->species, &hp, m->stats);
  memcpy(m->base_stats, m->stats, sizeof m->stats);
  if (sp->max_hp) hp = sp->max_hp;
  m->status_state = m->ability_state = m->item_state = no_state;
  m->species = m->base_species = t->species;
  m->hp = m->max_hp = (int16_t)hp;
  m->ability = m->base_ability = m->set_ability = t->ability;
  m->item = t->item;
  m->last_item = m->last_move = m->last_move_used = m->apparent_type = m->hurt_this_turn = -1;
  m->forme_flags = t->shiny ? FORME_SHINY : 0;
  m->last_move_used_type = m->added_type = TY_NONE;
  m->type1 = sp->type1;
  m->type2 = sp->type2;
  m->tera_type = t->tera_type >= 0 ? t->tera_type : sp->type1;
  m->illusion = -1;
  m->level = t->level;
  m->gender = (uint8_t)gender;
  m->newly_switched = 1;
  m->speed = m->stats[S_SPE];
  m->n_moves = t->n_moves;
  for (int i = 0; i < t->n_moves; i++) {
    uint8_t pp = full_pp(move_data(E, t->moves[i]));
    m->moves[i] = (ps_move_slot){.move = t->moves[i], .pp = pp, .max_pp = pp};
  }
}
bool set_ok(const ps_dex *dx, const ps_set *t) {
  if (t->species < 0 || t->species >= dx->n_species || !dx->species[t->species].supported) return false;
  if (t->ability < 0 || t->ability >= AB_COUNT || !ability_effect(dx, t->ability)->supported) return false;
  if (t->item < -1 || t->item >= IT_COUNT || (t->item >= 0 && !item_effect(dx, t->item)->supported)) return false;
  if (t->n_moves < 1 || t->n_moves > PS_MOVES || t->level < 1 || t->level > 100 || t->nature >= dx->n_natures) return false;
  if (t->gender < -1 || t->gender > 2 || t->tera_type < -1 || t->tera_type >= TY_COUNT) return false;
  for (int i = 0; i < 6; i++) if (t->ivs[i] > 31) return false;
  for (int i = 0; i < t->n_moves; i++) if (t->moves[i] < 0 || t->moves[i] >= dx->n_moves || !dx->moves[t->moves[i]].supported) return false;
  return true;
}
ps_spread spread_of(const ps_set *t) {
  ps_spread q = {.species = t->species, .nature = t->nature};
  for (int k = 0; k < 6; k++) {
    q.points[k] = (uint8_t)(t->ivs[k] + t->evs[k] / 4);
    q.rest[k / 2] = (uint16_t)(q.rest[k / 2] << 7 | t->ivs[k] << 2 | (t->evs[k] & 3));
  }
  for (int k = 0; k < t->n_moves; k++) q.has_recycle |= t->moves[k] == MV_recycle;
  return q;
}
static __attribute__((noinline)) void init_in(ps_env *E, const ps_team *p1, const ps_team *p2) { /* 'newBattle' */
  ps_battle *b = E->b;
  for (int p = 0; p < 2; p++) { /* both before the first draw */
    const ps_team *team = p ? p2 : p1;
    if (team->n < 1 || team->n > PS_TEAM) ps_fail(E, PS_ERR_TEAM, 10 * p + PS_TEAM);
    for (int i = 0; i < team->n; i++) if (!set_ok(E->dx, &team->sets[i])) ps_fail(E, PS_ERR_TEAM, 10 * p + i);
  }
  memset(b, 0, sizeof *b);
  b->last_move = b->last_successful = b->weather = b->terrain = -1;
  b->weather_state = b->terrain_state = no_state;
  b->request = REQ_TEAM;
  b->mid_turn = 1;
  b->n_queue = 1;
  b->queue[0] = (ps_action){.kind = A_START, .order = 2, .speed = 2, .actor = -1, .source = -1};
  for (int p = 0; p < 2; p++) {
    const ps_team *team = p ? p2 : p1;
    ps_side *s = side_of(E, p);
    s->n_mons = s->left = (uint8_t)team->n;
    s->fainted_this_turn = s->fainted_last_turn = -1;
    for (int i = 0; i < team->n; i++) {
      const ps_set *t = &team->sets[i];
      s->slots[i] = (int8_t)i;
      s->set_items[i] = t->item;
      s->spreads[i] = spread_of(t);
      build_mon(E, ACTOR(p, i), t);
      heard_mon(E, ACTOR(p, i));
    }
  }
  heard_field(E);
}
int ps_battle_init(ps_battle *b, const ps_dex *dx, const ps_team *p1, const ps_team *p2, ps_rng *rng) {
  jmp_buf out;
  ps_env E = {.b = b, .dx = dx, .rng = rng, .out = &out};
  error_detail = 0;
  if (setjmp(out)) return error_code;
  init_in(&E, p1, p2);
  return PS_OK;
}

void ps_rng_seed(ps_rng *r, uint64_t s) { /* 'mkSMGen' */
  uint64_t z = s + 0x9e3779b97f4a7c15ULL;
  z = (z ^ (z >> 30)) * 0xbf58476d1ce4e5b9ULL;
  z = (z ^ (z >> 27)) * 0x94d049bb133111ebULL;
  z = (z ^ (z >> 31)) | 1;
  if (__builtin_popcountll(z ^ (z >> 1)) < 24) z ^= 0xaaaaaaaaaaaaaaaaULL;
  *r = (ps_rng){.seed = ps_mix64(s), .gamma = z};
}
void ps_rng_replay(ps_rng *r, const ps_draw *tape, uint32_t len) { *r = (ps_rng){.tape = tape, .tape_len = len}; }
int ps_rng_roll(ps_rng *r, int lo, int hi) { return ps_sample(r, lo, hi); }
static int ask_roll(ps_env *E, int lo, int hi) { /* the chance monads of Engine.DamageQuery: 'Prep', and 'Script' for one value of the damage roll */
  ps_ask *k = E->ask;
  if (!k->hit) { if (hi - lo == 1) return lo; }
  else if (lo == 0 && hi == 16 && !k->rolled) { k->rolled = true; return k->roll; }
  else if (lo == 0 && (hi == 1 || hi == 2 || hi == 8 || hi == 24) && !k->crit_den && !k->rolled && !k->will_crit) {
    k->crit_den = hi;
    return k->crit || hi == 1 ? 0 : 1;
  }
  ps_fail(E, PS_ERR_DRAW, lo << 16 | (hi & 0xffff));
}
int ps_tape_roll(ps_env *E, int lo, int hi) {
  if (E->ask) return ask_roll(E, lo, hi);
  ps_rng *r = E->rng;
  const ps_draw *d = r->count < r->tape_len ? &r->tape[r->count] : NULL;
  /* the value too, before anything uses it: a caller indexes arrays with it */
  if (!d || d->lo != lo || d->hi != hi || d->value < lo || d->value >= hi) ps_fail(E, PS_ERR_TAPE, lo << 16 | (hi & 0xffff));
  r->count++;
  return d->value;
}
