/* Native handlers: contact and status abilities, type changers, sleep, confusion, locked and charging moves, slot conditions, berries and reactive items (runNative 3707-4616). */
#include "ps_native.h"

static inline int item_of(const ps_ctx *c) { return KEY_ID(c->key); } /* 'itemIx (cKey c)' */
static inline ps_relay use_own_item(ps_env *E, const ps_ctx *c) { use_item(E, c->holder, c->key); return KEEP; }
static inline bool eat_own(ps_env *E, const ps_ctx *c) { return eat_item(E, c->holder, false, c->holder, c->key); }

/* ---- Pickpocket, Berserk, boosts on a knock-out */
NATIVE(PickpocketAfterMoveSecondary) {
  const ps_mon *m = holder_mon(E, c);
  if (c->source < 0 || !c->mv || c->source == c->holder || !c->mv->contact || m->item >= 0 || m->switch_flag != SW_NONE || m->force_switch ||
      mon_of(E, c->source)->switch_flag == SW_FORCED)
    return KEEP;
  int src = c->source, took = take_item(E, src, c->holder);
  if (took >= 0 && !set_item(E, c->holder, took)) restore_item(E, src, took);
  return KEEP;
}
NATIVE(BerserkDamage) {
  bool single = key_kind_is(c->effect, K_MOVE) && c->mv && c->mv->hits == HITS_ONE && !suppressing_secondaries(E);
  set_own_a(E, c, single ? 0 : 1);
  return KEEP;
}
NATIVE(BerserkAfterMoveSecondary) {
  set_own_a(E, c, 1);
  const ps_mon *m = holder_mon(E, c);
  const ps_side *s = side_of(E, PLAYER(c->holder));
  if (c->source < 0 || r.tag != R_INT || !c->mv || c->source == c->holder || m->hp <= 0 || r.i <= 0) return KEEP;
  if (s->att_owner != (c->holder & 7) || !s->n_attackers) return KEEP; /* 'lastAttackedBy' */
  int damage = c->mv->hits != HITS_ONE ? r.i : s->attackers[s->n_attackers - 1].damage;
  if (!(m->hp * 2 <= m->max_hp && (m->hp + damage) * 2 > m->max_hp)) return KEEP;
  ps_boosts t = one_boost(S_SPA, 1);
  if (c->key == KEY(K_ABILITY, AB_angershell))
    t = (ps_boosts){.n = 5, .at = {{S_ATK, 1}, {S_SPA, 1}, {S_SPE, 1}, {S_DEF, -1}, {S_SPD, -1}}};
  boost_mon(E, c->holder, NULL, c->key, c->holder, &t);
  return KEEP;
}
static ps_relay after_faint_boost(ps_env *E, const ps_ctx *c, ps_relay r, int stat, int neigh) { /* 'NAfterFaintBoost' */
  if (!key_kind_is(c->effect, K_MOVE) || r.tag != R_INT) return KEEP;
  boost_one(E, c->holder, NULL, neigh >= 0 ? KEY(K_ABILITY, neigh) : c->key, c->holder, stat, r.i);
  return KEEP;
}
NATIVE(AfterFaintBoost_BAtk) { return after_faint_boost(E, c, r, S_ATK, PS_NONE); }
NATIVE(AfterFaintBoost_BAtk_chillingneigh) { return after_faint_boost(E, c, r, S_ATK, AB_chillingneigh); }
NATIVE(AfterFaintBoost_BSpa) { return after_faint_boost(E, c, r, S_SPA, PS_NONE); }
NATIVE(AfterFaintBoost_BSpa_grimneigh) { return after_faint_boost(E, c, r, S_SPA, AB_grimneigh); }

/* ---- Abilities that edit a move or what an event asks of it */
NATIVE(ShieldDustModifySecondaries) {
  if (r.tag != R_SECONDARIES) return KEEP;
  ps_mv *mv = r.p;
  int n = 0;
  for (int i = 0; i < mv->secondaries_n; i++) if (mv->secondaries[i].n_self) mv->secondaries[n++] = mv->secondaries[i];
  mv->secondaries_n = (uint8_t)n;
  return KEEP;
}
NATIVE(PressureDeductPP) { return c->source >= 0 && PLAYER(c->source) == PLAYER(c->holder) ? KEEP : RINT(1); }
NATIVE(PranksterModifyPriority) { return c->mv && r.tag == R_INT && c->mv->status ? RINT(r.i + 1) : KEEP; }
NATIVE(LiberoPrepareHit) {
  ps_mon *m = holder_mon(E, c);
  const ps_mv *mv = c->mv;
  if (!mv || m->ability_state.a == 1 || mv->has_bounced || mv->calls_move || mv->future_move || mv->type == TY_NONE) return KEEP;
  ps_types t = mon_types(E, c->holder);
  if ((t.t[1] == TY_NONE && t.t[2] == TY_NONE && t.t[0] == mv->type) || mv->type == TY_Stellar || m->terastallized || is_arceus_like(E, m->species)) return KEEP;
  set_req_flag(m, RQ_TYPE_UNKNOWN, false);
  m->apparent_type = -1;
  m->type1 = mv->type;
  m->type2 = TY_NONE;
  m->added_type = TY_NONE;
  m->ability_state.a = 1;
  return KEEP;
}
NATIVE(LiquidVoiceModifyType) { if (r.tag == R_MOVEEDITS && c->mv && c->mv->sound) ((ps_mv *)r.p)->type = TY_Water; return KEEP; }
NATIVE(InfiltratorModifyMove) { if (r.tag == R_MOVEEDITS) ((ps_mv *)r.p)->infiltrates = true; return KEEP; }
NATIVE(MoldBreakerModifyMove) { if (r.tag == R_MOVEEDITS) ((ps_mv *)r.p)->ignore_ability = true; return KEEP; }

/* ---- Neutralizing Gas, Imposter, Illusion */
NATIVE(NeutralizingGasSwitchIn) {
  holder_mon(E, c)->ability_state.a = 0;
  int at[2], n = get_all_active(E, false, at);
  for (int i = 0; i < n; i++) {
    int a = at[i];
    if (!has_item(E, a, IT_abilityshield) && mon_of(E, a)->illusion != -1) single_event(E, EV_End, KEY(K_ABILITY, AB_illusion), a, c->holder, NULL, RNONE);
  }
  return KEEP;
}
NATIVE(ImposterSwitchIn) {
  int p = !PLAYER(c->holder);
  if (side_of(E, p)->has_active) transform_into(E, c->holder, active_actor(E, p), c->key);
  return KEEP;
}
NATIVE(IllusionDamagingHit) {
  const ps_mon *m = holder_mon(E, c);
  if (m->illusion != -1) single_event(E, EV_End, KEY(K_ABILITY, m->ability), c->holder, c->source, NULL, RNONE);
  return KEEP;
}
NATIVE(IllusionEnd) { holder_mon(E, c)->illusion = -1; return KEEP; }
NATIVE(IllusionFaint) { holder_mon(E, c)->illusion = -1; return KEEP; }
NATIVE(ImprisonDisable) {
  const ps_mon *m = holder_mon(E, c);
  ps_mon *t = mon_of(E, c->target);
  for (int i = 0; i < t->n_moves; i++)
    for (int k = 0; k < m->n_moves; k++)
      if (m->moves[k].move != MV_struggle && m->moves[k].move == t->moves[i].move) { disable_slot_hidden(t, i); break; }
  set_req_flag(t, RQ_MAYBE_DISABLED, true);
  return KEEP;
}
NATIVE(ImprisonBeforeMove) {
  const ps_mon *m = holder_mon(E, c);
  if (!c->mv || c->mv->ix == MV_struggle) return KEEP;
  for (int i = 0; i < m->n_moves; i++) if (m->moves[i].move == c->mv->ix) return STOP;
  return KEEP;
}
NATIVE(NeutralizingGasEnd) {
  ps_mon *m = holder_mon(E, c);
  int at[2], n = get_all_active(E, false, at);
  if (m->transformed) return KEEP;
  for (int i = 0; i < n; i++) if (at[i] != c->holder && has_ability(E, at[i], AB_neutralizinggas)) return KEEP;
  if (m->ability_state.a == 1) return KEEP;
  m->ability_state.a = 1;
  speed_sort_actors(E, at, n);
  for (int i = 0; i < n; i++) {
    int a = at[i];
    if (a == c->holder) continue;
    int ability = mon_of(E, a)->ability;
    if (ability_effect(E->dx, ability)->cant_suppress || has_item(E, a, IT_abilityshield)) continue;
    single_event(E, EV_Start, KEY(K_ABILITY, ability), a, -1, NULL, RNONE);
    if (ability == AB_gluttony) mon_of(E, a)->ability_state.a = 0;
  }
  return KEEP;
}
NATIVE(MagicBounce) {
  if (!c->mv || c->source < 0 || c->source == c->holder || c->mv->has_bounced || !c->mv->reflectable || is_semi_invulnerable(E, c->holder)) return KEEP;
  return (ps_relay){R_BOUNCE, 0, NULL};
}

/* ---- Sleep, confusion, attraction */
NATIVE(SlpStart) {
  int t = roll(E, 2, 5);
  ps_effect_state *st = own_state(E, c);
  if (st) { st->a = t; st->b = t; }
  return KEEP;
}
NATIVE(SlpBeforeMove) {
  int t = holder_mon(E, c)->status_state.a - (has_ability(E, c->holder, AB_earlybird) ? 2 : 1);
  set_own_a(E, c, t);
  if (t <= 0) { cure_status(E, c->holder); return KEEP; }
  return c->mv && c->mv->sleep_usable ? KEEP : STOP;
}
NATIVE(ConfusionStart) {
  int t = roll(E, move_is(c->mv, MV_axekick) ? 3 : 2, 6);
  set_own_a(E, c, t);
  return KEEP;
}
NATIVE(ConfusionBeforeMove) {
  const ps_effect_state *es = vol_state(E, c->holder, KEY_ID(c->key));
  int t = (es ? es->a : -1) - 1;
  set_own_a(E, c, t);
  if (t == 0) { remove_volatile_end(E, c->holder, C_Confusion); return KEEP; }
  if (!random_chance(E, 33, 100)) return KEEP;
  const ps_mon *m = holder_mon(E, c);
  int8_t atk_stage = m->boosts[S_ATK], def_stage = m->boosts[S_DEF];
  int atk = m->stats[S_ATK], def = has_pseudo(E, FC_wonderroom) ? m->stats[S_SPD] : m->stats[S_DEF], level = m->level;
  ps_active_move saved = E->b->active_move;
  E->b->active_move.present = 0;
  int atk_s = modify_boost(E, c->holder, S_ATK, atk_stage);
  int def_s = modify_boost(E, c->holder, S_DEF, def_stage);
  E->b->active_move = saved;
  int roll16 = roll(E, 0, 16);
  int base = (int)(trunc32(base_damage(level, 40, boosted_stat(atk, atk_s), boosted_stat(def, def_s)) + 2) % 65536);
  int dmg = max_i(1, (int)trunc32(trunc32((int64_t)base * (100 - roll16)) / 100));
  ps_mv confused = E->dx->moves[E->dx->n_moves];
  confused.ix = -1;
  confused.sym = 0;
  confused.type = TY_NONE;
  confused.struggle_recoil = false;
  damage_mon(E, c->holder, c->holder, &confused, MOVE_CAUSE, dmg);
  return STOP;
}
NATIVE(AttractStart) {
  if (c->source < 0) return STOP;
  int mine = holder_mon(E, c)->gender, theirs = mon_of(E, c->source)->gender;
  if (!((mine == 0 && theirs == 1) || (mine == 1 && theirs == 0))) return STOP;
  set_own_a(E, c, c->source); /* 'actorCode' is the actor */
  return truthy(run_event(E, EV_Attract, c->holder, c->source, NULL, RNONE)) ? KEEP : STOP;
}
NATIVE(AttractUpdate) {
  const ps_effect_state *es = vol_state(E, c->holder, KEY_ID(c->key));
  int src = es ? es->a : 0;
  if (!mon_of(E, src)->active) remove_volatile_end(E, c->holder, C_Attract);
  return KEEP;
}
NATIVE(AttractBeforeMove) { return random_chance(E, 1, 2) ? STOP : KEEP; }
NATIVE(CuteCharmDamagingHit) {
  if (c->mv && c->source >= 0 && check_contact(E, c->mv, c->source) && random_chance(E, 3, 10)) add_volatile(E, c->source, C_Attract, c->holder, NULL, c->key);
  return KEEP;
}
NATIVE(PoisonPuppeteerAfterSetStatus) {
  if (c->source < 0 || !key_kind_is(c->effect, K_MOVE) || r.tag != R_TEXT) return KEEP;
  if (E->dx->species[mon_of(E, c->source)->base_species].base_species != SP_pecharunt || c->source != c->holder || c->target == c->source) return KEEP;
  if (r.i == SYM_psn || r.i == SYM_tox) add_volatile(E, c->target, C_Confusion, c->source, NULL, c->key);
  return KEEP;
}

/* ---- Locked and charging moves */
NATIVE(LockedMoveStart) {
  int t = roll(E, 2, 4);
  ps_effect_state *st = own_state(E, c);
  if (st) { st->a = t; st->b = c->mv ? c->mv->ix : -1; }
  return KEEP;
}
NATIVE(LockedMoveRestart) { ps_effect_state *st = own_state(E, c); if (st && st->a >= 2) st->duration = 2; return KEEP; }
NATIVE(LockedMoveResidual) {
  if (holder_mon(E, c)->status == ST_SLP) { remove_volatile(E, c->holder, C_LockedMove); return KEEP; }
  ps_effect_state *st = own_state(E, c);
  if (st) st->a -= 1;
  return KEEP;
}
NATIVE(LockedMoveAfterMove) {
  const ps_effect_state *st = own_state(E, c);
  if (st && st->duration == 1) remove_volatile_end(E, c->holder, C_LockedMove);
  return KEEP;
}
NATIVE(LockedMoveEnd) {
  if (own_a(E, c, 0) <= 1) add_volatile(E, c->holder, C_Confusion, -1, NULL, c->key);
  return KEEP;
}
/* 'stateMoveId': the move that a or b of the state names, -1 for none */
static int state_move(ps_env *E, const ps_ctx *c, bool second) {
  const ps_effect_state *st = own_state(E, c);
  int ix = st ? (second ? st->b : st->a) : -1;
  return ix >= 0 ? ix : -1;
}
static ps_relay lock_text(ps_env *E, int move) { return RTEXT(move >= 0 ? E->dx->moves[move].sym : 0); }
NATIVE(LockedMoveLockMove) { return lock_text(E, state_move(E, c, true)); }
NATIVE(MustRechargeBeforeMove) {
  remove_volatile_end(E, c->holder, C_MustRecharge);
  remove_volatile_end(E, c->holder, C_Truant);
  return RNULL;
}
static int cond_of_sym(ps_env *E, int sym) { /* 'condByName' of a move's id */
  for (int i = 0; i < C_COUNT; i++) if (E->dx->effects[i].sym == sym) return i;
  return -1;
}
NATIVE(TwoTurnMoveStart) {
  const ps_mv *mv = c->mv;
  if (!mv) return KEEP;
  set_own_a(E, c, mv->ix);
  int cond = cond_of_sym(E, mv->sym);
  if (cond >= 0) add_volatile(E, c->holder, cond, c->source, NULL, c->key);
  bool fainted = c->source >= 0 && mon_of(E, c->source)->fainted;
  if (mv->source_effect >= 0 && mv->target != T_SELF && fainted) roll(E, 0, 1);
  run_event(E, EV_PrepareHit, c->holder, c->source, mv, RNONE);
  return KEEP;
}
NATIVE(TwoTurnMoveEnd) {
  int move = state_move(E, c, false), cond = move >= 0 ? cond_of_sym(E, E->dx->moves[move].sym) : -1;
  if (cond >= 0) remove_volatile_end(E, c->holder, cond);
  return KEEP;
}
NATIVE(TwoTurnMoveLockMove) { return lock_text(E, state_move(E, c, false)); }
NATIVE(TwoTurnMoveMoveAborted) { remove_volatile_end(E, c->holder, C_TwoTurnMove); return KEEP; }
NATIVE(SolarBasePower) {
  int w = effective_weather_of(E, c->holder);
  return chain_if(c, w >= 0 && (w == FC_raindance || w == FC_primordialsea || w == FC_sandstorm || w == FC_hail || w == FC_snowscape), 1, 2);
}
NATIVE(PowerHerbChargeMove) { return use_item(E, c->holder, c->key) ? STOP : KEEP; }

/* ---- Slot conditions: Wish, Healing Wish, Future Sight */
NATIVE(SlotRestart) { return STOP; }
NATIVE(WishStart) {
  int max = c->source >= 0 ? mon_of(E, c->source)->max_hp : 1;
  ps_effect_state *st = own_state(E, c);
  if (st) {
    st->a = max_i(1, max / 2) + 1024 * (c->source >= 0 ? c->source & 7 : 0);
    st->b = (E->b->turn - 1) % 256;
  }
  return KEEP;
}
NATIVE(WishResidual) {
  const ps_effect_state *st = own_state(E, c);
  if (c->owner >= 18 && c->owner < 20 && st && (E->b->turn - 1) % 256 > st->b) remove_slot_condition(E, c->owner - 18, KEY_ID(c->key), false);
  return KEEP;
}
NATIVE(WishEnd) {
  const ps_effect_state *st = own_state(E, c);
  if (st && !holder_mon(E, c)->fainted) battle_heal(E, c->holder, c->holder, NULL, c->key, st->a & 1023);
  return KEEP;
}
NATIVE(HealingWishSwitchIn) { single_event(E, EV_Swap, c->key, c->owner, -1, NULL, RNONE); return KEEP; }
static ps_relay healing_wish_swap(ps_env *E, const ps_ctx *c, bool with_pp) { /* 'healingWishSwap' */
  ps_mon *m = holder_mon(E, c);
  bool short_pp = false;
  if (with_pp) for (int i = 0; i < m->n_moves; i++) short_pp |= m->moves[i].pp < m->moves[i].max_pp;
  if (m->fainted || !(m->hp < m->max_hp || m->status != ST_NONE || short_pp)) return KEEP;
  if (m->status != ST_NONE) clear_status(E, c->holder);
  m->hp = m->max_hp;
  if (with_pp) for (int i = 0; i < m->n_moves; i++) m->moves[i].pp = m->moves[i].max_pp;
  if (c->owner >= 18 && c->owner < 20) remove_slot_condition(E, c->owner - 18, KEY_ID(c->key), false);
  return KEEP;
}
NATIVE(HealingWishSwap) { return healing_wish_swap(E, c, false); }
NATIVE(LunarDanceSwap) { return healing_wish_swap(E, c, true); }
NATIVE(FutureMoveStart) { set_own_a(E, c, E->b->turn + 1); return KEEP; }
NATIVE(FutureMoveResidual) {
  const ps_effect_state *st = own_state(E, c);
  return st && (E->b->turn - 1) % 256 >= st->a ? (ps_relay){R_FUTURE, 0, NULL} : KEEP;
}

/* ---- Berries */
NATIVE(BerserkTryEatItem) {
  if (r.tag != R_TEXT || holder_mon(E, c)->ability_state.a != 0) return KEEP;
  switch (r.i) {
    case SYM_aguavberry: case SYM_enigmaberry: case SYM_figyberry: case SYM_iapapaberry: case SYM_magoberry: case SYM_sitrusberry: case SYM_wikiberry: case SYM_oranberry:
    case SYM_berryjuice: return STOP;
    default: return KEEP;
  }
}
NATIVE(SitrusUpdate) {
  const ps_mon *m = holder_mon(E, c);
  if (m->hp * 2 <= m->max_hp) eat_own(E, c);
  return KEEP;
}
NATIVE(SitrusTryEatItem) {
  return truthy(run_event_eff(E, c->key, EV_TryHeal, c->holder, -1, NULL, RINT(max_i(1, holder_mon(E, c)->max_hp / 4)))) ? KEEP : STOP;
}
NATIVE(SitrusEat) { battle_heal(E, c->holder, c->source, NULL, c->key, max_i(1, holder_mon(E, c)->max_hp / 4)); return KEEP; }
NATIVE(PinchBerryUpdate) { if (pinch_berry_ready(E, c->holder)) eat_own(E, c); return KEEP; }
NATIVE(LansatEat) { add_volatile(E, c->holder, C_FocusEnergy, -1, NULL, c->key); return KEEP; }
NATIVE(SalacEat) { boost_one(E, c->source, NULL, c->key, c->holder, S_SPE, 1); return KEEP; }
NATIVE(KeeAfterMoveSecondary) {
  const ps_mv *mv = c->mv;
  if (!mv) return KEEP;
  bool wants;
  if (item_of(c) == IT_marangaberry) wants = !mv->physical && !mv->status;
  else {
    bool present_heal = false;
    if (mv->ix == MV_present) for (int i = 0; i < mv->on_hit_n; i++) present_heal |= E->dx->moveeffects[mv->on_hit + i].kind == FX_HEAL;
    wants = mv->physical && !present_heal;
  }
  if (wants) eat_item(E, c->holder, false, -1, c->key);
  return KEEP;
}
NATIVE(KeeEat) { boost_one(E, c->source, NULL, c->key, c->holder, item_of(c) == IT_marangaberry ? S_SPD : S_DEF, 1); return KEEP; }
NATIVE(LumAfterSetStatus) { eat_own(E, c); return KEEP; }
NATIVE(LumUpdate) { if (holder_mon(E, c)->status != ST_NONE || has_vol(E, c->holder, C_Confusion)) eat_own(E, c); return KEEP; }
NATIVE(LumEat) {
  cure_status(E, c->holder);
  remove_volatile_end(E, c->holder, C_Confusion);
  return KEEP;
}
NATIVE(ChestoUpdate) { if (holder_mon(E, c)->status == ST_SLP) eat_own(E, c); return KEEP; }
NATIVE(ChestoEat) { if (holder_mon(E, c)->status == ST_SLP) cure_status(E, c->holder); return KEEP; }
static int resist_berry_type(int item) { /* 'resistBerryType' */
  switch (item) {
    case IT_shucaberry: return TY_Ground; case IT_colburberry: return TY_Dark; case IT_tangaberry: return TY_Bug; case IT_chopleberry: return TY_Fighting;
    case IT_roseliberry: return TY_Fairy; case IT_babiriberry: return TY_Steel; case IT_chartiberry: return TY_Rock; case IT_cobaberry: return TY_Flying;
    case IT_habanberry: return TY_Dragon; case IT_kasibberry: return TY_Ghost; case IT_kebiaberry: return TY_Poison; case IT_occaberry: return TY_Fire;
    case IT_passhoberry: return TY_Water; case IT_payapaberry: return TY_Psychic; case IT_rindoberry: return TY_Grass; case IT_wacanberry: return TY_Electric;
    case IT_yacheberry: return TY_Ice; default: return TY_NONE;
  }
}
NATIVE(ResistBerry) {
  const ps_mv *mv = c->mv;
  int type = resist_berry_type(item_of(c));
  if (!mv || type == TY_NONE || mv->type != type || hit_type_mod(E, c->holder, mv) <= 0) return KEEP;
  if (has_vol(E, c->holder, C_Substitute) && !mv->bypass_sub && !mv->infiltrates) return KEEP;
  return chain_if(c, eat_item(E, c->holder, false, c->target, c->key), 1, 2);
}
static bool mycelium_holds_back(ps_env *E, const ps_ctx *c) { return c->mv && c->mv->status && has_ability(E, c->holder, AB_myceliummight); }
NATIVE(CustapFractionalPriority) {
  if (mycelium_holds_back(E, c) || r.tag != R_INT || r.i > 0 || !pinch_berry_ready(E, c->holder)) return KEEP;
  return eat_own(E, c) ? RINT(1) : KEEP;
}
NATIVE(QuickClawFractionalPriority) {
  if (mycelium_holds_back(E, c) || r.tag != R_INT || r.i > 0) return KEEP;
  return random_chance(E, 1, 5) ? RINT(1) : KEEP;
}

/* ---- Reactive items */
NATIVE(FlingUpdate) {
  ps_mon *m = holder_mon(E, c);
  int ix = m->item;
  set_item(E, c->holder, -1);
  m->last_item = (int16_t)ix;
  m->used_item = 1;
  run_event(E, EV_AfterUseItem, c->holder, -1, NULL, RTEXT(item_sym(E->dx, ix)));
  remove_volatile(E, c->holder, C_Fling);
  return KEEP;
}
NATIVE(AirBalloonDamagingHit) {
  ps_mon *m = holder_mon(E, c);
  int ix = m->item;
  m->item = -1;
  m->item_state = (ps_effect_state){.a = -1, .b = -1};
  heard_mon(E, c->holder);
  run_event(E, EV_AfterUseItem, c->holder, -1, NULL, RTEXT(item_sym(E->dx, ix)));
  return KEEP;
}
NATIVE(FocusSash) {
  const ps_mon *m = holder_mon(E, c);
  int hp = m->hp;
  if (!key_kind_is(c->effect, K_MOVE) || r.tag != R_INT || hp != m->max_hp || r.i < hp) return KEEP;
  return use_item(E, c->holder, c->key) ? RINT(hp - 1) : KEEP;
}
NATIVE(LoadedDiceModifyMove) { if (r.tag == R_MOVEEDITS && c->mv && c->mv->multi_accuracy) ((ps_mv *)r.p)->multi_accuracy = false; return KEEP; }
NATIVE(WeaknessPolicy) {
  const ps_mv *mv = c->mv;
  if (mv && mv->damage == DAMAGE_NONE && !move_spec(E, mv, EV_DamageCallback) && mv->hit_type_mod > 0) use_item(E, c->holder, c->key);
  return KEEP;
}
NATIVE(ThroatSpray) { return c->mv && c->mv->sound ? use_own_item(E, c) : KEEP; }
NATIVE(MentalHerbUpdate) {
  static const uint8_t cures[6] = {C_Attract, C_Taunt, C_Encore, C_Torment, C_Disable, C_HealBlock};
  bool held = false;
  for (int i = 0; i < 6; i++) held |= has_vol(E, c->holder, cures[i]);
  if (held && use_item(E, c->holder, c->key)) mental_herb_cure(E, c->holder);
  return KEEP;
}

/* ---- Mirror Herb: 'stored_boosts' of its state */
NATIVE(MirrorHerbFoeAfterBoost) {
  if (by_ability(c, AB_opportunist) || c->effect == KEY(K_ITEM, IT_mirrorherb) || r.tag != R_BOOSTS) return KEEP;
  const ps_boosts *t = r.p;
  bool any = false;
  for (int i = 0; i < t->n; i++) any |= t->at[i].by > 0;
  ps_effect_state *st = own_state(E, c);
  if (!any || !st) return KEEP;
  ps_boosts had = stored_boosts(st);
  int8_t stat[8];
  int by[8], n = had.n;
  for (int i = 0; i < n; i++) { stat[i] = had.at[i].stat; by[i] = had.at[i].by; }
  for (int i = 0; i < t->n; i++) {
    int k = 0;
    if (t->at[i].by <= 0) continue;
    while (k < n && stat[k] != t->at[i].stat) k++;
    if (k == n) { PS_LIMIT(E, n < 7); stat[n] = t->at[i].stat; by[n++] = 0; }
    by[k] += t->at[i].by;
  }
  store_boosts(st, stat, by, n);
  return KEEP;
}
NATIVE(MirrorHerbTrigger) { return stored_boosts(&holder_mon(E, c)->item_state).n ? use_own_item(E, c) : KEEP; }
NATIVE(MirrorHerbUse) {
  ps_boosts t = stored_boosts(&holder_mon(E, c)->item_state);
  boost_mon(E, -1, NULL, c->key, c->holder, &t);
  return KEEP;
}
NATIVE(MirrorHerbEnd) { ps_effect_state *st = own_state(E, c); if (st) st->a = st->b = -1; return KEEP; }

/* ---- Secondary effects and other edits of a move */
NATIVE(SereneGraceModifyMove) {
  if (r.tag != R_MOVEEDITS) return KEEP;
  ps_mv *mv = r.p;
  for (int i = 0; i < mv->secondaries_n; i++) mv->secondaries[i].chance *= 2;
  if (mv->self_chance >= 0) mv->self_chance *= 2;
  return KEEP;
}
NATIVE(SheerForceModifyMove) {
  if (r.tag != R_MOVEEDITS || !c->mv || !c->mv->secondaries_n || c->mv->sheer_force_boost) return KEEP;
  ps_mv *mv = r.p;
  mv->secondaries_n = 0;
  mv->self_n = 0;
  mv->has_sheer_force = true;
  return KEEP;
}
NATIVE(SheerForceBasePower) { return chain_if(c, c->mv && (c->mv->has_sheer_force || c->mv->sheer_force_boost), 5325, 4096); }
NATIVE(SkillLinkModifyMove) {
  if (r.tag != R_MOVEEDITS) return KEEP;
  ps_mv *mv = r.p;
  if (mv->hits == HITS_TWO_TO_FIVE) mv->hits = 5;
  mv->multi_accuracy = false;
  return KEEP;
}
NATIVE(FlinchModifyMove) {
  if (r.tag != R_MOVEEDITS || !c->mv || c->mv->status) return KEEP;
  ps_mv *mv = r.p;
  for (int i = 0; i < mv->secondaries_n; i++)
    for (int k = 0; k < mv->secondaries[i].n_target; k++)
      if (E->dx->moveeffects[mv->secondaries[i].target + k].kind == FX_FLINCH) return KEEP;
  PS_LIMIT(E, mv->secondaries_n < PS_MAX_SECONDARIES);
  mv->secondaries[mv->secondaries_n++] = (ps_secondary){.chance = 10, .target = (uint16_t)(E->dx->fx_extra + XFX_FLINCH), .n_target = 1};
  return KEEP;
}
NATIVE(StrongJawBasePower) { return chain_if(c, c->mv && (c->mv->flags >> MF_Bite & 1), 3, 2); }
NATIVE(UnseenFistModifyMove) { if (r.tag == R_MOVEEDITS && c->mv && c->mv->contact) ((ps_mv *)r.p)->protect = false; return KEEP; }
static void ignore_fighting_normal(ps_mv *mv) { /* 'ignoreFightingNormal' */
  if (!mv->ignore_immunity) mv->ignore_immunity_types |= 1u << TY_Fighting | 1u << TY_Normal;
}
NATIVE(ScrappyModifyMove) { if (r.tag == R_MOVEEDITS) ignore_fighting_normal(r.p); return KEEP; }
NATIVE(MindsEyeModifyMove) {
  if (r.tag != R_MOVEEDITS) return KEEP;
  ((ps_mv *)r.p)->ignore_evasion = true;
  ignore_fighting_normal(r.p);
  return KEEP;
}
NATIVE(TypeChangerModifyType) {
  const ps_mv *mv = c->mv;
  if (r.tag != R_MOVEEDITS || !mv || mv->type != TY_Normal) return KEEP;
  if (mv->ix == MV_judgment || mv->ix == MV_multiattack || mv->ix == MV_naturalgift || mv->ix == MV_revelationdance || mv->ix == MV_technoblast ||
      mv->ix == MV_terrainpulse || mv->ix == MV_weatherball || (mv->ix == MV_terablast && holder_mon(E, c)->terastallized))
    return KEEP;
  ps_mv *edit = r.p;
  edit->type = KEY_ID(c->key) == AB_galvanize ? TY_Electric : TY_Fairy;
  edit->type_changer_boosted = (int16_t)KEY_ID(c->key);
  return KEEP;
}
NATIVE(TypeChangerBasePower) { return chain_if(c, c->mv && c->mv->type_changer_boosted == KEY_ID(c->key), 4915, 4096); }
NATIVE(TypeHitUseItem) {
  int item = item_of(c);
  int type = item == IT_absorbbulb || item == IT_luminousmoss ? TY_Water : item == IT_cellbattery ? TY_Electric : item == IT_snowball ? TY_Ice : TY_NONE;
  return type != TY_NONE && of_type(c->mv, type) ? use_own_item(E, c) : KEEP;
}
NATIVE(AdrenalineOrbAfterBoost) {
  if (r.tag != R_BOOSTS || !by_ability(c, AB_intimidate) || holder_mon(E, c)->boosts[S_SPE] == 6) return KEEP;
  const ps_boosts *t = r.p;
  for (int i = 0; i < t->n; i++) if (t->at[i].stat == S_ATK && t->at[i].by == 0) return KEEP;
  return use_own_item(E, c);
}
static bool big_root_cause(const ps_ctx *c) { /* 'bigRootCause' */
  if (c->effect == KEY_NONE) return false;
  switch (KEY_KIND(c->effect)) {
    case K_DRAIN: return true;
    case K_VOLATILE: return KEY_ID(c->effect) == C_LeechSeed || KEY_ID(c->effect) == C_Ingrain || KEY_ID(c->effect) == C_AquaRing;
    case K_MOVE: return move_is(c->mv, MV_strengthsap);
    default: return false;
  }
}
NATIVE(BigRootTryHeal) { return chain_if(c, r.tag == R_INT && big_root_cause(c), 5324, 4096); }
NATIVE(DestinyKnotAttract) {
  if (c->source >= 0 && c->source != c->holder && !has_vol(E, c->source, C_Attract)) add_volatile(E, c->source, C_Attract, c->holder, NULL, c->key);
  return KEEP;
}
NATIVE(FocusBandDamage) {
  bool saved = random_chance(E, 1, 10);
  int hp = holder_mon(E, c)->hp;
  return saved && key_kind_is(c->effect, K_MOVE) && r.tag == R_INT && r.i >= hp ? RINT(hp - 1) : KEEP;
}
NATIVE(NormalGemTryPrimaryHit) {
  const ps_mv *mv = c->mv;
  if (!mv || c->target == c->holder || mv->status || (mv->flags >> MF_PledgeCombo & 1) || mv->type != TY_Normal) return KEEP;
  if (use_item(E, c->holder, c->key)) add_volatile(E, c->holder, C_Gem, c->holder, NULL, c->key);
  return KEEP;
}
NATIVE(GemBasePower) { return chained(c, 5325, 4096); }
NATIVE(RoomServiceStart) { return has_pseudo(E, FC_trickroom) && !ignoring_item(E, c->holder) ? use_own_item(E, c) : KEEP; }
NATIVE(ShellBellAfterMoveSecondarySelf) {
  if (c->mv && c->mv->total_damage > 0 && !holder_mon(E, c)->force_switch) battle_heal(E, c->holder, c->source, NULL, c->key, max_i(1, c->mv->total_damage / 8));
  return KEEP;
}
NATIVE(WhiteHerbTrigger) {
  const ps_mon *m = holder_mon(E, c);
  bool negative = false;
  for (int i = 0; i < 7; i++) negative |= m->boosts[i] < 0;
  return negative ? use_own_item(E, c) : KEEP;
}
NATIVE(WhiteHerbUse) {
  ps_mon *m = holder_mon(E, c);
  for (int i = 0; i < 7; i++) if (m->boosts[i] < 0) m->boosts[i] = 0;
  return KEEP;
}
NATIVE(WideLens) { return chain_if(c, r.tag == R_INT, 4505, 4096); }
NATIVE(ScopeLens) { return r.tag == R_INT ? RINT(r.i + 1) : KEEP; }
NATIVE(StickyBarbResidual) { return keep_after_damage(E, c, max_i(1, holder_mon(E, c)->max_hp / 8)); }
NATIVE(StickyBarbHit) {
  int src = c->source;
  if (src < 0 || !c->mv || src == c->holder || !check_contact(E, c->mv, src) || mon_of(E, src)->item >= 0) return KEEP;
  int took = take_item(E, c->holder, -1);
  if (took >= 0) set_item(E, src, took);
  return KEEP;
}
NATIVE(PunchingGloveBasePower) { return chain_if(c, c->mv && c->mv->punch, 4506, 4096); }
NATIVE(PunchingGloveModifyMove) { if (r.tag == R_MOVEEDITS && c->mv && c->mv->punch) ((ps_mv *)r.p)->contact = false; return KEEP; }

/* ---- The Metronome item */
NATIVE(MetronomeItemStart) { add_volatile(E, c->holder, C_Metronome, -1, NULL, c->key); return KEEP; }
NATIVE(MetronomeStart) { ps_effect_state *st = own_state(E, c); if (st) { st->a = 0; st->b = -1; } return KEEP; }
NATIVE(MetronomeTryMove) {
  if (!has_item(E, c->holder, IT_metronome)) { remove_volatile(E, c->holder, C_Metronome); return KEEP; }
  if (!c->mv || c->mv->calls_move) return KEEP;
  int cur = c->mv->ix == MV_struggle ? -2 : c->mv->ix;
  ps_effect_state *st = own_state(E, c);
  if (!st) return KEEP;
  int num = st->a, last = st->b;
  st->a = last == cur && holder_mon(E, c)->move_last_turn == MR_TRUE ? num + 1 : has_vol(E, c->holder, C_TwoTurnMove) ? (last != cur ? 1 : num + 1) : 0;
  st->b = cur;
  return KEEP;
}
NATIVE(MetronomeModifyDamage) {
  static const int16_t by[6] = {4096, 4915, 5734, 6553, 7372, 8192};
  return chained(c, by[max_i(0, min_i(5, own_a(E, c, 0)))], 4096);
}
NATIVE(AdaptabilityModifySTAB) {
  if (!c->mv || r.tag != R_INT) return KEEP;
  ps_types t = mon_types(E, c->holder);
  int type = c->mv->type;
  return type == t.t[0] || type == t.t[1] || type == t.t[2] ? RINT(r.i == 8192 ? 9216 : 8192) : KEEP;
}
