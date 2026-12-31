/* Native handlers: major status, power modifiers, protection, reactive items, hazards, screens and durations (Engine.Dispatch runNative, lines 2115-2784). */
#include "ps_native.h"

/* Logged only, or run at a call site of the turn (ps_move.c) */
KEEPS(ShellSideArmHint)
KEEPS(LogOnly)
KEEPS(ActivateOwn)
KEEPS(WeightPower)
KEEPS(HeavySlamPower)
KEEPS(HexPower)
KEEPS(StoredPower)
KEEPS(AcrobaticsPower)
KEEPS(RisingVoltagePower)
KEEPS(DynamaxTryHit)

/* ---- Major status */
NATIVE(BrnResidual) { return keep_after_damage(E, c, max_i(1, holder_mon(E, c)->max_hp / 16)); }
NATIVE(PsnResidual) { return keep_after_damage(E, c, max_i(1, holder_mon(E, c)->max_hp / 8)); }
NATIVE(ToxStart) { holder_mon(E, c)->status_state.a = 0; return KEEP; }
NATIVE(ToxSwitchIn) { holder_mon(E, c)->status_state.a = 0; return KEEP; }
NATIVE(ToxResidual) {
  ps_mon *m = holder_mon(E, c);
  int stage = m->status_state.a < 15 ? m->status_state.a + 1 : m->status_state.a;
  m->status_state.a = stage;
  return keep_after_damage(E, c, max_i(1, m->max_hp / 16) * stage);
}
NATIVE(ParModifySpe) {
  if (r.tag != R_INT) return KEEP;
  int v = modify(r.i, c->mod);
  if (!has_ability(E, c->holder, AB_quickfeet)) v = v * 50 / 100;
  c->mod = 4096;
  return RINT(v);
}
NATIVE(ParBeforeMove) { return random_chance(E, 1, 4) ? STOP : KEEP; }
NATIVE(FrzBeforeMove) {
  if (c->mv && c->mv->defrost && !(c->mv->ix == MV_burnup && !has_type(E, c->holder, TY_Fire))) return KEEP;
  if (!random_chance(E, 1, 5)) return STOP;
  cure_status(E, c->holder);
  return KEEP;
}
NATIVE(FrzModifyMove) {
  if (c->mv && c->mv->defrost && holder_mon(E, c)->hp > 0) clear_status(E, c->holder);
  return KEEP;
}
NATIVE(FrzAfterMoveSecondary) { if (c->mv && c->mv->thaws_target) cure_status(E, c->holder); return KEEP; }
NATIVE(FrzDamagingHit) { if (of_type(c->mv, TY_Fire)) cure_status(E, c->holder); return KEEP; }
NATIVE(FlinchBeforeMove) { run_event(E, EV_Flinch, c->holder, -1, NULL, RNONE); return STOP; }

/* ---- Power and damage */
NATIVE(PowerSpotBasePower) { return chain_if(c, c->target != c->holder, 5325, 4096); }
NATIVE(BatteryBasePower) { return chain_if(c, c->target != c->holder && special(c->mv), 5325, 4096); }
NATIVE(Technician) { return chain_if(c, r.tag == R_INT && modify(r.i, c->mod) <= 60, 3, 2); }
NATIVE(WiseGlasses) { return chain_if(c, special(c->mv), 4505, 4096); }
NATIVE(ExpertBelt) { return chain_if(c, c->mv && c->source >= 0 && hit_type_mod(E, c->source, c->mv) > 0, 4915, 4096); }
NATIVE(FilterLike) { return chain_if(c, c->mv && hit_type_mod(E, c->holder, c->mv) > 0, 3, 4); }
NATIVE(FacadePower) { int st = holder_mon(E, c)->status; return chain_if(c, st != ST_NONE && st != ST_SLP, 2, 1); }
NATIVE(RetaliatePower) { return chain_if(c, side_of(E, PLAYER(c->holder))->fainted_last_turn != -1, 2, 1); }
NATIVE(FusionPower) { return chain_if(c, c->mv && E->b->last_successful == (c->mv->ix == MV_fusionbolt ? MV_fusionflare : MV_fusionbolt), 2, 1); }
NATIVE(PsybladePower) { return chain_if(c, terrain_is(E, FC_electricterrain), 3, 2); }
NATIVE(ExpandingForcePower) { return chain_if(c, terrain_is(E, FC_psychicterrain) && is_grounded(E, c->holder), 3, 2); }
NATIVE(MistyExplosionPower) { return chain_if(c, terrain_is(E, FC_mistyterrain) && is_grounded(E, c->holder), 3, 2); }
NATIVE(FickleBeamPower) { return chain_if(c, random_chance(E, 3, 10), 2, 1); }
NATIVE(VenoshockPower) { int st = c->source >= 0 ? mon_of(E, c->source)->status : ST_NONE; return chain_if(c, st == ST_PSN || st == ST_TOX, 2, 1); }
NATIVE(BrinePower) { const ps_mon *t = c->source >= 0 ? mon_of(E, c->source) : NULL; return chain_if(c, t && t->hp * 2 <= t->max_hp, 2, 1); }
NATIVE(SuperEffectivePower) { return chain_if(c, c->mv && c->source >= 0 && hit_type_mod(E, c->source, c->mv) > 0, 5461, 4096); }
NATIVE(LashOutPower) { return chain_if(c, holder_mon(E, c)->stats_lowered, 2, 1); }
NATIVE(FalseSwipeDamage) { int hp = holder_mon(E, c)->hp; return r.tag == R_INT && r.i >= hp ? RINT(hp - 1) : KEEP; }

/* ---- Roost, Substitute */
NATIVE(RoostStart) { return holder_mon(E, c)->terastallized ? STOP : KEEP; }
NATIVE(SubstituteStart) {
  ps_effect_state *st = vol_state(E, c->holder, C_Substitute);
  if (st) st->a = holder_mon(E, c)->max_hp / 4;
  remove_volatile(E, c->holder, C_PartiallyTrapped);
  return KEEP;
}
NATIVE(SubstituteTryPrimaryHit) { return from_foe(c) && !c->mv->bypass_sub && !c->mv->infiltrates ? (c->mv->status ? RBOOL(0) : RINT(0)) : KEEP; }

/* ---- Abilities that stop a hit or its damage */
NATIVE(GoodAsGoldTryHit) { return from_foe(c) && c->mv->status ? STOP : KEEP; }
NATIVE(WaterAbsorbTryHit) { return absorb_heal(E, c, TY_Water); }
NATIVE(SapSipperTryHit) { return absorb_boost(E, c, TY_Grass, S_ATK); }
KEEPS(SapSipperAllyTryHitSide)
NATIVE(SoundproofTryHit) { return from_foe(c) && c->mv->sound ? STOP : KEEP; }
KEEPS(SoundproofAllyTryHitSide)
NATIVE(BulletproofTryHit) { return c->mv && c->mv->bullet ? STOP : KEEP; }
NATIVE(SturdyTryHit) { return c->mv && c->mv->ohko ? STOP : KEEP; }
NATIVE(SturdyDamage) {
  const ps_mon *m = holder_mon(E, c);
  return key_kind_is(c->effect, K_MOVE) && r.tag == R_INT && m->hp == m->max_hp && r.i >= m->hp ? RINT(m->hp - 1) : KEEP;
}
NATIVE(MagicGuardDamage) { return key_kind_is(c->effect, K_MOVE) ? KEEP : STOP; }
NATIVE(PoisonHealDamage) {
  if (c->effect != KEY(K_STATUS, C_Psn) && c->effect != KEY(K_STATUS, C_Tox)) return KEEP;
  battle_heal(E, c->holder, c->source, NULL, c->key, max_i(1, holder_mon(E, c)->max_hp / 8));
  return STOP;
}
NATIVE(SweetVeilSetStatus) { return r.tag == R_TEXT && r.i == SYM_slp ? RNULL : KEEP; }
NATIVE(SweetVeilTryAddVolatile) { return r.tag == R_TEXT && r.i == SYM_yawn ? STOP : KEEP; }

/* ---- Protection */
NATIVE(StallStart) { set_own_a(E, c, 3); return KEEP; }
NATIVE(StallStallMove) {
  int counter = own_a(E, c, 0);
  bool ok = random_chance(E, 1, counter ? counter : 1);
  if (!ok) remove_volatile(E, c->holder, C_Stall);
  return RBOOL(ok);
}
NATIVE(StallRestart) {
  ps_effect_state *st = own_state(E, c);
  if (st) { if (st->a < 729) st->a *= 3; st->duration = 2; }
  return KEEP;
}
NATIVE(ProtectTryHit) { bool contact; return protect_blocks(E, c, &contact) ? RTEXT(0) : KEEP; }
NATIVE(SpikyShieldTryHit) {
  bool contact;
  if (!protect_blocks(E, c, &contact)) return KEEP;
  if (contact) damage_mon(E, c->source, c->holder, NULL, c->key, max_i(1, mon_of(E, c->source)->max_hp / 8));
  return RTEXT(0);
}
static ps_relay bunker(ps_env *E, const ps_ctx *c, int sid) {
  bool contact;
  if (!protect_blocks(E, c, &contact)) return KEEP;
  if (contact) try_set_status(E, c->source, sid, c->holder, MOVE_CAUSE);
  return RTEXT(0);
}
NATIVE(BanefulBunkerTryHit) { return bunker(E, c, SID_PSN); }
NATIVE(BurningBulwarkTryHit) { return c->mv && c->mv->status ? KEEP : bunker(E, c, SID_BRN); }
NATIVE(EndureDamage) { int hp = holder_mon(E, c)->hp; return key_kind_is(c->effect, K_MOVE) && r.tag == R_INT && r.i >= hp ? RINT(hp - 1) : KEEP; }

/* ---- Counter, Mirror Coat */
NATIVE(CounterStart) { ps_effect_state *st = own_state(E, c); if (st) { st->a = 0; st->b = -1; } return KEEP; }
NATIVE(CounterDamagingHit) {
  if (!c->mv || c->source < 0 || r.tag != R_INT || c->mv->status || c->mv->physical != (c->key == KEY(K_VOLATILE, C_Counter))) return KEEP;
  ps_effect_state *st = own_state(E, c);
  if (st) { st->a = 2 * r.i; st->b = PLAYER(c->source); }
  return KEEP;
}

/* ---- Leaving the field */
NATIVE(RegeneratorSwitchOut) { heal_mon(E, c->holder, holder_mon(E, c)->max_hp / 3); return KEEP; }
NATIVE(NaturalCureSwitchOut) {
  const ps_mon *m = holder_mon(E, c);
  if (m->hp > 0 && m->status != ST_NONE) clear_status(E, c->holder);
  return KEEP;
}
NATIVE(EjectButtonAfterMoveSecondary) {
  ps_mon *m = holder_mon(E, c);
  if (!from_foe(c) || m->hp <= 0 || c->mv->status || c->mv->future_move || !can_switch(E->b, PLAYER(c->holder)) || m->force_switch || switch_forced_any(E)) return KEEP;
  m->switch_flag = SW_FORCED;
  if (use_item(E, c->holder, c->key)) mon_of(E, c->source)->switch_flag = SW_NONE;
  else m->switch_flag = SW_NONE;
  return KEEP;
}
NATIVE(EjectPackAfterBoost) {
  bool fell = false;
  if (r.tag != R_BOOSTS || holder_mon(E, c)->item_state.a == 1 || move_is(c->mv, MV_partingshot)) return KEEP;
  const ps_boosts *t = r.p;
  for (int i = 0; i < t->n; i++) fell |= t->at[i].by < 0;
  if (fell) set_own_a(E, c, 1);
  return KEEP;
}
NATIVE(EjectPackTrigger) {
  if (holder_mon(E, c)->item_state.a != 1) return KEEP;
  use_item(E, c->holder, c->key);
  set_own_a(E, c, -1);
  return KEEP;
}
NATIVE(EjectPackUseItem) { return !can_switch(E->b, PLAYER(c->holder)) || switch_forced_any(E) ? STOP : KEEP; }
NATIVE(EjectPackUse) { holder_mon(E, c)->switch_flag = SW_FORCED; return KEEP; }
NATIVE(EjectPackEnd) { set_own_a(E, c, -1); return KEEP; }
NATIVE(RedCardAfterMoveSecondary) {
  if (!from_foe(c)) return KEEP;
  const ps_mon *m = holder_mon(E, c);
  ps_mon *s = mon_of(E, c->source);
  if (s->hp <= 0 || m->hp <= 0 || c->mv->status || !s->active || !can_switch(E->b, PLAYER(c->source)) || s->force_switch || m->force_switch) return KEEP;
  if (use_item(E, c->holder, c->key) && truthy(run_event(E, EV_DragOut, c->source, c->holder, c->mv, RNONE))) s->force_switch = 1;
  return KEEP;
}

/* ---- Items */
NATIVE(Leftovers) { battle_heal(E, c->holder, -1, NULL, c->key, max_i(1, holder_mon(E, c)->max_hp / 16)); return KEEP; }
NATIVE(BlackSludge) {
  if (!has_type(E, c->holder, TY_Poison)) return keep_after_damage(E, c, max_i(1, holder_mon(E, c)->max_hp / 8));
  battle_heal(E, c->holder, -1, NULL, c->key, max_i(1, holder_mon(E, c)->max_hp / 16));
  return KEEP;
}
NATIVE(LifeOrbRecoil) {
  const ps_mon *m = holder_mon(E, c);
  if (c->mv && !c->mv->status && c->source != c->holder && !m->force_switch) damage_mon(E, c->holder, c->holder, NULL, c->key, max_i(1, m->max_hp / 10));
  return KEEP;
}
NATIVE(RockyHelmet) {
  if (c->mv && c->source >= 0 && check_contact(E, c->mv, c->source)) damage_mon(E, c->source, c->holder, NULL, c->key, max_i(1, mon_of(E, c->source)->max_hp / 6));
  return KEEP;
}
NATIVE(FlameOrb) { try_set_status(E, c->holder, SID_BRN, c->holder, c->key); return KEEP; }
NATIVE(ToxicOrb) { try_set_status(E, c->holder, SID_TOX, c->holder, c->key); return KEEP; }
NATIVE(AssaultVestDisable) {
  ps_mon *m = holder_mon(E, c);
  for (int i = 0; i < m->n_moves; i++) if (E->dx->moves[m->moves[i].move].status && m->moves[i].move != MV_mefirst) disable_slot(m, i);
  return KEEP;
}
static ps_relay drop_lock(ps_env *E, const ps_ctx *c) { if (holder_mon(E, c)->hp > 0) remove_volatile(E, c->holder, C_ChoiceLock); return KEEP; }
NATIVE(ChoiceItemStart) { return drop_lock(E, c); }
NATIVE(ChoiceItemModifyMove) {
  if (c->mv && c->mv->has_bounced) return KEEP;
  if (!add_volatile(E, c->holder, C_ChoiceLock, -1, NULL, KEY_NONE) || !c->mv) return KEEP;
  ps_effect_state *st = vol_state(E, c->holder, C_ChoiceLock);
  if (st) st->a = c->mv->ix;
  return KEEP;
}
KEEPS(ChoiceLockStart)
static int locked_move(ps_env *E, const ps_ctx *c) { const ps_effect_state *st = vol_state(E, c->holder, C_ChoiceLock); return st ? st->a : -1; }
NATIVE(ChoiceLockBeforeMove) {
  if (!is_choice_item(holder_mon(E, c)->item)) return drop_lock(E, c);
  return c->mv && c->mv->ix != MV_struggle && !ignoring_item(E, c->holder) && (c->mv->ix < 0 || c->mv->ix != locked_move(E, c)) ? STOP : KEEP;
}
NATIVE(ChoiceLockDisableMove) {
  ps_mon *m = holder_mon(E, c);
  int locked = locked_move(E, c);
  bool knows = false;
  for (int i = 0; i < m->n_moves; i++) knows |= m->moves[i].move == locked;
  if (!is_choice_item(m->item) || !knows) return drop_lock(E, c);
  if (ignoring_item(E, c->holder)) return KEEP;
  for (int i = 0; i < m->n_moves; i++) if (m->moves[i].move != locked) disable_slot(m, i);
  return KEEP;
}

/* ---- Hazards */
NATIVE(StealthRockSwitchIn) {
  if (boots(E, c->holder)) return KEEP;
  int tm = type_mod(E, TY_Rock, c->holder), hp = holder_mon(E, c)->max_hp;
  return keep_after_damage(E, c, max_i(1, tm >= 0 ? (hp << tm) / 8 : hp / (8 << -tm)));
}
NATIVE(LayerStart) { set_own_a(E, c, 1); return KEEP; }
static ps_relay restart_layers(ps_env *E, const ps_ctx *c, int limit) { /* 'restartLayers' */
  int layers = own_a(E, c, 0);
  if (layers >= limit) return STOP;
  set_own_a(E, c, layers + 1);
  return KEEP;
}
NATIVE(SpikesRestart) { return restart_layers(E, c, 3); }
NATIVE(ToxicSpikesRestart) { return restart_layers(E, c, 2); }
NATIVE(SpikesSwitchIn) {
  static const uint8_t amounts[4] = {0, 3, 4, 6};
  if (!is_grounded(E, c->holder) || boots(E, c->holder)) return KEEP;
  int layers = own_a(E, c, 0);
  return keep_after_damage(E, c, max_i(1, amounts[layers >= 0 && layers < 4 ? layers : 0] * holder_mon(E, c)->max_hp / 24));
}
NATIVE(ToxicSpikesSwitchIn) {
  if (!is_grounded(E, c->holder)) return KEEP;
  if (has_type(E, c->holder, TY_Poison)) { remove_side_condition(E, PLAYER(c->holder), KEY_ID(c->key)); return KEEP; }
  if (has_type(E, c->holder, TY_Steel) || boots(E, c->holder)) return KEEP;
  try_set_status(E, c->holder, own_a(E, c, 0) >= 2 ? SID_TOX : SID_PSN, foe_of(E, c->holder), c->key);
  return KEEP;
}
NATIVE(StickyWebSwitchIn) {
  if (is_grounded(E, c->holder) && !boots(E, c->holder)) boost_one(E, foe_of(E, c->holder), NULL, c->key, c->holder, S_SPE, -1);
  return KEEP;
}

/* ---- Screens and durations */
static ps_relay screen_damage(ps_ctx *c, bool physical) { /* 'screenDamage' */
  return chain_if(c, from_foe(c) && c->owner == OWN_SIDE(PLAYER(c->source)) && !c->mv->status && c->mv->physical == physical && !c->crit && !c->mv->infiltrates, 1, 2);
}
NATIVE(ReflectDamage) { return screen_damage(c, true); }
NATIVE(LightScreenDamage) { return screen_damage(c, false); }
NATIVE(AuroraVeilDamage) {
  if (!from_foe(c) || c->owner != OWN_SIDE(PLAYER(c->source))) return KEEP;
  const ps_side *s = side_of(E, PLAYER(c->source));
  bool covered = false;
  for (int i = 0; i < s->n_conds; i++) covered |= (s->conds[i].id == FC_reflect && c->mv->physical) || (s->conds[i].id == FC_lightscreen && special(c->mv));
  return chain_if(c, !covered && !c->crit && !c->mv->infiltrates, 1, 2);
}
NATIVE(LightClayDuration) { return duration_for(E, c, IT_lightclay); }
NATIVE(TailwindDuration) { return RINT(4); }
NATIVE(TrickRoomDuration) { return RINT(5); }
NATIVE(TrickRoomRestart) { remove_pseudo_weather(E, KEY_ID(c->key)); return KEEP; }
NATIVE(WeatherDuration) {
  switch (KEY_ID(c->key)) {
    case FC_sunnyday: return duration_for(E, c, IT_heatrock);
    case FC_raindance: return duration_for(E, c, IT_damprock);
    case FC_sandstorm: return duration_for(E, c, IT_smoothrock);
    default: return duration_for(E, c, IT_icyrock);
  }
}
NATIVE(WeatherResidual) { each_event_fx(E, c->key, EV_Weather); return KEEP; }
NATIVE(WeatherResidualIfActive) { if (effective_weather(E) == KEY_ID(c->key)) each_event_fx(E, c->key, EV_Weather); return KEEP; }
