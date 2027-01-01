/* Native handlers: modifier and absorbing abilities, species items, Utility Umbrella, berries and eating, Unnerve and the first volatile moves (runNative 4617-5505). */
#include "ps_native.h"

#define MV_PTR(r) ((ps_mv *)(r).p)
static inline bool flag_of(const ps_mv *mv, int f) { return mv && (mv->flags >> f & 1); } /* 'moveHasFlag' */

/* ---- Abilities that modify */
NATIVE(AnalyticBasePower) {
  int at[2], n = get_all_active(E, false, at);
  for (int i = 0; i < n; i++) if (at[i] != c->holder && will_move(E, at[i])) return KEEP;
  return chained(c, 5325, 4096);
}
NATIVE(PriorityBlockTryMove) {
  const ps_mv *mv = c->mv;
  if (!mv) return KEEP;
  int tgt = mv->target;
  if (tgt == T_FOE_SIDE || (tgt == T_ALL && mv->ix != MV_perishsong && mv->ix != MV_flowershield && mv->ix != MV_rototiller)) return KEEP;
  int at = tgt == T_SELF || tgt == T_ALLY_SIDE || tgt == T_ALLY_TEAM ? c->target : c->source;
  return ((at >= 0 && PLAYER(at) == PLAYER(c->holder)) || tgt == T_ALL) && mv->priority > 0 ? STOP : KEEP;
}
static ps_relay ruin(ps_env *E, ps_ctx *c, int ability) { return chain_if(c, c->mv && !has_ability(E, c->target, ability), 3, 4); }
NATIVE(RuinModify_RuinAtk) { return ruin(E, c, AB_tabletsofruin); }
NATIVE(RuinModify_RuinDef) { return ruin(E, c, AB_swordofruin); }
NATIVE(RuinModify_RuinSpD) { return ruin(E, c, AB_beadsofruin); }

/* ---- Absorbing */
NATIVE(AbsorbTryHit_AbsVoltAbsorb) { return absorb_heal(E, c, TY_Electric); }
NATIVE(AbsorbTryHit_AbsStormDrain) { return absorb_boost(E, c, TY_Water, S_SPA); }
NATIVE(AbsorbTryHit_AbsWellBakedBody) {
  if (!from_foe(c) || c->mv->type != TY_Fire) return KEEP;
  boost_one(E, c->source, c->mv, c->key, c->holder, S_DEF, 2);
  return STOP;
}
static ps_relay hit_boost(ps_env *E, const ps_ctx *c, bool cond, int stat, int by) {
  if (c->mv && cond) boost_one(E, c->source, c->mv, c->key, c->holder, stat, by);
  return KEEP;
}
NATIVE(HitBoostDamagingHit_HBStamina) { return hit_boost(E, c, true, S_DEF, 1); }
NATIVE(HitBoostDamagingHit_HBWaterCompaction) { return hit_boost(E, c, of_type(c->mv, TY_Water), S_DEF, 2); }
NATIVE(HitBoostDamagingHit_HBSteamEngine) { return hit_boost(E, c, of_type(c->mv, TY_Water) || of_type(c->mv, TY_Fire), S_SPE, 6); }
NATIVE(HitBoostDamagingHit_HBThermalExchange) { return hit_boost(E, c, of_type(c->mv, TY_Fire), S_ATK, 1); }

/* ---- Accuracy, power and stats */
NATIVE(AccuracyModify_AccSandVeil) { return chain_if(c, r.tag == R_INT && effective_weather(E) == FC_sandstorm, 3277, 4096); }
NATIVE(AccuracyModify_AccSnowCloak) { return chain_if(c, r.tag == R_INT && hail_or_snow(E), 3277, 4096); }
NATIVE(AccuracyModify_AccTangledFeet) { return chain_if(c, r.tag == R_INT && has_vol(E, c->holder, C_Confusion), 1, 2); }
NATIVE(AccuracyModify_AccWonderSkin) { return r.tag == R_INT && c->mv && c->mv->status ? RINT(50) : KEEP; }
NATIVE(AccuracyModify_AccCompoundEyes) { return chain_if(c, r.tag == R_INT, 5325, 4096); }
NATIVE(AccuracyModify_AccHustle) { return chain_if(c, r.tag == R_INT && c->mv && c->mv->physical, 3277, 4096); }
NATIVE(HustleModifyAtk) { return r.tag == R_INT ? RINT(modify(r.i, 6144)) : KEEP; }
NATIVE(FlagBasePower_PFIronFist) { return chain_if(c, c->mv && c->mv->punch, 4915, 4096); }
NATIVE(FlagBasePower_PFMegaLauncher) { return chain_if(c, flag_of(c->mv, MF_Pulse), 3, 2); }
NATIVE(FlagBasePower_PFToughClaws) { return chain_if(c, c->mv && c->mv->contact, 5325, 4096); }
NATIVE(FlagBasePower_PFPunkRock) { return chain_if(c, c->mv && c->mv->sound, 5325, 4096); }
NATIVE(SourceDamage_SDFluffy) { return c->mv ? chained(c, c->mv->type == TY_Fire ? 2 : 1, c->mv->contact ? 2 : 1) : KEEP; }
NATIVE(SourceDamage_SDIceScales) { return chain_if(c, special(c->mv), 1, 2); }
NATIVE(SourceDamage_SDPunkRock) { return chain_if(c, c->mv && c->mv->sound, 1, 2); }
NATIVE(FlareBoostBasePower) { return chain_if(c, holder_mon(E, c)->status == ST_BRN && special(c->mv), 3, 2); }
NATIVE(ToxicBoostBasePower) {
  int st = holder_mon(E, c)->status;
  return chain_if(c, (st == ST_PSN || st == ST_TOX) && c->mv && c->mv->physical, 3, 2);
}
NATIVE(RecklessBasePower) { return chain_if(c, c->mv && (c->mv->recoil_d || c->mv->crash_damage) && c->mv->ix != MV_struggle, 4915, 4096); }
NATIVE(RivalryBasePower) {
  if (c->source < 0) return KEEP;
  int g = holder_mon(E, c)->gender, o = mon_of(E, c->source)->gender;
  if (g == 2 || o == 2) return KEEP;
  return g == o ? chained(c, 5, 4) : chained(c, 3, 4);
}
NATIVE(SandForceBasePower) {
  return chain_if(c, c->mv && effective_weather(E) == FC_sandstorm && (c->mv->type == TY_Rock || c->mv->type == TY_Ground || c->mv->type == TY_Steel), 5325, 4096);
}
NATIVE(MarvelScaleModifyDef) { return chain_if(c, holder_mon(E, c)->status != ST_NONE, 3, 2); }
NATIVE(QuickFeetModifySpe) { return chain_if(c, holder_mon(E, c)->status != ST_NONE, 3, 2); }
NATIVE(StakeoutModifyAtk) { return chain_if(c, c->source >= 0 && mon_of(E, c->source)->active_turns == 0, 2, 1); }
NATIVE(ThickFatModify) { return chain_if(c, of_type(c->mv, TY_Ice) || of_type(c->mv, TY_Fire), 1, 2); }
NATIVE(GaleWingsModifyPriority) {
  const ps_mon *m = holder_mon(E, c);
  return r.tag == R_INT && of_type(c->mv, TY_Flying) && m->hp == m->max_hp ? RINT(r.i + 1) : KEEP;
}
NATIVE(TriageModifyPriority) { return r.tag == R_INT && c->mv && c->mv->heal ? RINT(r.i + 3) : KEEP; }
NATIVE(MyceliumMightFractionalPriority) { return c->mv && c->mv->status ? RINT(-1) : KEEP; }
NATIVE(MyceliumMightModifyMove) { if (r.tag == R_MOVEEDITS && c->mv && c->mv->status) MV_PTR(r)->ignore_ability = 1; return KEEP; }
NATIVE(QuickDrawFractionalPriority) {
  if (c->mv && c->mv->status) return KEEP;
  return random_chance(E, 3, 10) ? RINT(1) : KEEP;
}
NATIVE(MercilessModifyCritRatio) {
  if (c->source < 0) return KEEP;
  int st = mon_of(E, c->source)->status;
  return st == ST_PSN || st == ST_TOX ? RINT(5) : KEEP;
}
NATIVE(SnowCloakImmunity) { return r.tag == R_TEXT && r.i == SYM_hail ? STOP : KEEP; }
static void double_boosts(ps_relay r) {
  ps_boosts *t = r.p;
  for (int i = 0; i < t->n; i++) t->at[i].by = (int8_t)(t->at[i].by * 2);
}
NATIVE(SimpleChangeBoost) { if (r.tag == R_BOOSTS) double_boosts(r); return KEEP; }
NATIVE(HyperCutterTryBoost) {
  if (r.tag != R_BOOSTS || c->source == c->holder) return KEEP;
  ps_boosts *t = r.p;
  int n = 0;
  for (int i = 0; i < t->n; i++) if (t->at[i].stat != S_ATK || t->at[i].by >= 0) t->at[n++] = t->at[i];
  t->n = n;
  return KEEP;
}
NATIVE(LongReachModifyMove) { if (r.tag == R_MOVEEDITS) MV_PTR(r)->contact = 0; return KEEP; }
NATIVE(SolarPowerWeather) {
  if (weather_is(E, c->holder, FC_sunnyday, FC_desolateland)) damage_mon(E, c->holder, c->holder, NULL, c->key, max_i(1, holder_mon(E, c)->max_hp / 8));
  return KEEP;
}
NATIVE(SeedSowerDamagingHit) { set_terrain(E, FC_grassyterrain, c->holder, c->key); return KEEP; }
NATIVE(HeavyMetalWeight) { return r.tag == R_INT ? RINT(r.i * 2) : KEEP; }
NATIVE(LightMetalWeight) { return r.tag == R_INT ? RINT(r.i / 2) : KEEP; }

/* ---- Species items and other held items */
static int base_of(ps_env *E, int a) { return E->dx->species[mon_of(E, a)->base_species].base_species; } /* 'spBaseSpecies' of 'monBaseSpecies' */
NATIVE(OriginPower) {
  int item = KEY_ID(c->key), sp, t1;
  if (item == IT_adamantorb || item == IT_adamantcrystal) { sp = SP_dialga; t1 = TY_Steel; }
  else if (item == IT_lustrousorb || item == IT_lustrousglobe) { sp = SP_palkia; t1 = TY_Water; }
  else if (item == IT_griseousorb || item == IT_griseouscore) { sp = SP_giratina; t1 = TY_Ghost; }
  else return KEEP;
  return chain_if(c, base_of(E, c->holder) == sp && (of_type(c->mv, t1) || of_type(c->mv, TY_Dragon)), 4915, 4096);
}
NATIVE(SpeciesTakeItem) {
  int item = KEY_ID(c->key), sp;
  if (item == IT_adamantcrystal) sp = SP_dialga;
  else if (item == IT_lustrousglobe) sp = SP_palkia;
  else if (item == IT_griseouscore) sp = SP_giratina;
  else if (item == IT_rustedsword) sp = SP_zacian;
  else if (item == IT_rustedshield) sp = SP_zamazenta;
  else return KEEP;
  return base_of(E, c->holder) == sp || (c->source >= 0 && base_of(E, c->source) == sp) ? STOP : KEEP;
}
NATIVE(MuscleBand) { return chain_if(c, c->mv && c->mv->physical && !c->mv->status, 4505, 4096); }
NATIVE(BrightPowder) { return chain_if(c, r.tag == R_INT, 3686, 4096); }
NATIVE(ZoomLens) { return chain_if(c, r.tag == R_INT && !will_move(E, c->target), 4915, 4096); }
NATIVE(Eviolite) { return chain_if(c, E->dx->species[holder_mon(E, c)->base_species].nfe, 3, 2); }
NATIVE(FloatStone) { return r.tag == R_INT ? RINT(r.i / 2) : KEEP; }
NATIVE(ShedShellTrap) {
  ps_mon *m = holder_mon(E, c);
  m->trapped = 0;
  set_req_flag(m, RQ_TRAP_HIDDEN, false);
  return KEEP;
}
NATIVE(ShedShellMaybeTrap) { set_req_flag(holder_mon(E, c), RQ_MAYBE_TRAPPED, false); return KEEP; }
NATIVE(AbilityShieldSetAbility) { return RNULL; }

/* ---- Utility Umbrella */
static void umbrella_fire(ps_env *E, const ps_ctx *c) { /* 'umbrellaFire' */
  int w = effective_weather(E);
  if (w >= 0 && is_umbrella_weather(w)) run_event(E, EV_WeatherChange, c->holder, c->holder, NULL, RNONE);
}
NATIVE(UmbrellaStart) { if (ignoring_item(E, c->holder)) umbrella_fire(E, c); return KEEP; }
NATIVE(UmbrellaUpdate) {
  if (own_a(E, c, 0) != 1) return KEEP;
  set_own_a(E, c, 0);
  umbrella_fire(E, c);
  return KEEP;
}
NATIVE(UmbrellaEnd) {
  umbrella_fire(E, c);
  set_own_a(E, c, 1);
  return KEEP;
}

/* ---- Berries */
static void eat_own(ps_env *E, const ps_ctx *c) { eat_item(E, c->holder, false, c->holder, c->key); }
static bool status_berry_cures(int berry, int st) { /* 'statusBerryCures' */
  if (berry == IT_cheriberry) return st == ST_PAR;
  if (berry == IT_aspearberry) return st == ST_FRZ;
  if (berry == IT_rawstberry) return st == ST_BRN;
  return st == ST_PSN || st == ST_TOX;
}
NATIVE(StatusBerryUpdate) { if (status_berry_cures(KEY_ID(c->key), holder_mon(E, c)->status)) eat_own(E, c); return KEEP; }
NATIVE(StatusBerryEat) { if (status_berry_cures(KEY_ID(c->key), holder_mon(E, c)->status)) cure_status(E, c->holder); return KEEP; }
NATIVE(PersimUpdate) { if (has_vol(E, c->holder, C_Confusion)) eat_own(E, c); return KEEP; }
NATIVE(PersimEat) { remove_volatile_end(E, c->holder, C_Confusion); return KEEP; }
NATIVE(PinchBoostEat) {
  int item = KEY_ID(c->key), stat = item == IT_ganlonberry ? S_DEF : item == IT_liechiberry ? S_ATK : item == IT_petayaberry ? S_SPA : S_SPD;
  boost_one(E, c->source, NULL, c->key, c->holder, stat, 1);
  return KEEP;
}
NATIVE(StarfEat) {
  const ps_mon *m = holder_mon(E, c);
  int cands[5], n = 0;
  for (int s = S_ATK; s <= S_SPE; s++) if (m->boosts[s] < 6) cands[n++] = s;
  if (n) {
    int i = roll(E, 0, n);
    boost_one(E, c->source, NULL, c->key, c->holder, cands[i], 2);
  }
  return KEEP;
}
NATIVE(HealBerryUpdate) { if (pinch_berry_ready(E, c->holder)) eat_own(E, c); return KEEP; }
static ps_relay try_heal_berry(ps_env *E, const ps_ctx *c, int amount) {
  return truthy(run_event_eff(E, c->key, EV_TryHeal, c->holder, -1, NULL, RINT(amount))) ? KEEP : STOP;
}
NATIVE(HealBerryTryEatItem) { return try_heal_berry(E, c, max_i(1, holder_mon(E, c)->max_hp / 3)); }
NATIVE(HealBerryEat) {
  battle_heal(E, c->holder, c->source, NULL, c->key, max_i(1, holder_mon(E, c)->max_hp / 3));
  int minus = E->dx->natures[side_of(E, PLAYER(c->holder))->spreads[c->holder & 7].nature][1], item = KEY_ID(c->key);
  int disliked = item == IT_aguavberry ? 3 : item == IT_figyberry ? 0 : item == IT_iapapaberry ? 1 : item == IT_magoberry ? 4 : 2;
  if (minus == disliked) add_volatile(E, c->holder, C_Confusion, -1, NULL, c->key);
  return KEEP;
}
NATIVE(OranUpdate) {
  const ps_mon *m = holder_mon(E, c);
  if (m->hp * 2 <= m->max_hp) eat_own(E, c);
  return KEEP;
}
NATIVE(OranTryEatItem) { return try_heal_berry(E, c, 10); }
NATIVE(OranEat) { battle_heal(E, c->holder, c->source, NULL, c->key, 10); return KEEP; }
NATIVE(LeppaUpdate) {
  const ps_mon *m = holder_mon(E, c);
  bool empty = false;
  for (int i = 0; i < m->n_moves; i++) empty |= m->moves[i].pp == 0;
  if (m->hp > 0 && empty) eat_own(E, c);
  return KEEP;
}
NATIVE(LeppaEat) {
  ps_mon *m = holder_mon(E, c);
  int pick = -1;
  for (int i = 0; i < m->n_moves && pick < 0; i++) if (m->moves[i].pp == 0) pick = i;
  for (int i = 0; i < m->n_moves && pick < 0; i++) if (m->moves[i].pp < m->moves[i].max_pp) pick = i;
  if (pick < 0) return KEEP;
  int added = has_ability(E, c->holder, AB_ripen) ? 20 : 10;
  m->moves[pick].pp = (uint8_t)min_i(m->moves[pick].pp + added, m->moves[pick].max_pp);
  return KEEP;
}
NATIVE(EnigmaHit) {
  int quarter = max_i(1, holder_mon(E, c)->max_hp / 4);
  if (c->mv && c->mv->hit_type_mod > 0 && eat_item(E, c->holder, false, c->holder, c->key)) battle_heal(E, c->holder, c->source, NULL, c->key, quarter);
  return KEEP;
}
NATIVE(EnigmaTryEatItem) { return try_heal_berry(E, c, max_i(1, holder_mon(E, c)->max_hp / 4)); }
NATIVE(JabocaDamagingHit) {
  const ps_mv *mv = c->mv;
  if (!mv || c->source < 0) return KEEP;
  if (KEY_ID(c->key) == IT_jabocaberry ? !mv->physical : mv->physical || mv->status) return KEEP;
  const ps_mon *s = mon_of(E, c->source);
  if (s->hp <= 0 || !s->active || has_ability(E, c->source, AB_magicguard)) return KEEP;
  int max_hp = s->max_hp;
  bool ripen = has_ability(E, c->holder, AB_ripen);
  if (eat_item(E, c->holder, false, -1, c->key)) damage_mon(E, c->source, c->holder, NULL, c->key, max_i(1, max_hp / (ripen ? 4 : 8)));
  return KEEP;
}
NATIVE(ChilanModifyDamage) {
  const ps_mv *mv = c->mv;
  if (!of_type(mv, TY_Normal) || (substitute_hp(E, c->holder) >= 0 && !mv->bypass_sub && !mv->infiltrates)) return KEEP;
  return chain_if(c, eat_item(E, c->holder, false, c->target, c->key), 1, 2);
}
NATIVE(MicleResidual) { if (pinch_berry_ready(E, c->holder)) eat_own(E, c); return KEEP; }
NATIVE(MicleEat) { add_volatile(E, c->holder, C_MicleBerry, -1, NULL, c->key); return KEEP; }
NATIVE(MicleAccuracy) {
  if (!c->mv || c->mv->ohko != OHKO_NO) return KEEP;
  remove_volatile(E, c->holder, C_MicleBerry);
  return chain_if(c, r.tag == R_INT, 4915, 4096);
}

/* ---- Eating abilities */
NATIVE(GluttonyStart) { set_own_a(E, c, 1); return KEEP; }
NATIVE(GluttonyDamage) { set_own_a(E, c, 1); return KEEP; }
NATIVE(CheekPouchEatItem) { battle_heal(E, c->holder, c->source, NULL, c->key, max_i(1, holder_mon(E, c)->max_hp / 3)); return KEEP; }
static int item_by_sym(ps_env *E, int sym) {
  for (int i = 0; i < IT_COUNT; i++) if (item_sym(E->dx, i) == sym) return i;
  return -1;
}
NATIVE(CudChewEatItem) {
  if (r.tag != R_TEXT) return KEEP;
  int ix = item_by_sym(E, r.i);
  if (ix < 0 || !is_berry_item(E, ix) || move_is(c->mv, MV_bugbite) || move_is(c->mv, MV_pluck)) return KEEP;
  ps_effect_state *st = own_state(E, c);
  if (st) { st->a = ix; st->b = E->b->n_queue == 0 ? 1 : 2; }
  return KEEP;
}
NATIVE(CudChewResidual) {
  ps_effect_state *st = own_state(E, c);
  if (!st || st->a < 0 || holder_mon(E, c)->hp <= 0) return KEEP;
  int left = st->b - 1;
  if (left > 0) { st->b = left; return KEEP; }
  int ix = st->a;
  ps_key key = KEY(K_ITEM, ix);
  const ps_handler *h = body_of(E->dx, item_effect(E->dx, ix), PFX_Own, EV_Eat);
  if (!h || truthy(single_body(E, EV_Eat, h, key, c->holder, c->holder, -1, NULL, KEY_NONE, RNONE)))
    run_event(E, EV_EatItem, c->holder, -1, NULL, RTEXT(item_sym(E->dx, ix)));
  if (item_has_on_eat(E, ix)) holder_mon(E, c)->ate_berry = 1;
  st = own_state(E, c);
  if (st) { st->a = -1; st->b = -1; }
  return KEEP;
}
NATIVE(HarvestResidual) {
  int w = effective_weather(E);
  if (!(w >= 0 && (w == FC_sunnyday || w == FC_desolateland)) && !random_chance(E, 1, 2)) return KEEP;
  const ps_mon *m = holder_mon(E, c);
  int last = m->last_item;
  if (m->hp > 0 && m->item < 0 && is_berry_item(E, last)) {
    set_item(E, c->holder, last);
    holder_mon(E, c)->last_item = -1;
  }
  return KEEP;
}
NATIVE(RipenTryHeal) {
  return chain_if(c, key_kind_is(c->effect, K_ITEM) && is_berry_item(E, KEY_ID(c->effect)), 2, 1);
}
NATIVE(RipenChangeBoost) {
  if (key_kind_is(c->effect, K_ITEM) && is_berry_item(E, KEY_ID(c->effect)) && r.tag == R_BOOSTS) double_boosts(r);
  return KEEP;
}
NATIVE(RipenSourceModifyDamage) {
  if (own_a(E, c, 0) != 1) return KEEP;
  set_own_a(E, c, 0);
  return chained(c, 1, 2);
}
static bool weaken_berry(int sym) { /* 'ripenWeakenBerries' */
  switch (sym) {
    case SYM_babiriberry: case SYM_chartiberry: case SYM_chilanberry: case SYM_chopleberry: case SYM_cobaberry: case SYM_colburberry: case SYM_habanberry:
    case SYM_kasibberry: case SYM_kebiaberry: case SYM_occaberry: case SYM_passhoberry: case SYM_payapaberry: case SYM_rindoberry: case SYM_roseliberry:
    case SYM_shucaberry: case SYM_tangaberry: case SYM_wacanberry: case SYM_yacheberry: return true;
    default: return false;
  }
}
NATIVE(RipenEatItem) { if (r.tag == R_TEXT) set_own_a(E, c, weaken_berry(r.i)); return KEEP; }

/* ---- Unnerve */
NATIVE(UnnerveStart) { set_own_a(E, c, 1); return KEEP; }
NATIVE(UnnerveEnd) { set_own_a(E, c, 0); return KEEP; }
NATIVE(UnnerveFoeTryEatItem) { return own_a(E, c, 0) == 1 ? STOP : KEEP; }

/* ---- Semi-invulnerable turns ('runNative10f') */
static bool semi_reach(const ps_ctx *c) { /* 'semiReach' */
  if (!c->mv) return false;
  int vol = KEY_ID(c->key), mv = c->mv->ix;
  if (vol == C_Fly || vol == C_Bounce)
    return mv == MV_gust || mv == MV_twister || mv == MV_skyuppercut || mv == MV_thunder || mv == MV_hurricane || mv == MV_smackdown || mv == MV_thousandarrows;
  if (vol == C_Dig) return mv == MV_earthquake || mv == MV_magnitude;
  return mv == MV_surf || mv == MV_whirlpool;
}
NATIVE(SemiInvulnerable) { return semi_reach(c) ? KEEP : STOP; }
NATIVE(SemiSourceDamage) {
  int vol = KEY_ID(c->key);
  bool twice = vol == C_Fly || vol == C_Bounce ? c->mv && (c->mv->ix == MV_gust || c->mv->ix == MV_twister) : semi_reach(c);
  return chain_if(c, twice, 2, 1);
}
NATIVE(SemiImmunity) { return r.tag == R_TEXT && (r.i == SYM_sandstorm || r.i == SYM_hail) ? STOP : KEEP; }

/* ---- Gravity */
NATIVE(GravityDuration) { return RINT(5); }
NATIVE(GravityStart) {
  int at[2], n = get_all_active(E, false, at);
  for (int i = 0; i < n; i++) {
    int a = at[i];
    bool bounced = remove_volatile_end(E, a, C_Bounce);
    bool flew = bounced ? false : remove_volatile_end(E, a, C_Fly);
    if (bounced || flew) {
      cancel_move(E, a);
      remove_volatile_end(E, a, C_TwoTurnMove);
    }
    remove_volatile(E, a, C_MagnetRise);
  }
  return KEEP;
}
NATIVE(GravityModifyAccuracy) { return chain_if(c, r.tag == R_INT, 6840, 4096); }
NATIVE(GravityDisableMove) {
  ps_mon *m = holder_mon(E, c);
  for (int i = 0; i < m->n_moves; i++) if (flag_of(&E->dx->moves[m->moves[i].move], MF_Gravity)) disable_slot(m, i);
  return KEEP;
}
NATIVE(GravityBeforeMove) { return flag_of(c->mv, MF_Gravity) ? STOP : KEEP; }
NATIVE(GravityModifyMove) { return flag_of(c->mv, MF_Gravity) ? STOP : KEEP; }
NATIVE(GravAppleBasePower) { return chain_if(c, gravity_up(E), 3, 2); }

/* ---- Volatile moves */
NATIVE(EchoedVoiceStart) { ps_effect_state *st = own_state(E, c); if (st) st->b = 1; return KEEP; }
NATIVE(EchoedVoiceRestart) {
  ps_effect_state *st = own_state(E, c);
  if (st && st->duration != 2) { st->duration = 2; if (st->b < 5) st->b++; }
  return KEEP;
}
NATIVE(FocusPunchHit) { if (c->mv && !c->mv->status) set_own_a(E, c, 1); return KEEP; }
NATIVE(FocusPunchTryAddVolatile) { return r.tag == R_TEXT && r.i == SYM_flinch ? STOP : KEEP; }
NATIVE(BeakBlastHit) {
  if (c->mv && c->source >= 0 && check_contact(E, c->mv, c->source)) try_set_status(E, c->source, SID_BRN, c->holder, c->key);
  return KEEP;
}
NATIVE(ChargeBasePower) { return chain_if(c, of_type(c->mv, TY_Electric), 2, 1); }
NATIVE(ChargeAfterMove) {
  if (of_type(c->mv, TY_Electric) && c->mv->ix != MV_charge) remove_volatile_end(E, c->holder, C_Charge);
  return KEEP;
}
NATIVE(AquaRingResidual) { battle_heal(E, c->holder, -1, NULL, c->key, max_i(1, holder_mon(E, c)->max_hp / 16)); return KEEP; }
NATIVE(IngrainTrap) { try_trap(E, false, c->holder); return KEEP; }
NATIVE(IngrainDragOut) { return STOP; }
NATIVE(AllySwitchStart) { set_own_a(E, c, 3); return KEEP; }
NATIVE(AllySwitchRestart) {
  int counter = own_a(E, c, 0);
  if (!counter) counter = 1;
  if (!random_chance(E, 1, counter)) {
    remove_volatile(E, c->holder, KEY_ID(c->key));
    return STOP;
  }
  ps_effect_state *st = own_state(E, c);
  if (st) { st->a = counter < 729 ? counter * 3 : counter; st->duration = 2; }
  return KEEP;
}
NATIVE(RestartNull) { return RNULL; }
NATIVE(MinimizeSourceModifyDamage) { return chain_if(c, flag_of(c->mv, MF_Minimize), 2, 1); }
NATIVE(MinimizeAccuracy) { return flag_of(c->mv, MF_Minimize) ? RBOOL(1) : KEEP; }
NATIVE(DisableStart) {
  const ps_active_move *am = &E->b->active_move;
  if (will_move(E, c->holder) || (am->present && am->user == c->holder && !am->external)) {
    ps_effect_state *st = own_state(E, c);
    if (st) st->duration--;
  }
  const ps_mon *m = holder_mon(E, c);
  int last = m->last_move;
  if (last < 0) return STOP;
  for (int i = 0; i < m->n_moves; i++) if (m->moves[i].move == last && m->moves[i].pp == 0) return STOP;
  set_own_a(E, c, last);
  return KEEP;
}
NATIVE(DisableBeforeMove) {
  const ps_effect_state *st = own_state(E, c);
  return c->mv && st && c->mv->ix == st->a ? STOP : KEEP;
}
NATIVE(DisableDisableMove) {
  const ps_effect_state *st = own_state(E, c);
  if (!st) return KEEP;
  ps_mon *m = holder_mon(E, c);
  for (int i = 0; i < m->n_moves; i++) if (m->moves[i].move == st->a) disable_slot(m, i);
  return KEEP;
}
static bool locked_on(ps_env *E, const ps_ctx *c) { /* 'lockedOn': 'actorCode' is the actor itself */
  const ps_effect_state *st = own_state(E, c);
  return c->mv && st && st->a == c->target;
}
NATIVE(LockOnInvulnerability) { return locked_on(E, c) ? RINT(0) : KEEP; }
NATIVE(LockOnAccuracy) { return locked_on(E, c) ? RBOOL(1) : KEEP; }
NATIVE(GlaiveRushAccuracy) { return RBOOL(1); }
NATIVE(GlaiveRushSourceModifyDamage) { return chained(c, 2, 1); }
NATIVE(GlaiveRushBeforeMove) { remove_volatile_end(E, c->holder, C_GlaiveRush); return KEEP; }
NATIVE(FuryCutterStart) { set_own_a(E, c, 1); return KEEP; }
NATIVE(FuryCutterRestart) {
  ps_effect_state *st = own_state(E, c);
  if (st) { if (st->a < 4) st->a *= 2; st->duration = 2; }
  return KEEP;
}
NATIVE(NoGuardInvulnerability) { return c->mv && (c->source == c->holder || c->target == c->holder) ? RINT(0) : KEEP; }
