/* Native handlers: weather and terrain, Paradox abilities, Encore and Taunt, item guards, boost, status and contact abilities (Engine.Dispatch runNative, lines 2785-3706). */
#include "ps_native.h"

/* ---- The 'where' helpers of runNative that ps_native.h lacks */
static inline bool sym_is(ps_relay r, int sym) { return r.tag == R_TEXT && r.i == sym; }
static inline ps_relay stop_if(bool cond) { return cond ? STOP : KEEP; }
/* 'groundedHolder': grounded and not semi-invulnerable */
static inline bool grounded_holder(ps_env *E, const ps_ctx *c) { return is_grounded(E, c->holder) && !is_semi_invulnerable(E, c->holder); }
static inline bool move_in(const ps_mv *mv, int a, int b, int d) { return mv && (mv->ix == a || mv->ix == b || mv->ix == d); }
static inline ps_relay set_terrain_named(ps_env *E, const ps_ctx *c, int fc) { set_terrain(E, fc, c->holder, c->key); return KEEP; } /* 'setTerrainNamed' */
static inline ps_relay set_weather_named(ps_env *E, const ps_ctx *c, int fc) { set_weather(E, fc, c->holder, true); return KEEP; }   /* 'setWeatherNamed' */
static inline int base_species_of(ps_env *E, int a) { return E->dx->species[mon_of(E, a)->base_species].base_species; } /* 'spBaseSpecies' of 'monBaseSpecies' */
static inline ps_relay cure_when(ps_env *E, const ps_ctx *c, bool cond) { if (cond) cure_status(E, c->holder); return KEEP; } /* 'cureWhen' */

/* ---- Weather */
NATIVE(SandstormWeather) { return keep_after_damage(E, c, max_i(1, holder_mon(E, c)->max_hp / 16)); }
NATIVE(SandstormSpD) { return weather_stat(E, c, r, TY_Rock); }
NATIVE(SnowscapeDef) { return weather_stat(E, c, r, TY_Ice); }
NATIVE(SunnyDayDamage) {
  if (!c->mv || c->source < 0) return KEEP;
  if (c->mv->ix == MV_hydrosteam && own_weather(E, c, c->holder)) return chained(c, 3, 2);
  if (!own_weather(E, c, c->source)) return KEEP;
  if (c->mv->type == TY_Fire) return chained(c, 3, 2);
  return chain_if(c, c->mv->type == TY_Water, 1, 2);
}
NATIVE(RainDanceDamage) {
  if (!c->mv || c->source < 0 || !own_weather(E, c, c->source)) return KEEP;
  if (c->mv->type == TY_Water) return chained(c, 3, 2);
  return chain_if(c, c->mv->type == TY_Fire, 1, 2);
}
NATIVE(SunnyDayImmunity) { return stop_if(sym_is(r, SYM_frz) && own_weather(E, c, c->holder)); }
NATIVE(SandRushImmunity) { return stop_if(sym_is(r, SYM_sandstorm)); }
NATIVE(Hydration) {
  int w = effective_weather_of(E, c->holder);
  return cure_when(E, c, holder_mon(E, c)->status != ST_NONE && (w == FC_raindance || w == FC_primordialsea));
}

/* ---- Terrain */
NATIVE(TerrainDuration) { return duration_for(E, c, IT_terrainextender); }
NATIVE(ElectricTerrainSetStatus) { return stop_if(sym_is(r, SYM_slp) && grounded_holder(E, c)); }
NATIVE(ElectricTerrainTryAddVolatile) { return stop_if(sym_is(r, SYM_yawn) && grounded_holder(E, c)); }
NATIVE(ElectricTerrainPower) { return move_type_power(c, TY_Electric, grounded_holder(E, c), 5325, 4096); }
NATIVE(GrassyTerrainPower) {
  if (c->mv && c->source >= 0 && move_in(c->mv, MV_earthquake, MV_bulldoze, MV_magnitude) && is_grounded(E, c->source) && !is_semi_invulnerable(E, c->source))
    return chained(c, 1, 2);
  return move_type_power(c, TY_Grass, is_grounded(E, c->holder), 5325, 4096);
}
NATIVE(GrassyTerrainHeal) {
  if (grounded_holder(E, c)) battle_heal(E, c->holder, c->holder, NULL, c->key, max_i(1, holder_mon(E, c)->max_hp / 16));
  return KEEP;
}
NATIVE(MistyTerrainSetStatus) { return stop_if(grounded_holder(E, c)); }
NATIVE(MistyTerrainTryAddVolatile) { return stop_if(sym_is(r, SYM_confusion) && grounded_holder(E, c)); }
NATIVE(MistyTerrainPower) {
  return chain_if(c, c->mv && c->source >= 0 && c->mv->type == TY_Dragon && is_grounded(E, c->source) && !is_semi_invulnerable(E, c->source), 1, 2);
}
NATIVE(PsychicTerrainTryHit) {
  if (!c->mv || c->source < 0 || c->mv->priority <= 0 || is_semi_invulnerable(E, c->holder) || c->source == c->holder) return KEEP;
  return stop_if(is_grounded(E, c->holder));
}
NATIVE(PsychicTerrainPower) { return move_type_power(c, TY_Psychic, grounded_holder(E, c), 5325, 4096); }

/* ---- Overcoat, Leaf Guard */
NATIVE(OvercoatImmunity) { return stop_if(sym_is(r, SYM_sandstorm) || sym_is(r, SYM_hail) || sym_is(r, SYM_powder)); }
NATIVE(OvercoatTryHit) { return stop_if(c->mv && c->source >= 0 && c->mv->powder && c->source != c->holder && !type_immune_to(E, c->holder, SYM_powder)); }
NATIVE(LeafGuardSetStatus) { return stop_if(in_sun(E, c->holder)); }
NATIVE(LeafGuardTryAddVolatile) { return stop_if(sym_is(r, SYM_yawn) && in_sun(E, c->holder)); }

/* ---- Protosynthesis, Quark Drive, Booster Energy. The volatile's state: a the best stat, b whether Booster Energy added it. */
NATIVE(ParadoxStart) {
  int best = best_stat(E, has_pseudo(E, FC_wonderroom), c->holder);
  ps_effect_state *st = own_state(E, c);
  if (st) { st->a = best; st->b = c->effect == KEY(K_ITEM, IT_boosterenergy); }
  return KEEP;
}
static ps_relay paradox_boost(ps_env *E, ps_ctx *c, int ix, int n, int d) { /* 'paradoxBoost' */
  const ps_effect_state *st = own_state(E, c);
  return chain_if(c, st && st->a == ix && !ignoring_ability(E, c->holder), n, d);
}
NATIVE(ParadoxAtk) { return paradox_boost(E, c, S_ATK, 5325, 4096); }
NATIVE(ParadoxDef) { return paradox_boost(E, c, S_DEF, 5325, 4096); }
NATIVE(ParadoxSpA) { return paradox_boost(E, c, S_SPA, 5325, 4096); }
NATIVE(ParadoxSpD) { return paradox_boost(E, c, S_SPD, 5325, 4096); }
NATIVE(ParadoxSpe) { return paradox_boost(E, c, S_SPE, 3, 2); }
NATIVE(UnburdenSpe) { return chain_if(c, holder_mon(E, c)->item < 0 && !ignoring_ability(E, c->holder), 2, 1); }
NATIVE(ProtosynthesisStart) { single_event(E, EV_WeatherChange, c->key, c->owner, -1, NULL, RNONE); return KEEP; }
NATIVE(QuarkDriveStart) { single_event(E, EV_TerrainChange, c->key, c->owner, -1, NULL, RNONE); return KEEP; }
static ps_relay paradox_change(ps_env *E, const ps_ctx *c, int vol, bool up) {
  if (up) add_volatile(E, c->holder, vol, -1, NULL, c->key);
  else {
    const ps_effect_state *st = vol_state(E, c->holder, vol);
    if (!(st && st->b == 1)) remove_volatile_end(E, c->holder, vol); /* 'fromBoosterOf' */
  }
  return KEEP;
}
NATIVE(ProtosynthesisWeatherChange) { return paradox_change(E, c, C_Protosynthesis, effective_weather(E) == FC_sunnyday); }
NATIVE(QuarkDriveTerrainChange) { return paradox_change(E, c, C_QuarkDrive, effective_terrain(E) == FC_electricterrain); }
NATIVE(ProtosynthesisEnd) { remove_volatile(E, c->holder, C_Protosynthesis); return KEEP; }
NATIVE(QuarkDriveEnd) { remove_volatile(E, c->holder, C_QuarkDrive); return KEEP; }
static void paradox(ps_env *E, const ps_ctx *c, int ability, int vol, bool active) { /* 'paradox' */
  if (has_ability(E, c->holder, ability) && !active && use_item(E, c->holder, c->key)) add_volatile(E, c->holder, vol, -1, NULL, c->key);
}
static ps_relay booster_update(ps_env *E, const ps_ctx *c) { /* 'boosterUpdate' */
  const ps_effect_state *st = own_state(E, c);
  if (st && st->a == 1) {
    paradox(E, c, AB_protosynthesis, C_Protosynthesis, effective_weather(E) == FC_sunnyday);
    paradox(E, c, AB_quarkdrive, C_QuarkDrive, effective_terrain(E) == FC_electricterrain);
  }
  return KEEP;
}
NATIVE(BoosterEnergyStart) { set_own_a(E, c, 1); return booster_update(E, c); }
NATIVE(BoosterEnergyUpdate) { return booster_update(E, c); }

/* ---- Unburden, items that stay, Knock Off */
static ps_relay unburden(ps_env *E, const ps_ctx *c) { add_volatile(E, c->holder, C_Unburden, -1, NULL, c->key); return KEEP; }
NATIVE(UnburdenAfterUseItem) { return unburden(E, c); }
NATIVE(UnburdenTakeItem) { return unburden(E, c); }
NATIVE(UnburdenEnd) { if (holder_mon(E, c)->hp > 0) remove_volatile(E, c->holder, C_Unburden); return KEEP; }
NATIVE(BoosterTakeItem) { return stop_if(E->dx->species[holder_mon(E, c)->base_species].paradox); }
NATIVE(KnockOffPower) {
  if (c->source < 0) return KEEP;
  int ix = mon_of(E, c->source)->item;
  return chain_if(c, ix >= 0 && item_take_event(E, c->source, c->source, c->source, ix, c->mv), 3, 2);
}
NATIVE(PlateTakeItem) { return stop_if(base_species_of(E, c->holder) == SP_arceus || (c->source >= 0 && base_species_of(E, c->source) == SP_arceus)); }
NATIVE(MaskTakeItem) { return stop_if(base_species_of(E, c->holder) == SP_ogerpon); }
NATIVE(OgerponMaskPower) {
  if (KEY_KIND(c->key) != K_ITEM) return KEEP;
  int ix = KEY_ID(c->key), sp = holder_mon(E, c)->base_species;
  return chain_if(c, (ix == IT_wellspringmask && (sp == SP_ogerponwellspring || sp == SP_ogerponwellspringtera)) ||
                     (ix == IT_hearthflamemask && (sp == SP_ogerponhearthflame || sp == SP_ogerponhearthflametera)) ||
                     (ix == IT_cornerstonemask && (sp == SP_ogerponcornerstone || sp == SP_ogerponcornerstonetera)), 4915, 4096);
}
NATIVE(SoulDewPower) {
  int base = base_species_of(E, c->holder);
  return chain_if(c, (base == SP_latias || base == SP_latios) && (of_type(c->mv, TY_Psychic) || of_type(c->mv, TY_Dragon)), 4915, 4096);
}
NATIVE(LightBallModify) { return chain_if(c, base_species_of(E, c->holder) == SP_pikachu, 2, 1); }

/* ---- Encore, Taunt */
NATIVE(EncoreStart) {
  const ps_mon *m = holder_mon(E, c);
  int lm = m->last_move;
  for (int i = 0; lm >= 0 && i < m->n_moves; i++)
    if (m->moves[i].move == lm) {
      if (E->dx->moves[lm].fail_encore || m->moves[i].pp == 0) break;
      int extra = will_move(E, c->holder) ? 0 : 1;
      ps_effect_state *st = own_state(E, c);
      if (st) { st->a = lm; st->duration = (int16_t)(st->duration + extra); }
      return KEEP;
    }
  return STOP;
}
NATIVE(EncoreOverride) {
  const ps_effect_state *st = own_state(E, c);
  return c->mv && st && st->a >= 0 && c->mv->sym != E->dx->moves[st->a].sym ? RTEXT(E->dx->moves[st->a].sym) : KEEP;
}
NATIVE(EncoreResidual) {
  const ps_mon *m = holder_mon(E, c);
  int e = own_a(E, c, -1);
  for (int i = 0; i < m->n_moves; i++) if (m->moves[i].move == e && m->moves[i].pp > 0) return KEEP;
  remove_volatile_end(E, c->holder, C_Encore);
  return KEEP;
}
NATIVE(EncoreDisable) {
  ps_mon *m = holder_mon(E, c);
  int e = own_a(E, c, -1);
  bool knows = false;
  for (int i = 0; i < m->n_moves; i++) knows |= m->moves[i].move == e;
  if (e >= 0 && knows)
    for (int i = 0; i < m->n_moves; i++) if (m->moves[i].move != e) disable_slot(m, i);
  return KEEP;
}
NATIVE(TauntStart) {
  if (holder_mon(E, c)->active_turns > 0 && !will_move(E, c->holder)) {
    ps_effect_state *st = own_state(E, c);
    if (st) st->duration++;
  }
  return KEEP;
}
NATIVE(TauntBeforeMove) { return stop_if(c->mv && c->mv->status && c->mv->ix != MV_mefirst); }
NATIVE(TauntDisable) {
  ps_mon *m = holder_mon(E, c);
  for (int i = 0; i < m->n_moves; i++) if (E->dx->moves[m->moves[i].move].status && m->moves[i].move != MV_mefirst) disable_slot(m, i);
  return KEEP;
}

/* ---- Terrain and weather setters */
NATIVE(GrassySurge) { return set_terrain_named(E, c, FC_grassyterrain); }
NATIVE(PsychicSurge) { return set_terrain_named(E, c, FC_psychicterrain); }
NATIVE(MistySurge) { return set_terrain_named(E, c, FC_mistyterrain); }
NATIVE(ElectricSurge) { return set_terrain_named(E, c, FC_electricterrain); }
NATIVE(Drought) { return set_weather_named(E, c, FC_sunnyday); }
NATIVE(Drizzle) { return set_weather_named(E, c, FC_raindance); }
NATIVE(SandStream) { return set_weather_named(E, c, FC_sandstorm); }
NATIVE(SnowWarning) { return set_weather_named(E, c, FC_snowscape); }
NATIVE(SandSpitDamagingHit) { return set_weather_named(E, c, FC_sandstorm); }

NATIVE(ToxicDebris) {
  if (!c->mv || c->source < 0 || !c->mv->physical) return KEEP;
  int p = PLAYER(c->source);
  const ps_effect_state *st = owner_state(E, OWN_SIDE(p), KEY(K_SIDE, FC_toxicspikes));
  if (!st || st->a < 2) add_side_condition(E, p, FC_toxicspikes, c->holder);
  return KEEP;
}
NATIVE(EmbodyAspectTeal) { return embody_aspect(E, c, SP_ogerpontealtera, S_SPE); }
NATIVE(EmbodyAspectWellspring) { return embody_aspect(E, c, SP_ogerponwellspringtera, S_SPD); }
NATIVE(EmbodyAspectCornerstone) { return embody_aspect(E, c, SP_ogerponcornerstonetera, S_DEF); }
NATIVE(EmbodyAspectHearthflame) { return embody_aspect(E, c, SP_ogerponhearthflametera, S_ATK); }

/* ---- Disguise */
NATIVE(DisguiseDamage) {
  int sp = holder_mon(E, c)->species;
  if (!key_kind_is(c->effect, K_MOVE) || (sp != SP_mimikyu && sp != SP_mimikyutotem)) return KEEP;
  set_own_a(E, c, 1);
  return RINT(0);
}
NATIVE(DisguiseCriticalHit) { return stop_if(c->mv && disguise_guards(E, c->holder, c->mv)); }
NATIVE(DisguiseUpdate) {
  const ps_mon *m = holder_mon(E, c);
  int sp = m->species, max_hp = m->max_hp;
  if ((sp != SP_mimikyu && sp != SP_mimikyutotem) || m->ability_state.a != 1) return KEEP;
  forme_change(E, c->holder, sp == SP_mimikyutotem ? SP_mimikyubustedtotem : SP_mimikyubusted, c->key, true);
  damage_mon(E, c->holder, c->holder, NULL, KEY_NONE, max_hp / 8);
  return KEEP;
}

/* ---- Boosts */
NATIVE(IntimidateStart) {
  int foe = foe_of(E, c->holder);
  if (side_of(E, !PLAYER(c->holder))->has_active && mon_of(E, foe)->hp > 0 && !vol_state(E, foe, C_Substitute)) boost_one(E, c->holder, NULL, c->key, foe, S_ATK, -1);
  return KEEP;
}
NATIVE(DauntlessShieldStart) {
  ps_mon *m = holder_mon(E, c);
  if (m->shield_boost) return KEEP;
  m->shield_boost = 1;
  boost_one(E, -1, NULL, c->key, c->holder, S_DEF, 1);
  return KEEP;
}
static bool any_fall(ps_relay r) {
  if (r.tag != R_BOOSTS) return false;
  const ps_boosts *t = r.p;
  for (int i = 0; i < t->n; i++) if (t->at[i].by < 0) return true;
  return false;
}
static ps_relay answer_fall(ps_env *E, const ps_ctx *c, ps_relay r, int stat) {
  if (any_fall(r) && c->source >= 0 && PLAYER(c->source) != PLAYER(c->holder)) boost_one(E, c->holder, c->mv, c->key, c->holder, stat, 2);
  return KEEP;
}
NATIVE(DefiantAfterEachBoost) { return answer_fall(E, c, r, S_ATK); }
NATIVE(CompetitiveAfterEachBoost) { return answer_fall(E, c, r, S_SPA); }
NATIVE(ContraryChangeBoost) {
  if (r.tag != R_BOOSTS) return KEEP;
  ps_boosts *t = r.p;
  for (int i = 0; i < t->n; i++) t->at[i].by = (int8_t)-t->at[i].by;
  return KEEP;
}
/* the table without the entries of a stat (any stat for -1), of those only the falls when falls */
static void drop_boosts(ps_boosts *t, int stat, bool falls) {
  int n = 0;
  for (int i = 0; i < t->n; i++)
    if ((stat >= 0 && t->at[i].stat != stat) || (falls && t->at[i].by >= 0)) t->at[n++] = t->at[i];
  t->n = n;
}
static ps_relay guard_falls(const ps_ctx *c, ps_relay r, int stat) {
  if (r.tag == R_BOOSTS && c->source != c->holder) drop_boosts(r.p, stat, true);
  return KEEP;
}
NATIVE(ClearBodyTryBoost) { return guard_falls(c, r, -1); }
NATIVE(BigPecksTryBoost) { return guard_falls(c, r, S_DEF); }
NATIVE(KeenEyeTryBoost) { return guard_falls(c, r, S_ACC); }
NATIVE(KeenEyeModifyMove) {
  if (r.tag == R_MOVEEDITS) ((ps_mv *)r.p)->ignore_evasion = true;
  return KEEP;
}
static bool intimidated(const ps_ctx *c, ps_relay r) { /* Intimidate, and the table changes Attack */
  if (r.tag != R_BOOSTS || !by_ability(c, AB_intimidate)) return false;
  const ps_boosts *t = r.p;
  for (int i = 0; i < t->n; i++) if (t->at[i].stat == S_ATK && t->at[i].by != 0) return true;
  return false;
}
NATIVE(InnerFocusTryBoost) {
  if (intimidated(c, r)) drop_boosts(r.p, S_ATK, false);
  return KEEP;
}
NATIVE(InnerFocusTryAddVolatile) { return stop_if(sym_is(r, SYM_flinch)); }
NATIVE(GuardDogTryBoost) {
  if (!intimidated(c, r)) return KEEP;
  boost_one(E, c->holder, c->mv, c->key, c->holder, S_ATK, 1);
  drop_boosts(r.p, S_ATK, false);
  return KEEP;
}
NATIVE(GuardDogDragOut) { return STOP; }
NATIVE(MirrorArmorTryBoost) {
  if (r.tag != R_BOOSTS || c->source < 0 || c->source == c->holder || by_ability(c, AB_mirrorarmor)) return KEEP;
  ps_boosts *t = r.p;
  int n = 0;
  for (int i = 0; i < t->n; i++) {
    int stat = t->at[i].stat, by = t->at[i].by;
    if (by >= 0 || holder_mon(E, c)->boosts[stat] == -6) t->at[n++] = t->at[i];
    else if (mon_of(E, c->source)->hp > 0) boost_one(E, c->holder, c->mv, c->key, c->source, stat, by);
  }
  t->n = n;
  return KEEP;
}
NATIVE(WeakArmorDamagingHit) {
  if (!c->mv || !c->mv->physical) return KEEP;
  ps_boosts t = {.n = 2};
  t.at[0].stat = S_DEF, t.at[0].by = -1;
  t.at[1].stat = S_SPE, t.at[1].by = 2;
  boost_mon(E, c->holder, c->mv, c->key, c->holder, &t);
  return KEEP;
}
NATIVE(JustifiedDamagingHit) {
  if (of_type(c->mv, TY_Dark)) boost_one(E, c->source, c->mv, c->key, c->holder, S_ATK, 1);
  return KEEP;
}
NATIVE(GooeyDamagingHit) {
  if (c->mv && c->source >= 0 && check_contact(E, c->mv, c->source)) boost_one(E, c->holder, c->mv, c->key, c->source, S_SPE, -1);
  return KEEP;
}
NATIVE(SpeedBoostResidual) {
  if (holder_mon(E, c)->active_turns > 0) boost_one(E, -1, NULL, c->key, c->holder, S_SPE, 1);
  return KEEP;
}

/* ---- Power and damage */
NATIVE(Multiscale) { const ps_mon *m = holder_mon(E, c); return chain_if(c, m->hp >= m->max_hp, 1, 2); }
NATIVE(Sharpness) { return chain_if(c, c->mv && c->mv->slicing, 3, 2); }
NATIVE(TintedLens) { return chain_if(c, c->mv && c->source >= 0 && hit_type_mod(E, c->source, c->mv) < 0, 2, 1); }
NATIVE(Sniper) { return chain_if(c, c->crit, 3, 2); }
NATIVE(Guts) { return chain_if(c, holder_mon(E, c)->status != ST_NONE, 3, 2); }
NATIVE(HeatproofDamage) { return c->effect == KEY(K_STATUS, C_Brn) && r.tag == R_INT ? RINT(r.i == 0 ? 0 : max_i(1, r.i / 2)) : KEEP; }

/* ---- Status immunities */
NATIVE(PurifyingSaltSetStatus) { return STOP; }
NATIVE(PurifyingSaltTryAddVolatile) { return stop_if(sym_is(r, SYM_yawn)); }
NATIVE(InsomniaUpdate) { return cure_when(E, c, holder_mon(E, c)->status == ST_SLP); }
NATIVE(InsomniaSetStatus) { return stop_if(sym_is(r, SYM_slp)); }
NATIVE(InsomniaTryAddVolatile) { return stop_if(sym_is(r, SYM_yawn)); }
NATIVE(WaterBubbleSetStatus) { return stop_if(sym_is(r, SYM_brn)); }
NATIVE(WaterBubbleUpdate) { return cure_when(E, c, holder_mon(E, c)->status == ST_BRN); }
NATIVE(ComatoseSetStatus) { return STOP; }
NATIVE(ImmunityUpdate) { int st = holder_mon(E, c)->status; return cure_when(E, c, st == ST_PSN || st == ST_TOX); }
NATIVE(ImmunitySetStatus) { return stop_if(sym_is(r, SYM_psn) || sym_is(r, SYM_tox)); }
NATIVE(LimberUpdate) { return cure_when(E, c, holder_mon(E, c)->status == ST_PAR); }
NATIVE(LimberSetStatus) { return stop_if(sym_is(r, SYM_par)); }
NATIVE(MagmaArmorUpdate) { return cure_when(E, c, holder_mon(E, c)->status == ST_FRZ); }
NATIVE(MagmaArmorImmunity) { return stop_if(sym_is(r, SYM_frz)); }

/* ---- Flash Fire, Supreme Overlord, Vessel of Ruin, Unaware */
NATIVE(FlashFireTryHit) {
  if (!c->mv || c->source < 0 || c->source == c->holder || c->mv->type != TY_Fire) return KEEP;
  add_volatile(E, c->holder, C_FlashFire, -1, NULL, KEY_NONE);
  return STOP;
}
NATIVE(FlashFireEnd) { remove_volatile_end(E, c->holder, C_FlashFire); return KEEP; }
NATIVE(FlashFireBoost) { return chain_if(c, of_type(c->mv, TY_Fire) && has_ability(E, c->holder, AB_flashfire), 3, 2); }
NATIVE(SupremeOverlordStart) {
  int tf = side_of(E, PLAYER(c->holder))->total_fainted;
  if (tf != 0) holder_mon(E, c)->ability_state.a = min_i(tf, 5);
  return KEEP;
}
KEEPS(SupremeOverlordEnd)
NATIVE(SupremeOverlordPower) {
  static const int power[6] = {4096, 4506, 4915, 5325, 5734, 6144};
  int fallen = holder_mon(E, c)->ability_state.a;
  return chain_if(c, fallen >= 1 && fallen <= 5, power[fallen >= 1 && fallen <= 5 ? fallen : 0], 4096);
}
NATIVE(VesselOfRuinSpA) {
  if (!c->mv || has_ability(E, c->target, AB_vesselofruin)) return KEEP;
  if (c->mv->ruined_spa == -1) { /* 'KeepMarked' with the holder's 'actorCode' */
    chained(c, 3, 4);
    return (ps_relay){R_KEEPMARKED, c->holder, NULL};
  }
  return chain_if(c, c->mv->ruined_spa == c->holder, 3, 4);
}
NATIVE(UnawareModifyBoost) {
  int pokemon = c->target;
  if (r.tag != R_BOOSTS || !E->b->active_move.present || pokemon == c->holder) return KEEP;
  int active = E->b->active_move.user;
  unsigned zeroed = 0;
  if (c->holder == active && pokemon == foe_of(E, active)) zeroed |= 1u << S_DEF | 1u << S_SPD | 1u << S_EVA;
  if (pokemon == active && c->holder == foe_of(E, active)) zeroed |= 1u << S_ATK | 1u << S_DEF | 1u << S_SPA | 1u << S_ACC;
  ps_boosts *t = r.p;
  for (int i = 0; i < t->n; i++) if (zeroed & 1u << t->at[i].stat) t->at[i].by = 0;
  return KEEP;
}

/* ---- Contact and damaging hits */
NATIVE(AftermathDamagingHit) {
  if (c->mv && c->source >= 0 && holder_mon(E, c)->hp <= 0 && check_contact(E, c->mv, c->source))
    damage_mon(E, c->source, c->holder, NULL, c->key, max_i(1, mon_of(E, c->source)->max_hp / 4));
  return KEEP;
}
NATIVE(DampTryMove) { return stop_if(c->mv && (move_in(c->mv, MV_explosion, MV_mindblown, MV_mistyexplosion) || c->mv->ix == MV_selfdestruct)); }
NATIVE(DampDamage) { return stop_if(by_ability(c, AB_aftermath)); }
NATIVE(AromaVeilTryAddVolatile) {
  return stop_if(sym_is(r, SYM_attract) || sym_is(r, SYM_disable) || sym_is(r, SYM_encore) || sym_is(r, SYM_healblock) || sym_is(r, SYM_taunt) || sym_is(r, SYM_torment));
}
NATIVE(CursedBodyDamagingHit) {
  if (c->mv && c->source >= 0 && !has_vol(E, c->source, C_Disable) && !c->mv->future_move && c->mv->ix != MV_struggle && random_chance(E, 3, 10))
    add_volatile(E, c->source, C_Disable, c->holder, NULL, c->key);
  return KEEP;
}
NATIVE(EarthEaterTryHit) { return absorb_heal(E, c, TY_Ground); }
NATIVE(EffectSporeDamagingHit) {
  if (!c->mv || c->source < 0 || !check_contact(E, c->mv, c->source) || !run_status_immunity(E, c->source, SYM_powder)) return KEEP;
  int n = roll(E, 0, 100);
  if (n < 30) try_set_status(E, c->source, n < 11 ? SID_SLP : n < 21 ? SID_PAR : SID_PSN, c->holder, c->key);
  return KEEP;
}
NATIVE(ElectromorphosisDamagingHit) { add_volatile(E, c->holder, C_Charge, c->source, NULL, c->key); return KEEP; }
NATIVE(IceBodyWeather) {
  if (weather_effect_is(c, FC_hail) || weather_effect_is(c, FC_snowscape)) battle_heal(E, c->holder, c->source, NULL, c->key, max_i(1, holder_mon(E, c)->max_hp / 16));
  return KEEP;
}
NATIVE(IceBodyImmunity) { return stop_if(sym_is(r, SYM_hail)); }
NATIVE(LightningRodTryHit) { return absorb_boost(E, c, TY_Electric, S_SPA); }
NATIVE(MotorDriveTryHit) { return absorb_boost(E, c, TY_Electric, S_SPE); }
NATIVE(LiquidOozeTryHeal) {
  if (c->effect == KEY_NONE || r.tag != R_INT) return KEEP;
  if (c->effect != DRAIN_CAUSE && c->effect != KEY(K_VOLATILE, C_LeechSeed) && !move_is(c->mv, MV_strengthsap)) return KEEP;
  damage_mon(E, c->target, c->holder, NULL, c->key, r.i);
  return RINT(0);
}
NATIVE(MoodyResidual) {
  const int8_t *boosts = holder_mon(E, c)->boosts;
  int xs[5], n = 0, up = -1;
  ps_boosts t = {.n = 0};
  for (int s = S_ATK; s <= S_SPE; s++) if (boosts[s] < 6) xs[n++] = s;
  if (n) up = xs[roll(E, 0, n)];
  n = 0;
  for (int s = S_ATK; s <= S_SPE; s++) if (boosts[s] > -6 && s != up) xs[n++] = s;
  if (up >= 0) t.at[t.n].stat = (int8_t)up, t.at[t.n++].by = 2;
  if (n) t.at[t.n].stat = (int8_t)xs[roll(E, 0, n)], t.at[t.n++].by = -1;
  boost_mon(E, c->holder, NULL, c->key, c->holder, &t);
  return KEEP;
}
NATIVE(ObliviousUpdate) {
  if (has_vol(E, c->holder, C_Attract)) remove_volatile_end(E, c->holder, C_Attract);
  if (has_vol(E, c->holder, C_Taunt)) remove_volatile_end(E, c->holder, C_Taunt);
  return KEEP;
}
NATIVE(ObliviousImmunity) { return stop_if(sym_is(r, SYM_attract)); }
NATIVE(ObliviousTryHit) { return stop_if(move_in(c->mv, MV_attract, MV_captivate, MV_taunt)); }
NATIVE(OpportunistTrigger) {
  ps_boosts t = stored_boosts(&holder_mon(E, c)->ability_state);
  if (!t.n) return KEEP;
  boost_mon(E, c->source, NULL, c->key, c->holder, &t);
  ps_effect_state *st = own_state(E, c);
  if (st) st->a = st->b = -1;
  return KEEP;
}
NATIVE(OwnTempoUpdate) {
  if (has_vol(E, c->holder, C_Confusion)) remove_volatile_end(E, c->holder, C_Confusion);
  return KEEP;
}
NATIVE(OwnTempoTryAddVolatile) { return stop_if(sym_is(r, SYM_confusion)); }
NATIVE(PickupResidual) {
  const ps_mon *m = holder_mon(E, c);
  if (m->item >= 0) return KEEP;
  int foe = foe_of(E, c->holder);
  ps_mon *f = mon_of(E, foe);
  if (!side_of(E, !PLAYER(c->holder))->has_active || f->fainted || m->fainted || f->last_item < 0 || !f->used_item) return KEEP;
  roll(E, 0, 1); /* the draw over the one candidate */
  int item = f->last_item;
  f->last_item = -1;
  set_item(E, c->holder, item);
  return KEEP;
}
NATIVE(PoisonPointDamagingHit) { return contact_status(E, c, SID_PSN); }
NATIVE(FlameBodyDamagingHit) { return contact_status(E, c, SID_BRN); }
NATIVE(StaticDamagingHit) { return contact_status(E, c, SID_PAR); }
static bool shields_dust(ps_env *E, int a) { return has_ability(E, a, AB_shielddust) || has_item(E, a, IT_covertcloak); }
NATIVE(PoisonTouchDamagingHit) {
  int target = foe_of(E, c->holder);
  if (c->mv && !shields_dust(E, target) && check_contact(E, c->mv, target) && random_chance(E, 3, 10)) try_set_status(E, target, SID_PSN, c->holder, c->key);
  return KEEP;
}
NATIVE(ToxicChainDamagingHit) {
  int target = foe_of(E, c->holder);
  if (!shields_dust(E, target) && random_chance(E, 3, 10)) try_set_status(E, target, SID_TOX, c->holder, c->key);
  return KEEP;
}
NATIVE(RainDishWeather) {
  bool rainy = weather_effect_is(c, FC_raindance) || weather_effect_is(c, FC_primordialsea);
  if (rainy && effective_weather_of(E, c->holder) == KEY_ID(c->effect)) battle_heal(E, c->holder, c->source, NULL, c->key, max_i(1, holder_mon(E, c)->max_hp / 16));
  return KEEP;
}
NATIVE(RattledDamagingHit) {
  if (c->source >= 0 && (of_type(c->mv, TY_Dark) || of_type(c->mv, TY_Bug) || of_type(c->mv, TY_Ghost))) boost_one(E, c->source, c->mv, c->key, c->holder, S_SPE, 1);
  return KEEP;
}
NATIVE(RattledAfterBoost) {
  if (intimidated(c, r)) boost_one(E, c->source, c->mv, c->key, c->holder, S_SPE, 1);
  return KEEP;
}
NATIVE(RockHeadDamage) {
  const ps_active_move *am = &E->b->active_move;
  return stop_if(key_kind_is(c->effect, K_RECOIL) && am->present && am->move != MV_struggle);
}
NATIVE(RoughSkinDamagingHit) {
  if (c->mv && c->source >= 0 && check_contact(E, c->mv, c->source)) damage_mon(E, c->source, c->holder, NULL, c->key, max_i(1, mon_of(E, c->source)->max_hp / 8));
  return KEEP;
}
NATIVE(BadDreamsResidual) {
  int foe = foe_of(E, c->holder);
  const ps_mon *f = mon_of(E, foe);
  if (holder_mon(E, c)->hp > 0 && f->hp > 0 && f->active && (f->status == ST_SLP || has_ability(E, foe, AB_comatose)))
    damage_mon(E, foe, c->holder, NULL, c->key, max_i(1, f->max_hp / 8));
  return KEEP;
}
NATIVE(SynchronizeAfterSetStatus) {
  if (c->source < 0 || r.tag != R_TEXT || c->source == c->holder || c->effect == KEY(K_SIDE, FC_toxicspikes)) return KEEP;
  int sid = r.i == SYM_brn ? SID_BRN : r.i == SYM_par ? SID_PAR : r.i == SYM_psn ? SID_PSN : r.i == SYM_tox ? SID_TOX : -1;
  if (sid >= 0) try_set_status(E, c->source, sid, c->holder, c->key);
  return KEEP;
}
NATIVE(MagicianAfterMoveSecondarySelf) {
  const ps_mon *m = holder_mon(E, c);
  if (c->source < 0 || !c->mv || m->switch_flag == SW_FORCED || m->item >= 0 || has_vol(E, c->holder, C_Gem) || c->mv->ix == MV_fling || c->mv->status ||
      c->source == c->holder)
    return KEEP;
  int took = take_item(E, c->source, c->holder);
  if (took >= 0 && !set_item(E, c->holder, took)) restore_item(E, c->source, took);
  return KEEP;
}
