/* Native handlers: volatiles, trapping, forme and ability changes, field effects and rarer abilities (runNative9c, runNative10g, 10h, 10i and the end of 10f). */
#include "ps_native.h"

/* 'moveOwnHit10h': run at the call site of the hit (ps_move.c, move_own_hit) */
KEEPS(AcupressureHit)
KEEPS(ConversionHit)
KEEPS(Conversion2Hit)
KEEPS(ForestsCurseHit)
KEEPS(MagicPowderHit)
KEEPS(SoakHit)
KEEPS(DoodleHit)
KEEPS(EntrainmentHit)
KEEPS(RolePlayHit)
KEEPS(SimpleBeamHit)
KEEPS(GuardSplitHit)
KEEPS(PowerSplitHit)
KEEPS(SpeedSwapHit)
KEEPS(GuardSwapHit)
KEEPS(HeartSwapHit)
KEEPS(MimicHit)
KEEPS(SketchHit)
KEEPS(ReflectTypeHit)

/* Logged only */
KEEPS(SlowStartEnd)
KEEPS(PerishSongResidual)
KEEPS(WonderRoomModifyMove)

static inline int base_species_of(ps_env *E, int species) { return E->dx->species[species].base_species; }

NATIVE(NoGuardAccuracy) { return c->mv && (c->source == c->holder || c->target == c->holder) ? RBOOL(1) : KEEP; }

/* ---- Residual volatiles */
NATIVE(LeechSeedStart) { set_own_a(E, c, PLAYER(c->source >= 0 ? c->source : c->holder)); return KEEP; }
NATIVE(LeechSeedResidual) {
  int p = own_a(E, c, -1);
  if (p < 0) return KEEP;
  if (!side_of(E, p != 0)->has_active) return KEEP;
  int tgt = active_actor(E, p != 0);
  const ps_mon *t = mon_of(E, tgt);
  if (t->fainted || t->hp <= 0) return KEEP;
  int d = damage_mon(E, c->holder, tgt, NULL, c->key, max_i(1, holder_mon(E, c)->max_hp / 8));
  if (d > 0) battle_heal(E, tgt, c->holder, NULL, c->key, d);
  return KEEP;
}
NATIVE(SaltCureResidual) {
  int by = has_type(E, c->holder, TY_Water) || has_type(E, c->holder, TY_Steel) ? 4 : 8;
  return keep_after_damage(E, c, max_i(1, holder_mon(E, c)->max_hp / by));
}
NATIVE(CurseResidual) { return keep_after_damage(E, c, max_i(1, holder_mon(E, c)->max_hp / 4)); }

/* ---- Destiny Bond */
NATIVE(DestinyBondFaint) {
  int src = c->source;
  if (src >= 0 && c->effect == MOVE_CAUSE && mon_of(E, src)->hp > 0 && PLAYER(src) != PLAYER(c->holder)) apply_damage(E, src, -1, KEY_NONE, mon_of(E, src)->hp);
  return KEEP;
}
NATIVE(DestinyBondBeforeMove) {
  if (!move_is(c->mv, MV_destinybond)) remove_volatile_end(E, c->holder, C_DestinyBond);
  return KEEP;
}
NATIVE(DestinyBondMoveAborted) { remove_volatile_end(E, c->holder, C_DestinyBond); return KEEP; }

/* ---- Heal Block, Throat Chop */
NATIVE(HealBlockDuration) { return RINT(move_is(c->mv, MV_psychicnoise) ? 2 : 5); }
NATIVE(HealBlockStart) { mon_of(E, c->source >= 0 ? c->source : c->holder)->move_this_turn = MR_TRUE; return KEEP; }
NATIVE(HealBlockDisable) {
  ps_mon *m = holder_mon(E, c);
  for (int i = 0; i < m->n_moves; i++) if (E->dx->moves[m->moves[i].move].heal) disable_slot(m, i);
  return KEEP;
}
NATIVE(HealBlockBeforeMove) { return c->mv && c->mv->heal ? STOP : KEEP; }
NATIVE(HealBlockModifyMove) { return c->mv && c->mv->heal ? STOP : KEEP; }
NATIVE(HealBlockTryHeal) { return STOP; }
NATIVE(HealBlockRestart) {
  ps_mon *s = mon_of(E, c->source >= 0 ? c->source : c->holder);
  if (!move_is(c->mv, MV_psychicnoise) && s->move_this_turn != MR_TRUE) s->move_this_turn = MR_FALSE;
  return KEEP;
}
NATIVE(ThroatChopDisable) {
  ps_mon *m = holder_mon(E, c);
  for (int i = 0; i < m->n_moves; i++) if (E->dx->moves[m->moves[i].move].sound) disable_slot(m, i);
  return KEEP;
}
NATIVE(ThroatChopBeforeMove) { return c->mv && c->mv->sound ? STOP : KEEP; }
NATIVE(ThroatChopModifyMove) { return c->mv && c->mv->sound ? STOP : KEEP; }

/* ---- Smack Down, Magnet Rise, Focus Energy */
static bool smack_down_flyer(ps_env *E, int a) { /* 'smackDownFlyer' */
  bool flew = remove_volatile_end(E, a, C_Fly) || remove_volatile_end(E, a, C_Bounce);
  if (flew) {
    cancel_move(E, a);
    remove_volatile_end(E, a, C_TwoTurnMove);
  }
  return flew;
}
NATIVE(SmackDownStart) {
  int a = c->holder;
  bool rising = has_vol(E, a, C_MagnetRise);
  bool base = has_type(E, a, TY_Flying) || has_ability(E, a, AB_levitate) || has_ability(E, a, AB_eelevate);
  bool grounded = has_item(E, a, IT_ironball) || has_vol(E, a, C_Ingrain) || gravity_up(E);
  bool flew = smack_down_flyer(E, a);
  if (rising) remove_volatile(E, a, C_MagnetRise);
  return (base && !grounded) || flew || rising ? KEEP : STOP;
}
NATIVE(SmackDownRestart) { smack_down_flyer(E, c->holder); return KEEP; }
NATIVE(MagnetRiseImmunity) { return r.tag == R_TEXT && r.i == SYM_Ground ? STOP : KEEP; }
NATIVE(FocusEnergyCritRatio) { return r.tag == R_INT ? RINT(r.i + 2) : KEEP; }

/* ---- Stockpile. b counts the boosts it gave: 4 * Defense + Special Defense */
static void stockpile_boost(ps_env *E, const ps_ctx *c) { /* 'stockpileBoost' */
  int def = holder_mon(E, c)->boosts[S_DEF], spd = holder_mon(E, c)->boosts[S_SPD];
  ps_boosts t = {.n = 2, .at = {{S_DEF, 1}, {S_SPD, 1}}};
  boost_mon(E, c->holder, NULL, c->key, c->holder, &t);
  bool d_up = holder_mon(E, c)->boosts[S_DEF] != def, s_up = holder_mon(E, c)->boosts[S_SPD] != spd;
  ps_effect_state *st = own_state(E, c);
  if (st) st->b = (st->b / 4 + d_up) * 4 + st->b % 4 + s_up;
}
NATIVE(StockpileStart) {
  ps_effect_state *st = own_state(E, c);
  if (st) { st->a = 1; st->b = 0; }
  stockpile_boost(E, c);
  return KEEP;
}
NATIVE(StockpileRestart) {
  ps_effect_state *st = own_state(E, c);
  if (!st) return KEEP;
  if (st->a >= 3) return STOP;
  st->a++;
  stockpile_boost(E, c);
  return KEEP;
}
NATIVE(StockpileEnd) {
  const ps_effect_state *st = own_state(E, c);
  if (!st || st->b <= 0) return KEEP;
  int d = st->b / 4, s = st->b % 4;
  ps_boosts t = {.n = 0};
  if (d) { t.at[t.n].stat = S_DEF; t.at[t.n++].by = (int8_t)-d; }
  if (s) { t.at[t.n].stat = S_SPD; t.at[t.n++].by = (int8_t)-s; }
  boost_mon(E, c->holder, NULL, c->key, c->holder, &t);
  return KEEP;
}

/* ---- Trapping. Partial trapping: a is the trapper, b the divisor plus 16 * (the move + 1) */
NATIVE(PartiallyTrappedDuration) { return RINT(has_item(E, c->source >= 0 ? c->source : c->holder, IT_gripclaw) ? 8 : roll(E, 5, 7)); }
NATIVE(PartiallyTrappedStart) {
  int source = c->source >= 0 ? c->source : c->holder;
  ps_effect_state *st = own_state(E, c);
  if (st) {
    st->a = source;
    st->b = (has_item(E, source, IT_bindingband) ? 6 : 8) + 16 * (c->mv ? c->mv->ix + 1 : 0);
  }
  return KEEP;
}
NATIVE(PartiallyTrappedResidual) {
  const ps_effect_state *st = own_state(E, c);
  if (!st || st->a < 0) return KEEP;
  const ps_mon *s = mon_of(E, st->a);
  if (!s->active || s->hp <= 0 || s->active_turns == 0) {
    remove_volatile(E, c->holder, C_PartiallyTrapped);
    return KEEP;
  }
  int d = st->b & 15;
  return keep_after_damage(E, c, max_i(1, holder_mon(E, c)->max_hp / (d > 0 ? d : 8)));
}
NATIVE(PartiallyTrappedTrap) {
  const ps_effect_state *st = own_state(E, c);
  if (st && st->a >= 0 && mon_of(E, st->a)->active) try_trap(E, false, c->holder);
  return KEEP;
}
NATIVE(FairyLockTrap) { try_trap(E, false, c->holder); return KEEP; }
NATIVE(TrappedTrap) { try_trap(E, false, c->holder); return KEEP; }
NATIVE(NoRetreatStart) { return add_volatile(E, c->holder, C_Trapped, c->source, NULL, c->key) ? KEEP : STOP; }
NATIVE(FoeTrapPokemon) {
  int v = c->target, ability = KEY_ID(c->key);
  if (holder_mon(E, c)->fainted || mon_of(E, v)->fainted) return KEEP;
  bool traps = ability == AB_shadowtag   ? !has_ability(E, v, AB_shadowtag)
               : ability == AB_arenatrap ? is_grounded(E, v)
                                         : ability == AB_magnetpull && has_type(E, v, TY_Steel);
  if (traps) try_trap(E, true, v);
  return KEEP;
}
NATIVE(FoeMaybeTrapPokemon) {
  if (!holder_mon(E, c)->fainted && maybe_trap_guard(E, KEY_ID(c->key), c->target)) set_req_flag(mon_of(E, c->target), RQ_MAYBE_TRAPPED, true);
  return KEEP;
}

/* ---- Other volatiles */
NATIVE(PerishSongEnd) { faint_mon(E, c->holder, -1, KEY_NONE); return KEEP; }
NATIVE(YawnStart) { set_own_a(E, c, c->source >= 0 ? c->source : c->holder); return KEEP; }
NATIVE(YawnEnd) { try_set_status(E, c->holder, SID_SLP, own_a(E, c, -1), c->key); return KEEP; }
static bool last_is_struggle(const ps_mon *m) { return m->last_move == MV_struggle; }
NATIVE(TormentDisable) {
  ps_mon *m = holder_mon(E, c);
  if (m->last_move >= 0 && !last_is_struggle(m))
    for (int i = 0; i < m->n_moves; i++) if (m->moves[i].move == m->last_move) disable_slot(m, i);
  return KEEP;
}
NATIVE(UproarResidual) {
  if (has_vol(E, c->holder, C_ThroatChop)) remove_volatile_end(E, c->holder, C_Uproar);
  else if (last_is_struggle(holder_mon(E, c))) remove_volatile(E, c->holder, C_Uproar);
  return KEEP;
}
NATIVE(UproarSetStatus) { return r.tag == R_TEXT && r.i == SYM_slp ? RNULL : KEEP; }
NATIVE(RolloutStart) {
  ps_effect_state *st = own_state(E, c);
  if (st) { st->a = 0; st->b = 0; }
  return KEEP;
}
NATIVE(RolloutResidual) { if (last_is_struggle(holder_mon(E, c))) remove_volatile(E, c->holder, C_Rollout); return KEEP; }
NATIVE(SyrupBombStart) { set_own_a(E, c, c->source >= 0 ? c->source : c->holder); return KEEP; }
NATIVE(SyrupBombUpdate) {
  int src = own_a(E, c, -1);
  if (src >= 0 && !mon_of(E, src)->active) remove_volatile_end(E, c->holder, C_SyrupBomb);
  return KEEP;
}
NATIVE(SyrupBombResidual) {
  int src = own_a(E, c, -1);
  if (src >= 0) boost_one(E, src, NULL, c->key, c->holder, S_SPE, -1);
  return KEEP;
}
NATIVE(TarShotStart) { return holder_mon(E, c)->terastallized ? STOP : KEEP; }
static void swap_atk_def(ps_env *E, int a) {
  ps_mon *m = mon_of(E, a);
  uint16_t atk = m->stats[S_ATK];
  m->stats[S_ATK] = m->stats[S_DEF];
  m->stats[S_DEF] = atk;
}
NATIVE(PowerTrickStart) { swap_atk_def(E, c->holder); return KEEP; }
NATIVE(PowerTrickEnd) { swap_atk_def(E, c->holder); return KEEP; }
NATIVE(PowerTrickRestart) { remove_volatile_end(E, c->holder, C_PowerTrick); return KEEP; }
NATIVE(GastroAcidStart) {
  if (has_item(E, c->holder, IT_abilityshield)) return STOP;
  single_event_fx(E, EV_End, KEY(K_ABILITY, holder_mon(E, c)->ability), c->holder, c->holder, NULL, c->key, RNONE);
  return KEEP;
}

/* ---- Side and field effects */
static bool infiltrating(const ps_ctx *c) { return key_kind_is(c->effect, K_MOVE) && c->mv && c->mv->infiltrates; }
NATIVE(MistTryBoost) {
  if (r.tag != R_BOOSTS) return KEEP;
  if (infiltrating(c) && (c->source < 0 || PLAYER(c->source) != PLAYER(c->holder))) return KEEP;
  if (c->source < 0 || c->source == c->holder) return KEEP;
  ps_boosts *t = r.p;
  int n = 0;
  for (int i = 0; i < t->n; i++) if (t->at[i].by >= 0) t->at[n++] = t->at[i];
  t->n = n;
  return KEEP;
}
NATIVE(SafeguardSetStatus) {
  if (c->effect == KEY_NONE || c->source < 0 || c->effect == KEY(K_VOLATILE, C_Yawn)) return KEEP;
  if (infiltrating(c) && PLAYER(c->source) != PLAYER(c->holder)) return KEEP;
  return c->source != c->holder ? RNULL : KEEP;
}
NATIVE(SafeguardTryAddVolatile) {
  if (c->effect == KEY_NONE) return KEEP;
  if (infiltrating(c) && c->source >= 0 && PLAYER(c->source) != PLAYER(c->holder)) return KEEP;
  return r.tag == R_TEXT && (r.i == SYM_confusion || r.i == SYM_yawn) && c->source >= 0 && c->source != c->holder ? STOP : KEEP;
}
static ps_relay guard_block(ps_env *E, const ps_ctx *c) {
  locked_move_reset(E, c->source);
  return RTEXT(0);
}
NATIVE(QuickGuardTryHit) { return c->mv && c->source >= 0 && c->mv->priority > 0 && c->mv->protect ? guard_block(E, c) : KEEP; }
NATIVE(WideGuardTryHit) { return c->mv && c->source >= 0 && c->mv->spread_target && c->mv->protect ? guard_block(E, c) : KEEP; }
NATIVE(SilkTrapTryHit) {
  if (!c->mv || c->source < 0 || !c->mv->protect || c->mv->status) return KEEP;
  locked_move_reset(E, c->source);
  if (check_contact(E, c->mv, c->source)) boost_one(E, c->holder, &E->dx->moves[MV_silktrap], MOVE_CAUSE, c->source, S_SPE, -1);
  return RTEXT(0);
}
NATIVE(MagicRoomStart) {
  if (c->source >= 0) {
    ps_effect_state *st = own_state(E, c);
    if (st) st->b = c->source;
  }
  int at[2], n = get_all_active(E, false, at), items[2];
  for (int i = 0; i < n; i++) items[i] = mon_of(E, at[i])->item;
  for (int i = 0; i < n; i++) if (items[i] >= 0) single_event(E, EV_End, KEY(K_ITEM, items[i]), at[i], -1, NULL, RNONE);
  return KEEP;
}

/* ---- Abilities: on a faint, a hit, a status or a boost */
NATIVE(FrzStart) {
  const ps_mon *m = holder_mon(E, c);
  if (m->species == SP_shayminsky && base_species_of(E, m->base_species) == SP_shaymin) forme_change(E, c->holder, SP_shaymin, c->key, true);
  return KEEP;
}
NATIVE(SteadfastFlinch) { boost_one(E, -1, NULL, c->key, c->holder, S_SPE, 1); return KEEP; }
static bool live_foe(ps_env *E, int a, int *foe) { /* 'foesOf' */
  int p = !PLAYER(a);
  if (!side_of(E, p)->has_active) return false;
  *foe = active_actor(E, p);
  return mon_of(E, *foe)->hp > 0;
}
NATIVE(DownloadStart) {
  bool wonder = has_pseudo(E, FC_wonderroom);
  int def = 0, spd = 0, f;
  if (live_foe(E, c->holder, &f)) {
    const ps_mon *m = mon_of(E, f);
    def = boosted_stat(m->stats[S_DEF], m->boosts[wonder ? S_SPD : S_DEF]);
    spd = boosted_stat(m->stats[S_SPD], m->boosts[wonder ? S_DEF : S_SPD]);
  }
  if (def != 0 && def >= spd) boost_one(E, -1, NULL, c->key, c->holder, S_SPA, 1);
  else if (spd != 0) boost_one(E, -1, NULL, c->key, c->holder, S_ATK, 1);
  return KEEP;
}
NATIVE(IntrepidSwordStart) {
  ps_mon *m = holder_mon(E, c);
  if (m->sword_boost) return KEEP;
  m->sword_boost = 1;
  boost_one(E, -1, NULL, c->key, c->holder, S_ATK, 1);
  return KEEP;
}
NATIVE(SupersweetSyrupStart) {
  ps_mon *m = holder_mon(E, c);
  if (m->syrup_triggered) return KEEP;
  m->syrup_triggered = 1;
  int f;
  if (live_foe(E, c->holder, &f) && !has_vol(E, f, C_Substitute)) boost_one(E, c->holder, NULL, c->key, f, S_EVA, -1);
  return KEEP;
}
NATIVE(BattleBondAfterFaint) {
  ps_mon *m = holder_mon(E, c);
  if (m->bond_triggered || !key_kind_is(c->effect, K_MOVE) || m->species != SP_greninjabond || m->hp <= 0 || m->transformed || side_of(E, !PLAYER(c->holder))->left <= 0) return KEEP;
  ps_boosts t = {.n = 3, .at = {{S_ATK, 1}, {S_SPA, 1}, {S_SPE, 1}}};
  boost_mon(E, c->holder, NULL, c->key, c->holder, &t);
  m->bond_triggered = 1;
  return KEEP;
}
NATIVE(AngerPointHit) {
  if (holder_mon(E, c)->hp > 0 && c->mv && c->mv->hit_crit) boost_one(E, c->holder, c->mv, c->key, c->holder, S_ATK, 12);
  return KEEP;
}
NATIVE(SoulHeartFaint) { boost_one(E, c->source, NULL, c->key, c->holder, S_SPA, 1); return KEEP; }
static int forewarn_power(const ps_mv *mv) {
  int bp = mv->ohko != OHKO_NO ? 150 : mv->power;
  if (mv->ix == MV_counter || mv->ix == MV_metalburst || mv->ix == MV_mirrorcoat) bp = 120;
  if (bp == 1) bp = 80;
  return bp == 0 && !mv->status ? 80 : bp;
}
/* the draw picks the move that the log names */
NATIVE(ForewarnStart) {
  int f, best = 1, count = 0;
  if (!live_foe(E, c->holder, &f)) return KEEP;
  const ps_mon *m = mon_of(E, f);
  for (int i = 0; i < m->n_moves; i++) {
    int bp = forewarn_power(&E->dx->moves[m->moves[i].move]);
    if (bp > best) { best = bp; count = 1; }
    else if (bp == best) count++;
  }
  if (count > 0) roll(E, 0, count);
  return KEEP;
}

/* ---- Abilities that guard */
NATIVE(FlowerVeilTryBoost) {
  if (r.tag != R_BOOSTS || c->source == c->target || !has_type(E, c->target, TY_Grass)) return KEEP;
  ps_boosts *t = r.p;
  int n = 0;
  for (int i = 0; i < t->n; i++) if (t->at[i].by >= 0) t->at[n++] = t->at[i];
  t->n = n;
  return KEEP;
}
NATIVE(FlowerVeilSetStatus) {
  bool veils = has_type(E, c->target, TY_Grass) && c->source >= 0 && c->source != c->target && c->effect != KEY_NONE && c->effect != KEY(K_VOLATILE, C_Yawn);
  return veils ? RNULL : KEEP;
}
NATIVE(FlowerVeilTryAddVolatile) { return r.tag == R_TEXT && r.i == SYM_yawn && has_type(E, c->target, TY_Grass) ? STOP : KEEP; }
NATIVE(ShedSkinResidual) {
  const ps_mon *m = holder_mon(E, c);
  if (m->hp > 0 && m->status != ST_NONE && random_chance(E, 33, 100)) cure_status(E, c->holder);
  return KEEP;
}
NATIVE(StickyHoldTakeItem) {
  const ps_mon *m = holder_mon(E, c);
  bool knock = E->b->active_move.present && E->b->active_move.move == MV_knockoff;
  return m->hp > 0 && m->item != IT_stickybarb && (c->source != c->holder || knock) ? STOP : KEEP;
}

/* ---- Slow Start, Truant */
NATIVE(SlowStartStart) { set_own_a(E, c, 5); return KEEP; }
NATIVE(SlowStartResidual) {
  int left = own_a(E, c, -1);
  if (holder_mon(E, c)->active_turns > 0 && left > 0) set_own_a(E, c, left - 1);
  return KEEP;
}
NATIVE(SlowStartModify) { return chain_if(c, own_a(E, c, -1) > 0, 1, 2); }
NATIVE(TruantStart) {
  const ps_mon *m = holder_mon(E, c);
  int turns = m->active_turns, moved = m->move_this_turn;
  remove_volatile_end(E, c->holder, C_Truant);
  if (turns > 0 && (moved != MR_UNDEFINED || !will_move(E, c->holder))) add_volatile(E, c->holder, C_Truant, -1, NULL, c->key);
  return KEEP;
}
NATIVE(TruantBeforeMove) {
  if (remove_volatile_end(E, c->holder, C_Truant)) return STOP;
  add_volatile(E, c->holder, C_Truant, -1, NULL, c->key);
  return KEEP;
}

/* ---- Formes */
static void change_forme(ps_env *E, const ps_ctx *c, int species, bool permanent) { forme_change(E, c->holder, species, c->key, permanent); }
static void change_forme_by_move(ps_env *E, int a, int species) { forme_change(E, a, species, MOVE_CAUSE, false); } /* 'changeFormeByMove' */
NATIVE(GulpMissileTryPrimaryHit) {
  const ps_mon *m = holder_mon(E, c);
  if (move_is(c->mv, MV_surf) && has_ability(E, c->holder, AB_gulpmissile) && m->species == SP_cramorant)
    change_forme_by_move(E, c->holder, m->hp * 2 <= m->max_hp ? SP_cramorantgorging : SP_cramorantgulping);
  return KEEP;
}
NATIVE(GulpMissileDamagingHit) {
  int src = c->source, species = holder_mon(E, c)->species;
  if (src < 0) return KEEP;
  const ps_mon *s = mon_of(E, src);
  if (s->hp <= 0 || !s->active || is_semi_invulnerable(E, c->holder) || (species != SP_cramorantgulping && species != SP_cramorantgorging)) return KEEP;
  damage_mon(E, src, c->holder, NULL, c->key, max_i(1, s->max_hp / 4));
  if (species == SP_cramorantgulping) boost_one(E, c->holder, NULL, c->key, src, S_DEF, -1);
  else try_set_status(E, src, SID_PAR, c->holder, MOVE_CAUSE);
  change_forme_by_move(E, c->holder, SP_cramorant);
  return KEEP;
}
NATIVE(HungerSwitchResidual) {
  const ps_mon *m = holder_mon(E, c);
  if (base_species_of(E, m->species) == SP_morpeko && !m->terastallized) change_forme(E, c, m->species == SP_morpeko ? SP_morpekohangry : SP_morpeko, false);
  return KEEP;
}
static void shields_down(ps_env *E, const ps_ctx *c) { /* 'shieldsDown' */
  const ps_mon *m = holder_mon(E, c);
  if (base_species_of(E, m->base_species) != SP_minior || m->transformed) return;
  if (m->hp * 2 > m->max_hp) { if (m->species != SP_miniormeteor) change_forme(E, c, SP_miniormeteor, false); }
  else if (m->species == SP_miniormeteor) forme_change(E, c->holder, m->base_species, c->key, false);
}
NATIVE(ShieldsDownStart) { shields_down(E, c); return KEEP; }
NATIVE(ShieldsDownResidual) { if (holder_mon(E, c)->hp > 0) shields_down(E, c); return KEEP; }
static bool meteor(ps_env *E, const ps_ctx *c) { const ps_mon *m = holder_mon(E, c); return m->species == SP_miniormeteor && !m->transformed; }
NATIVE(ShieldsDownSetStatus) { return meteor(E, c) ? STOP : KEEP; }
NATIVE(ShieldsDownTryAddVolatile) { return meteor(E, c) && r.tag == R_TEXT && r.i == SYM_yawn ? STOP : KEEP; }

static void ice_face_restore(ps_env *E, const ps_ctx *c) {
  if (hail_or_snow(E) && holder_mon(E, c)->species == SP_eiscuenoice) {
    set_own_a(E, c, 0);
    change_forme(E, c, SP_eiscue, true);
  }
}
NATIVE(IceFaceStart) { ice_face_restore(E, c); return KEEP; }
NATIVE(IceFaceDamage) {
  /* the confusion self-hit's pseudo-move has no id (-1) */
  if (!key_kind_is(c->effect, K_MOVE) || !c->mv || !c->mv->physical || c->mv->ix < 0 || holder_mon(E, c)->species != SP_eiscue) return KEEP;
  set_own_a(E, c, 1);
  return RINT(0);
}
NATIVE(IceFaceCriticalHit) { return c->mv && ice_face_guards(E, c->holder, c->mv) ? STOP : KEEP; }
NATIVE(IceFaceUpdate) {
  if (holder_mon(E, c)->species == SP_eiscue && own_a(E, c, -1) == 1) change_forme(E, c, SP_eiscuenoice, true);
  return KEEP;
}
NATIVE(IceFaceWeatherChange) {
  if (by_ability(c, AB_airlock) || by_ability(c, AB_cloudnine)) return KEEP;
  if (holder_mon(E, c)->hp > 0) ice_face_restore(E, c);
  return KEEP;
}
NATIVE(TeraShiftSwitchIn) {
  const ps_mon *m = holder_mon(E, c);
  if (base_species_of(E, m->base_species) == SP_terapagos && m->species != SP_terapagosterastal) change_forme(E, c, SP_terapagosterastal, true);
  return KEEP;
}
NATIVE(TeraformZeroAfterTerastallization) {
  if (holder_mon(E, c)->base_species == SP_terapagosstellar && (E->b->weather >= 0 || E->b->terrain >= 0)) {
    clear_weather(E);
    clear_terrain(E);
  }
  return KEEP;
}
NATIVE(ZeroToHeroSwitchOut) {
  ps_mon *m = holder_mon(E, c);
  if (base_species_of(E, m->base_species) == SP_palafin && m->species != SP_palafinhero) {
    change_forme(E, c, SP_palafinhero, true);
    m->forme_flags &= (uint16_t)~FORME_HERO_SHOWN;
  }
  return KEEP;
}
NATIVE(ZeroToHeroSwitchIn) {
  ps_mon *m = holder_mon(E, c);
  if (base_species_of(E, m->base_species) == SP_palafin && m->species == SP_palafinhero) m->forme_flags |= FORME_HERO_SHOWN;
  return KEEP;
}

/* ---- Weather, items off, wind */
static ps_relay suppress_weather_change(ps_env *E, const ps_ctx *c, int off) {
  holder_mon(E, c)->ability_state.a = off;
  each_event_fx(E, c->key, EV_WeatherChange);
  return KEEP;
}
NATIVE(WeatherSuppressSwitchIn) { return suppress_weather_change(E, c, 0); }
NATIVE(WeatherSuppressStart) { return suppress_weather_change(E, c, 0); }
NATIVE(WeatherSuppressEnd) { return suppress_weather_change(E, c, 1); }
NATIVE(KlutzStart) {
  int item = holder_mon(E, c)->item;
  if (item >= 0) single_event(E, EV_End, KEY(K_ITEM, item), c->holder, -1, NULL, RNONE);
  return KEEP;
}
NATIVE(DrySkinWeather) {
  int cur = E->b->weather, eighth = max_i(1, holder_mon(E, c)->max_hp / 8);
  if (cur < 0 || effective_weather_of(E, c->holder) != cur) return KEEP;
  if (cur == FC_raindance || cur == FC_primordialsea) battle_heal(E, c->holder, -1, NULL, c->key, eighth);
  else if (cur == FC_sunnyday || cur == FC_desolateland) damage_mon(E, c->holder, c->holder, NULL, c->key, eighth);
  return KEEP;
}
static bool wind_move(const ps_ctx *c) { return c->mv && (c->mv->flags >> MF_Wind & 1); }
static bool tailwind_start(const ps_ctx *c) { return c->effect == KEY(K_SIDE, FC_tailwind); }
static void charge(ps_env *E, const ps_ctx *c) { add_volatile(E, c->holder, C_Charge, c->source, NULL, c->key); }
NATIVE(WindPowerDamagingHit) { if (wind_move(c)) charge(E, c); return KEEP; }
NATIVE(WindPowerSideStart) { if (tailwind_start(c)) charge(E, c); return KEEP; }
static void wind_boost(ps_env *E, const ps_ctx *c) { boost_one(E, c->holder, NULL, c->key, c->holder, S_ATK, 1); }
NATIVE(WindRiderStart) {
  if (owner_state(E, OWN_SIDE(PLAYER(c->holder)), KEY(K_SIDE, FC_tailwind))) wind_boost(E, c);
  return KEEP;
}
NATIVE(WindRiderTryHit) {
  if (c->source < 0 || c->source == c->holder || !wind_move(c)) return KEEP;
  wind_boost(E, c);
  return STOP;
}
NATIVE(WindRiderSideStart) { if (tailwind_start(c)) wind_boost(E, c); return KEEP; }

/* ---- Trace, Lingering Aroma */
NATIVE(TraceStart) {
  int f;
  bool none = live_foe(E, c->holder, &f) && mon_of(E, f)->ability == AB_noability;
  bool seek = !none && !has_item(E, c->holder, IT_abilityshield);
  set_own_a(E, c, seek);
  if (seek) single_event(E, EV_Update, c->key, c->owner, -1, NULL, RNONE);
  return KEEP;
}
NATIVE(TraceUpdate) {
  int f;
  if (own_a(E, c, 0) != 1 || !live_foe(E, c->holder, &f)) return KEEP;
  int ability = mon_of(E, f)->ability;
  if ((ability_effect(E->dx, ability)->flags >> CF_notrace & 1) || ability == AB_noability) return KEEP;
  roll(E, 0, 1);
  set_ability_r(E, c->holder, ability, f, c->key, false, false);
  return KEEP;
}
NATIVE(LingeringAromaDamagingHit) {
  if (!c->mv || c->source < 0) return KEEP;
  int sa = mon_of(E, c->source)->ability;
  if (ability_effect(E->dx, sa)->cant_suppress || sa == AB_lingeringaroma) return KEEP;
  if (check_contact(E, c->mv, c->source)) set_ability_r(E, c->source, AB_lingeringaroma, c->holder, c->key, false, false);
  return KEEP;
}
