/* What a move does at its own call sites: the callbacks of Engine.Dispatch that the turn asks for by name instead of sending an event round.
 * A callback the move lacks is N_ id -1, which every switch leaves to its default. Values that the Haskell reads from an older battle are copied first. */
#include "ps_internal.h"

static const int16_t hazards[4] = {FC_spikes, FC_toxicspikes, FC_stealthrock, FC_stickyweb};

bool weather_is(ps_env *E, int a, int fc1, int fc2) {
  int w = effective_weather_of(E, a);
  return w >= 0 && (w == fc1 || w == fc2);
}
#define SUN(a) weather_is(E, (a), FC_sunnyday, FC_desolateland)
#define RAIN(a) weather_is(E, (a), FC_raindance, FC_primordialsea)
static inline bool terrain_is(ps_env *E, int fc) { return effective_terrain(E) == fc; }
static inline bool move_flag(const ps_mv *mv, int f) { return mv->flags >> f & 1; }
static inline const ps_mv *move_data(ps_env *E, int ix) { return &E->dx->moves[ix]; }

/* ---- Types */
bool is_arceus_like(ps_env *E, int species) { /* 'isArceusLike' */
  int base = E->dx->species[species].base_species;
  return base == SP_arceus || base == SP_silvally;
}
void types_no_added(ps_env *E, int a, int8_t out[2]) { /* 'typesNoAdded' */
  const ps_mon *m = mon_of(E, a);
  if (m->terastallized && m->tera_type != TY_Stellar) { out[0] = m->tera_type; out[1] = TY_NONE; return; }
  mon_types_stored(E, a, out);
}
bool set_type_of(ps_env *E, int a, int t1, int t2) { /* 'setTypeOf' */
  ps_mon *m = mon_of(E, a);
  if (t1 == TY_Stellar || t2 == TY_Stellar || is_arceus_like(E, m->species) || m->terastallized) return false;
  m->hidden &= ~(uint32_t)RQ_TYPE_UNKNOWN;
  m->apparent_type = -1;
  m->type1 = (int8_t)t1;
  m->type2 = (int8_t)t2;
  m->added_type = TY_NONE;
  return true;
}
void apparent_type_lines(ps_env *E, int a) { /* 'apparentTypeLines' */
  const ps_mon *m = mon_of(E, a);
  if (m->terastallized) return;
  int at = m->illusion >= 0 ? ACTOR(PLAYER(a), m->illusion) : a;
  ps_mon *seen = mon_of(E, at);
  int8_t t[2];
  types_no_added(E, at, t);
  int real = apparent_code(t[0], t[1]), apparent = seen->apparent_type >= 0 ? seen->apparent_type : apparent_code(seen->type1, seen->type2);
  if (real != apparent) seen->apparent_type = (int16_t)real;
}

/* ---- Who hit whom */
const ps_attacker *last_damaged_by(ps_env *E, int a) { /* 'lastDamagedBy' */
  const ps_side *s = side_of(E, PLAYER(a));
  if (s->att_owner == (a & 7)) for (int i = s->n_attackers - 1; i >= 0; i--) if (s->attackers[i].numeric) return &s->attackers[i];
  return NULL;
}
void add_attacker(ps_env *E, int a, const ps_attacker *at) {
  ps_side *s = side_of(E, PLAYER(a));
  if (s->att_owner != (a & 7)) {
    if (s->n_attackers) PS_BUG(E); /* a Pokemon that leaves forgets who hit it */
    s->att_owner = (int8_t)(a & 7);
  }
  PS_LIMIT(E, s->n_attackers < PS_MAX_ATTACKERS);
  s->attackers[s->n_attackers++] = *at;
  s->n_forgotten = s->forgotten_before = 0; /* overwritten */
}

/* ---- Base power and fixed damage */
static int stat_spe(ps_env *E, int a) { /* 'getStatSpe' */
  const ps_mon *m = mon_of(E, a);
  int v = boosted_stat(m->stats[S_SPE], modify_boost(E, a, S_SPE, m->boosts[S_SPE]));
  ps_relay r = run_event(E, EV_ModifySpe, a, -1, NULL, RINT(v));
  return min_i(10000, r.tag == R_INT ? r.i : v);
}
static int hp_ratio_power(int n, const ps_mon *t) {
  int v = (int)(((int64_t)n * (100 * ((int64_t)t->hp * 4096 / t->max_hp)) + 2047) / 4096 / 100);
  return max_i(1, v);
}
static int flail_power(const ps_mon *u) {
  int ratio = max_i(1, u->hp * 48 / u->max_hp);
  return ratio < 2 ? 200 : ratio < 5 ? 150 : ratio < 10 ? 100 : ratio < 17 ? 80 : ratio < 33 ? 40 : 20;
}
int base_power_callback(ps_env *E, int user, int target, ps_mv *mv) { /* 'basePowerCallback' */
  const ps_mon *u = mon_of(E, user), *t = mon_of(E, target);
  int power = mv->power;
  switch (move_native(E, mv, EV_BasePowerCallback)) {
    case N_ElectroBallPower: {
      static const uint8_t by[5] = {40, 60, 80, 120, 150};
      int su = stat_spe(E, user), st = stat_spe(E, target);
      return by[min_i(st == 0 ? 0 : su / st, 4)];
    }
    case N_BeatUpPower: {
      if (!mv->n_allies) return power;
      int sp = side_of(E, PLAYER(user))->spreads[mv->allies[0]].species;
      memmove(mv->allies, mv->allies + 1, PS_TEAM - 1);
      mv->n_allies--;
      return 5 + E->dx->species[sp].base[1] / 10;
    }
    case N_WeightPower: {
      int w = get_weight(E, target);
      return w >= 2000 ? 120 : w >= 1000 ? 100 : w >= 500 ? 80 : w >= 250 ? 60 : w >= 100 ? 40 : 20;
    }
    case N_HeavySlamPower: {
      int tw = get_weight(E, target), uw = get_weight(E, user);
      return uw >= tw * 5 ? 120 : uw >= tw * 4 ? 100 : uw >= tw * 3 ? 80 : uw >= tw * 2 ? 60 : 40;
    }
    case N_FuryCutterPower: {
      if (!has_vol(E, user, C_FuryCutter) || mv->hit == 1) add_volatile(E, user, C_FuryCutter, -1, NULL, KEY_NONE);
      const ps_effect_state *st = vol_state(E, user, C_FuryCutter);
      return max_i(1, min_i(160, power * (st ? st->a : 1)));
    }
    case N_EchoedVoicePower: {
      const ps_effect_state *st = owner_state(E, OWN_FIELD, KEY(K_PSEUDO, FC_echoedvoice));
      return st ? power * st->b : power;
    }
    case N_RolloutPower: {
      ps_effect_state *st = vol_state(E, user, C_Rollout);
      int bp = st && st->a > 0 ? power * (1 << st->b) : power;
      if (st && u->status != ST_SLP) {
        st->a++;
        st->b++;
        if (st->a < 5) st->duration = 2;
      }
      return has_vol(E, user, C_DefenseCurl) ? bp * 2 : bp;
    }
    case N_RoundPower: return mv->source_effect == MV_round ? power * 2 : power;
    case N_GyroBallPower: {
      int st = stat_spe(E, target), su = stat_spe(E, user);
      return su == 0 ? 1 : min_i(150, 25 * st / su + 1);
    }
    case N_RisingVoltagePower: return terrain_is(E, FC_electricterrain) && is_grounded(E, target) ? power * 2 : power;
    case N_HexPower: return t->status != ST_NONE || has_ability(E, target, AB_comatose) ? power * 2 : power;
    case N_AssurancePower: return t->hurt_this_turn > 0 ? power * 2 : power;
    case N_CrushGripPower: return hp_ratio_power(120, t);
    case N_HardPressPower: return hp_ratio_power(100, t);
    case N_FlailPower: case N_ReversalPower: return flail_power(u);
    case N_StoredPower: {
      int n = 0;
      for (int i = 0; i < 7; i++) n += max_i(0, u->boosts[i]);
      return power + 20 * n;
    }
    case N_AcrobaticsPower: return u->item < 0 ? power * 2 : power;
    case N_PaybackPower: return t->newly_switched || will_move(E, target) ? power : power * 2;
    case N_FailedMovePower: return u->move_last_turn == MR_FALSE ? power * 2 : power;
    case N_AvalanchePower: {
      const ps_side *s = side_of(E, PLAYER(user));
      if (s->att_owner == (user & 7))
        for (int i = 0; i < s->n_attackers; i++) {
          const ps_attacker *at = &s->attackers[i];
          if (at->source == target && at->numeric && at->damage > 0 && at->this_turn) return power * 2;
        }
      return power;
    }
    case N_EruptionPower: return power * u->hp / u->max_hp;
    case N_TripleAxelPower: return 20 * mv->hit;
    case N_RageFistPower: return min_i(350, 50 + 50 * u->times_attacked);
    case N_TeraBlastPower: return is_stellar(E, user) ? 100 : power;
    case N_TripleKickPower: return 10 * mv->hit;
    case N_LastRespectsPower: return 50 + 50 * side_of(E, PLAYER(user))->total_fainted;
    case N_SpitUpPower: {
      const ps_effect_state *st = vol_state(E, user, C_Stockpile);
      return st ? 100 * st->a : 0;
    }
    default: return power;
  }
}

static inline int counter_vol(const ps_mv *mv) { return mv->ix == MV_mirrorcoat ? C_MirrorCoat : C_Counter; }
int damage_callback(ps_env *E, int user, int target, const ps_mv *mv) { /* 'damageCallback' */
  switch (move_native(E, mv, EV_DamageCallback)) {
    case N_HalfHpDamage: return max_i(1, mon_of(E, target)->hp / 2);
    case N_CounterDamage: {
      const ps_effect_state *st = vol_state(E, user, counter_vol(mv));
      return !st ? 0 : st->a == 0 ? 1 : st->a;
    }
    case N_EndeavorDamage: return mon_of(E, target)->hp - mon_of(E, user)->hp;
    case N_ComeuppanceDamage: case N_MetalBurstDamage: {
      const ps_attacker *at = last_damaged_by(E, user);
      return !at ? 0 : at->damage == 0 ? 1 : 3 * at->damage / 2;
    }
    case N_FinalGambitDamage: {
      int hp = mon_of(E, user)->hp;
      faint_mon(E, user, -1, KEY_NONE);
      return hp;
    }
    default: return DEALT_NOTHING;
  }
}

/* ---- What a move changes about itself before it is used */
static bool physical_is_higher(const ps_mon *m) { return boosted_stat(m->stats[S_ATK], m->boosts[S_ATK]) > boosted_stat(m->stats[S_SPA], m->boosts[S_SPA]); }
static void set_on_hit(ps_env *E, ps_mv *mv, int xfx) { mv->on_hit = (uint16_t)(E->dx->fx_extra + xfx); mv->on_hit_n = 1; }
static void set_self(ps_env *E, ps_mv *mv, int xfx) { mv->self = (uint16_t)(E->dx->fx_extra + xfx); mv->self_n = 1; }
static int weather_ball_type(ps_env *E, int user) { /* the type under a weather that counts, TY_NONE without one */
  switch (effective_weather_of(E, user)) {
    case FC_sunnyday: case FC_desolateland: return TY_Fire;
    case FC_raindance: case FC_primordialsea: return TY_Water;
    case FC_sandstorm: return TY_Rock;
    case FC_hail: case FC_snowscape: return TY_Ice;
    default: return TY_NONE;
  }
}
void single_move_event(ps_env *E, int ev, int user, int target, ps_mv *mv) { /* 'singleMoveEvent' */
  int native = move_native(E, mv, ev);
  if (ps_likely(native < 0)) return;
  const ps_mon *u = mon_of(E, user);
  switch (native) {
    case N_RolloutModifyMove:
      if (!has_vol(E, user, C_Rollout) && u->status != ST_SLP) add_volatile(E, user, C_Rollout, target, mv, MOVE_CAUSE);
      break;
    case N_PresentModifyMove: {
      int r = roll(E, 0, 10);
      if (r < 2) { set_on_hit(E, mv, XFX_HEAL_QUARTER); mv->infiltrates = true; }
      else mv->power = r < 6 ? 40 : r < 9 ? 80 : 120;
      break;
    }
    case N_ShellSideArmModifyMove: {
      const ps_mon *t = mon_of(E, target);
      int level = 2 * u->level / 5 + 2;
      bool wonder = has_pseudo(E, FC_wonderroom);
      int def = boosted_stat(t->stats[S_DEF], t->boosts[wonder ? S_SPD : S_DEF]), spd = boosted_stat(t->stats[S_SPD], t->boosts[wonder ? S_DEF : S_SPD]);
      int physical = level * 90 * boosted_stat(u->stats[S_ATK], u->boosts[S_ATK]) / def / 50, special = level * 90 * boosted_stat(u->stats[S_SPA], u->boosts[S_SPA]) / spd / 50;
      if (physical > special || (physical == special && random_chance(E, 1, 2))) mv->physical = mv->contact = true;
      break;
    }
    case N_RainAccuracyModifyMove:
      if (RAIN(target)) mv->accuracy = -1;
      else if (SUN(target)) mv->accuracy = 50;
      break;
    case N_BlizzardModifyMove: if (hail_or_snow(E)) mv->accuracy = -1; break;
    case N_BleakwindModifyMove: if (RAIN(target)) mv->accuracy = -1; break;
    case N_BeatUpModifyMove: {
      const ps_side *s = side_of(E, PLAYER(user));
      mv->n_allies = 0;
      for (int i = 0; i < s->n_mons; i++) {
        int o = s->slots[i];
        if (o == (user & 7) || (!s->mons[o].fainted && s->mons[o].status == ST_NONE)) mv->allies[mv->n_allies++] = (int8_t)o;
      }
      mv->hits = (int8_t)mv->n_allies;
      break;
    }
    case N_WeatherBallType: { int ty = weather_ball_type(E, user); if (ty != TY_NONE) mv->type = (int8_t)ty; break; }
    case N_WeatherBallModifyMove: if (weather_ball_type(E, user) != TY_NONE) mv->power = (int16_t)(mv->power * 2); break;
    case N_TerrainPulseType:
      if (!is_grounded(E, user)) break;
      switch (E->b->terrain) {
        case FC_electricterrain: mv->type = TY_Electric; break;
        case FC_grassyterrain: mv->type = TY_Grass; break;
        case FC_mistyterrain: mv->type = TY_Fairy; break;
        case FC_psychicterrain: mv->type = TY_Psychic; break;
        default: break;
      }
      break;
    case N_TerrainPulseModifyMove: if (E->b->terrain >= 0 && is_grounded(E, user)) mv->power = (int16_t)(mv->power * 2); break;
    case N_CurseModifyMove: if (!has_type(E, user, TY_Ghost)) mv->target = T_SELF; break;
    case N_GrowthModifyMove: if (SUN(user)) set_on_hit(E, mv, XFX_GROWTH_SUN); break;
    case N_AuraWheelType: mv->type = u->species == SP_morpekohangry ? TY_Dark : TY_Electric; break;
    case N_JudgmentType:
      if (!ignoring_item(E, user) && u->item >= 0 && E->dx->plate_type[u->item] != TY_NONE) mv->type = E->dx->plate_type[u->item];
      break;
    case N_PhotonGeyserModifyMove: if (physical_is_higher(u)) mv->physical = true; break;
    case N_RevelationDanceType: {
      ps_types t = mon_types(E, user);
      mv->type = t.t[0] == TY_UNKNOWN && t.t[1] != TY_NONE ? t.t[1] : t.t[0];
      break;
    }
    case N_TeraBlastType: if (u->terastallized) mv->type = u->tera_type; break;
    case N_TeraBlastModifyMove:
      if (u->terastallized && physical_is_higher(u)) mv->physical = true;
      if (is_stellar(E, user)) set_self(E, mv, XFX_TERA_STELLAR);
      break;
    case N_TeraStarStormType:
      if (u->species != SP_terapagosstellar) break;
      if (u->terastallized && physical_is_higher(u)) mv->physical = true;
      mv->type = TY_Stellar;
      break;
    case N_IvyCudgelType:
      switch (u->species) {
        case SP_ogerponwellspring: case SP_ogerponwellspringtera: mv->type = TY_Water; break;
        case SP_ogerponhearthflame: case SP_ogerponhearthflametera: mv->type = TY_Fire; break;
        case SP_ogerponcornerstone: case SP_ogerponcornerstonetera: mv->type = TY_Rock; break;
        default: break;
      }
      break;
    case N_RagingBullType:
      switch (u->species) {
        case SP_taurospaldeacombat: mv->type = TY_Fighting; break;
        case SP_taurospaldeablaze: mv->type = TY_Fire; break;
        case SP_taurospaldeaaqua: mv->type = TY_Water; break;
        default: break;
      }
      break;
    default: break;
  }
}

/* ---- A hit's own effect */
static inline int hit_of(bool ok) { return ok ? HIT_OK : HIT_FAIL; }
static inline int attempt_hit(int r) { return r == AT_OK ? HIT_OK : r == AT_NULL ? HIT_NULL : HIT_FAIL; } /* 'attemptHit' */
static inline int called(int kind, int ix) { return kind | ix << 3; }
static inline bool curable(ps_env *E, int a) { const ps_mon *m = mon_of(E, a); return m->hp > 0 && m->status != ST_NONE; }

static bool eat_event(ps_env *E, int item, int owner, int eater, int source, const ps_mv *mv) { /* 'eatEvent' */
  const ps_handler *h = body_of(E->dx, item_effect(E->dx, item), PFX_Own, EV_Eat);
  return !h || truthy(single_body(E, EV_Eat, h, KEY(K_ITEM, item), owner, eater, source, mv, MOVE_CAUSE, RNONE));
}
void mental_herb_cure(ps_env *E, int a) { /* 'mentalHerbCure' */
  static const uint8_t cures[6] = {C_Attract, C_Taunt, C_Encore, C_Torment, C_Disable, C_HealBlock};
  int held = 0;
  for (int i = 0; i < 6; i++) held |= has_vol(E, a, cures[i]);
  if (held) for (int i = 0; i < 6; i++) remove_volatile_end(E, a, cures[i]);
}
static void fling_effect(ps_env *E, int item, int target) { /* 'flingEffect' */
  if (item == IT_mentalherb) mental_herb_cure(E, target);
  else if (item == IT_whiteherb) {
    ps_mon *t = mon_of(E, target);
    for (int i = 0; i < 7; i++) if (t->boosts[i] < 0) t->boosts[i] = 0;
  }
}
static bool two_boosts(ps_env *E, int user, const ps_mv *mv, int a, int s1, int n1, int s2, int n2) {
  ps_boosts t = {.n = 2, .at = {{(int8_t)s1, (int8_t)n1}, {(int8_t)s2, (int8_t)n2}}};
  return boost_mon(E, user, mv, MOVE_CAUSE, a, &t);
}
static int heal_result(ps_env *E, int user, int target, const ps_mv *mv, int amount) { return battle_heal(E, target, user, mv, MOVE_CAUSE, amount) ? HIT_OK : HIT_NOTFAIL; }
static int heal_stale(ps_env *E, int user, int target, const ps_mv *mv, int amount) {
  int r = heal_result(E, user, target, mv, amount);
  if (r == HIT_OK && PLAYER(target) != PLAYER(user)) mon_of(E, target)->staleness = STALE_EXTERNAL;
  return r;
}
static void swap_boost(ps_mon *x, ps_mon *y, int s) { int8_t t = x->boosts[s]; x->boosts[s] = y->boosts[s]; y->boosts[s] = t; }
/* 'copiedMove': the slot of Mimic or Sketch that takes the target's last move, -1 when it cannot */
static int copied_slot(ps_env *E, const ps_mon *u, int last, int self, int flag) {
  if (u->transformed || last < 0 || last == MV_struggle || move_flag(move_data(E, last), flag)) return -1;
  int at = -1;
  for (int i = u->n_moves - 1; i >= 0; i--) {
    if (u->moves[i].move == last) return -1;
    if (u->moves[i].move == self) at = i;
  }
  return at;
}
static int type_set(ps_env *E, int target, int ty) { /* Soak, Magic Powder */
  ps_types t = mon_types(E, target);
  if (t.t[0] == ty && t.t[1] == TY_NONE && t.t[2] == TY_NONE) return HIT_FAIL;
  return hit_of(set_type_of(E, target, ty, TY_NONE));
}

int move_own_hit(ps_env *E, int user, int target, ps_mv *mv) { /* 'moveOwnHit' */
  if (ps_unlikely(mv->flung_item >= 0)) {
    int ix = mv->flung_item;
    const ps_effect *cn = item_effect(E->dx, ix);
    if (cn->fling_power >= 0 && cn->fling_effect) { fling_effect(E, ix, target); return HIT_OK; }
    if (eat_event(E, ix, user, target, user, mv)) {
      run_event_eff(E, MOVE_CAUSE, EV_EatItem, target, user, mv, RTEXT(cn->sym));
      if (ix == IT_leppaberry) mon_of(E, target)->staleness = STALE_EXTERNAL;
    }
    if (item_has_on_eat(E, ix)) mon_of(E, target)->ate_berry = 1;
    return HIT_OK;
  }
  int native = move_native(E, mv, EV_Hit);
  if (native < 0) return HIT_OK;
  ps_battle *b = E->b;
  ps_mon *u = mon_of(E, user), *t = mon_of(E, target);
  const int max_hp = t->max_hp;
  switch (native) {
    case N_ShellSideArmHint: return HIT_OK;
    case N_PartingShotHit:
      if (!two_boosts(E, user, mv, target, S_ATK, -1, S_SPA, -1) && !has_ability(E, target, AB_mirrorarmor)) mv->self_switch = false;
      return HIT_OK;
    case N_SubstituteHit: direct_damage(E, target, user, MOVE_CAUSE, max_i(1, max_hp / 4)); return HIT_OK;
    case N_StuffCheeksHit:
      if (!boost_one(E, user, mv, MOVE_CAUSE, target, S_DEF, 2)) return HIT_FAIL;
      eat_item(E, target, true, user, MOVE_CAUSE);
      return HIT_OK;
    case N_IncinerateHit:
      if (is_berry_item(E, t->item) || t->item == IT_normalgem) take_item(E, target, user);
      return HIT_OK;
    case N_CurseHit: direct_damage(E, user, user, MOVE_CAUSE, max_i(1, u->max_hp / 2)); return HIT_OK;
    case N_LockOnHit: {
      add_volatile(E, user, C_LockOn, target, mv, MOVE_CAUSE);
      ps_effect_state *st = vol_state(E, user, C_LockOn);
      if (st) st->a = target;
      return HIT_OK;
    }
    case N_AllySwitchHit: return HIT_NOTFAIL;
    case N_JawLockHit:
      if (has_type(E, user, TY_Ghost) || has_type(E, target, TY_Ghost) || has_vol(E, user, C_Trapped) || has_vol(E, target, C_Trapped)) return HIT_FAIL;
      add_volatile_linked(E, user, C_Trapped, target, mv, C_Trapper);
      add_volatile_linked(E, target, C_Trapped, user, mv, C_Trapper);
      return HIT_OK;
    case N_CorrosiveGasHit: take_item(E, target, user); return HIT_OK;
    case N_BatonPassHit: return hit_of(can_switch(b, PLAYER(user)) > 0);
    case N_ShedTailHit: direct_damage(E, target, user, MOVE_CAUSE, max_i(1, (max_hp + 1) / 2)); return HIT_OK;
    case N_MetronomeHit: return E->dx->n_metronome ? called(HIT_CALL, E->dx->metronome[roll(E, 0, E->dx->n_metronome)]) : HIT_FAIL;
    /* 'moveOwnHitResult' */
    case N_WeatherHeal: {
      int w = effective_weather_of(E, target), factor = 2048;
      if (w >= 0) {
        if (w == FC_sunnyday || w == FC_desolateland) factor = 2732;
        else if (w == FC_raindance || w == FC_primordialsea || w == FC_sandstorm || w == FC_hail || w == FC_snowscape) factor = 1024;
      }
      return heal_result(E, user, target, mv, modify(max_hp, factor));
    }
    case N_ShoreUpHeal: return heal_result(E, user, target, mv, modify(max_hp, effective_weather(E) == FC_sandstorm ? 2732 : 2048));
    case N_BellyDrumHit:
      if (2 * t->hp <= max_hp || t->boosts[S_ATK] >= 6 || max_hp == 1) return HIT_FAIL;
      direct_damage(E, target, user, MOVE_CAUSE, max_i(1, max_hp / 2));
      boost_one(E, user, mv, MOVE_CAUSE, target, S_ATK, 12);
      return HIT_OK;
    case N_TakeHeartHit: {
      bool raised = two_boosts(E, user, mv, target, S_SPA, 1, S_SPD, 1), cured = curable(E, target);
      if (cured) cure_status(E, target);
      return hit_of(cured || raised);
    }
    case N_ClangorousHit: direct_damage(E, target, user, MOVE_CAUSE, max_i(1, max_hp * 33 / 100)); return HIT_OK;
    case N_HealCureStatus: {
      bool healed = battle_heal(E, target, user, mv, MOVE_CAUSE, modify(max_hp, 1024)), cured = curable(E, target);
      if (cured) cure_status(E, target);
      return hit_of(healed || cured);
    }
    case N_StrengthSapHit: {
      if (t->boosts[S_ATK] == -6) return HIT_FAIL;
      int atk = boosted_stat(t->stats[S_ATK], t->boosts[S_ATK]);
      bool boosted = boost_one(E, user, mv, MOVE_CAUSE, target, S_ATK, -1);
      return hit_of(battle_heal(E, user, target, mv, MOVE_CAUSE, atk) || boosted);
    }
    case N_PainSplitHit: {
      int avg = max_i(1, (t->hp + u->hp) / 2);
      if (u->hp > 0) u->hp = (int16_t)min_i(u->max_hp, avg);
      if (t->hp > 0) t->hp = (int16_t)min_i(t->max_hp, avg);
      return HIT_OK;
    }
    case N_DefogHit: {
      static const int16_t screens[5] = {FC_reflect, FC_lightscreen, FC_auroraveil, FC_safeguard, FC_mist};
      bool any = false;
      if (!has_vol(E, target, C_Substitute) || mv->infiltrates) any = boost_one(E, user, mv, MOVE_CAUSE, target, S_EVA, -1);
      for (int i = 0; i < 5; i++) remove_side_condition(E, PLAYER(target), screens[i]);
      for (int i = 0; i < 4; i++) any |= remove_side_condition(E, PLAYER(target), hazards[i]);
      for (int i = 0; i < 4; i++) any |= remove_side_condition(E, PLAYER(user), hazards[i]);
      clear_terrain(E);
      return hit_of(any);
    }
    case N_TidyUpHit: {
      int at[2], n = get_all_active(E, false, at), up = PLAYER(target);
      bool any = false, sub[2] = {false, false};
      for (int i = 0; i < n; i++) any |= sub[i] = has_vol(E, at[i], C_Substitute);
      for (int i = 0; i < n; i++) if (sub[i]) remove_volatile_end(E, at[i], C_Substitute);
      for (int i = 0; i < 4; i++) any |= remove_side_condition(E, up, hazards[i]);
      for (int i = 0; i < 4; i++) any |= remove_side_condition(E, !up, hazards[i]);
      return hit_of(two_boosts(E, user, mv, target, S_ATK, 1, S_SPE, 1) || any);
    }
    case N_TrickHit: {
      int yours = take_item(E, target, user), mine = take_item(E, user, -1);
      bool ok = yours != TOOK_REFUSED && mine != TOOK_REFUSED && (yours != TOOK_NONE || mine != TOOK_NONE);
      ok = ok && (mine < 0 || item_take_event(E, user, target, user, mine, mv));
      ok = ok && (yours < 0 || item_take_event(E, target, user, target, yours, mv));
      if (!ok) {
        restore_item(E, target, yours);
        restore_item(E, user, mine);
        return HIT_FAIL;
      }
      if (mine >= 0) set_item(E, target, mine);
      if (yours >= 0) set_item(E, user, yours);
      return HIT_OK;
    }
    case N_ClearSmogHit: memset(t->boosts, 0, sizeof t->boosts); return HIT_OK;
    case N_StallHit: add_volatile(E, target, C_Stall, -1, NULL, KEY_NONE); return HIT_OK;
    case N_RestHit: {
      int r = set_status_r(E, target, SID_SLP, user, MOVE_CAUSE, mv, false);
      if (r != AT_OK) return r == AT_NULL ? HIT_NULL : HIT_FAIL;
      t->status_state.a = t->status_state.b = 3;
      battle_heal(E, target, user, mv, MOVE_CAUSE, max_hp);
      return HIT_OK;
    }
    case N_SleepTalkHit: {
      int moves[PS_MOVES], n = 0;
      for (int i = 0; i < u->n_moves; i++) {
        const ps_mv *md = move_data(E, u->moves[i].move);
        if (!md->no_sleep_talk && !md->charge) moves[n++] = u->moves[i].move;
      }
      return n ? called(HIT_CALL, moves[roll(E, 0, n)]) : HIT_FAIL;
    }
    case N_CopycatHit:
      if (b->last_move < 0) return HIT_OK;
      if (b->last_move == MV_struggle || move_flag(move_data(E, b->last_move), MF_FailCopycat)) return HIT_FAIL;
      return called(HIT_CALL, b->last_move);
    case N_TransformHit: return hit_of(transform_into(E, user, target, KEY_NONE));
    case N_InstructHit: {
      int last = t->last_move;
      if (last < 0) return HIT_FAIL;
      const ps_mv *md = move_data(E, last);
      if (last == MV_struggle || md->charge || move_flag(md, MF_FailInstruct) || move_flag(md, MF_Recharge) || has_vol(E, target, C_BeakBlast) || has_vol(E, target, C_FocusPunch)) return HIT_FAIL;
      for (int i = 0; i < t->n_moves; i++) if (t->moves[i].move == last) { if (t->moves[i].pp == 0) return HIT_FAIL; break; }
      return called(HIT_INSTRUCT, last);
    }
    case N_HealBellHit: {
      int up = PLAYER(target), n = 0;
      const ps_side *s = side_of(E, up);
      bool cure[PS_TEAM];
      for (int i = 0; i < s->n_mons; i++) {
        int ally = ACTOR(up, s->slots[i]);
        bool skip = ally != user && !suppressing_ability(E, ally) && (has_ability(E, ally, AB_soundproof) || has_ability(E, ally, AB_goodasgold));
        n += cure[i] = !skip && curable(E, ally);
      }
      for (int i = 0; i < s->n_mons; i++) if (cure[i]) cure_status(E, ACTOR(up, s->slots[i]));
      return hit_of(n > 0);
    }
    case N_SkillSwapHit: return attempt_hit(skill_swap_r(E, user, target));
    case N_MeanLookHit: return hit_of(add_volatile_linked(E, target, C_Trapped, user, mv, C_Trapper));
    case N_WorrySeedHit: {
      int r = set_ability_r(E, target, AB_insomnia, -1, MOVE_CAUSE, false, false);
      if (r == AT_OK && t->status == ST_SLP) cure_status(E, target);
      return attempt_hit(r);
    }
    case N_BugBiteHit: {
      int ix = t->item;
      if (u->hp > 0 && is_berry_item(E, ix) && take_item(E, target, user) >= 0) {
        if (eat_event(E, ix, target, user, user, mv)) {
          run_event_eff(E, MOVE_CAUSE, EV_EatItem, user, user, mv, RTEXT(item_sym(E->dx, ix)));
          if (ix == IT_leppaberry) t->staleness = STALE_EXTERNAL;
        }
        if (item_has_on_eat(E, ix)) u->ate_berry = 1;
      }
      return HIT_OK;
    }
    case N_AfterYouHit: case N_QuashHit: return HIT_FAIL;
    case N_FilletAwayHit: direct_damage(E, target, user, MOVE_CAUSE, max_i(1, max_hp / 2)); return HIT_OK;
    case N_FloralHealingHit: return heal_stale(E, user, target, mv, terrain_is(E, FC_grassyterrain) ? modify(max_hp, 2732) : (max_hp + 1) / 2);
    case N_HealPulseHit: return heal_stale(E, user, target, mv, has_ability(E, user, AB_megalauncher) ? modify(max_hp, 3072) : (max_hp + 1) / 2);
    case N_RecycleHit: {
      int ix = t->last_item;
      if (t->item >= 0 || ix < 0) return HIT_FAIL;
      t->last_item = -1;
      set_item(E, target, ix);
      return HIT_OK;
    }
    case N_PowerSwapHit: swap_boost(u, t, S_ATK); swap_boost(u, t, S_SPA); return HIT_OK;
    case N_PsychUpHit: {
      bool focus = has_vol(E, target, C_FocusEnergy);
      memcpy(u->boosts, t->boosts, sizeof u->boosts);
      remove_volatile_end(E, user, C_FocusEnergy);
      if (focus) add_volatile(E, user, C_FocusEnergy, -1, mv, MOVE_CAUSE);
      return HIT_OK;
    }
    case N_SpiteHit:
      if (t->last_move < 0) return HIT_FAIL;
      for (int i = 0; i < t->n_moves; i++)
        if (t->moves[i].move == t->last_move) {
          int pp = t->moves[i].pp;
          t->moves[i].used = 1;
          t->moves[i].pp = (uint8_t)max_i(0, pp - 4);
          return hit_of(pp != 0);
        }
      return HIT_FAIL;
    case N_SwallowHit: {
      const ps_effect_state *st = vol_state(E, target, C_Stockpile);
      int layers = st ? st->a : 1;
      bool healed = battle_heal(E, target, user, mv, MOVE_CAUSE, modify(max_hp, layers == 1 ? 1024 : layers == 2 ? 2048 : 4096));
      remove_volatile_end(E, target, C_Stockpile);
      return healed ? HIT_OK : HIT_NOTFAIL;
    }
    case N_TopsyTurvyHit: {
      bool any = false;
      for (int i = 0; i < 7; i++) { any |= t->boosts[i] != 0; t->boosts[i] = (int8_t)-t->boosts[i]; }
      return hit_of(any);
    }
    case N_SteelRollerHit: clear_terrain(E); return HIT_OK;
    /* 'moveOwnHit10h' */
    case N_AcupressureHit: {
      int stats[7], n = 0;
      for (int i = 0; i < 7; i++) if (t->boosts[i] < 6) stats[n++] = i;
      if (!n) return HIT_FAIL;
      boost_one(E, user, mv, MOVE_CAUSE, target, stats[roll(E, 0, n)], 2);
      return HIT_OK;
    }
    case N_ConversionHit: {
      if (!t->n_moves) return HIT_FAIL;
      int ty = move_data(E, t->moves[0].move)->type;
      ps_types k = mon_types(E, target);
      if (ty == k.t[0] || ty == k.t[1] || ty == k.t[2]) return HIT_FAIL;
      return hit_of(set_type_of(E, target, ty, TY_NONE));
    }
    case N_Conversion2Hit: {
      if (t->last_move_used < 0) return HIT_FAIL;
      int attack = t->last_move_used_type, possible[TY_COUNT], n = 0;
      ps_types k = mon_types(E, user);
      if (attack >= 0)
        for (int i = 0; i < TY_COUNT; i++)
          if (i != k.t[0] && i != k.t[1] && i != k.t[2] && (slot_effect(E, i, attack) == 2 || slot_effect(E, i, attack) == 3)) possible[n++] = i;
      if (!n) return HIT_FAIL;
      return hit_of(set_type_of(E, user, possible[roll(E, 0, n)], TY_NONE));
    }
    case N_ForestsCurseHit:
      if (has_type(E, target, TY_Grass) || t->terastallized) return HIT_FAIL;
      t->added_type = TY_Grass;
      return HIT_OK;
    case N_MagicPowderHit: return type_set(E, target, TY_Psychic);
    case N_SoakHit: return type_set(E, target, TY_Water);
    case N_DoodleHit:
      if (ability_effect(E->dx, t->ability)->flags >> CF_failroleplay & 1) return HIT_NOTFAIL;
      if (u->hp <= 0 || u->ability == t->ability || ability_effect(E->dx, u->ability)->cant_suppress) return HIT_NOTFAIL;
      return set_ability_r(E, user, t->ability, -1, MOVE_CAUSE, false, false) == AT_OK ? HIT_OK : HIT_NOTFAIL;
    case N_EntrainmentHit: {
      int r = set_ability_r(E, target, u->ability, user, MOVE_CAUSE, false, false);
      if (r == AT_OK && PLAYER(user) != PLAYER(target)) t->volatile_staleness = 1;
      return attempt_hit(r);
    }
    case N_RolePlayHit: return attempt_hit(set_ability_r(E, user, t->ability, target, MOVE_CAUSE, false, false));
    case N_SimpleBeamHit: return attempt_hit(set_ability_r(E, target, AB_simple, -1, MOVE_CAUSE, false, false));
    case N_GuardSplitHit:
      t->stats[S_DEF] = u->stats[S_DEF] = (uint16_t)((t->stats[S_DEF] + u->stats[S_DEF]) / 2);
      t->stats[S_SPD] = u->stats[S_SPD] = (uint16_t)((t->stats[S_SPD] + u->stats[S_SPD]) / 2);
      return HIT_OK;
    case N_PowerSplitHit:
      t->stats[S_ATK] = u->stats[S_ATK] = (uint16_t)((t->stats[S_ATK] + u->stats[S_ATK]) / 2);
      t->stats[S_SPA] = u->stats[S_SPA] = (uint16_t)((t->stats[S_SPA] + u->stats[S_SPA]) / 2);
      return HIT_OK;
    case N_SpeedSwapHit: { uint16_t s = t->stats[S_SPE]; t->stats[S_SPE] = u->stats[S_SPE]; u->stats[S_SPE] = s; return HIT_OK; }
    case N_GuardSwapHit: swap_boost(u, t, S_DEF); swap_boost(u, t, S_SPD); return HIT_OK;
    case N_HeartSwapHit: for (int i = 0; i < 7; i++) swap_boost(u, t, i); return HIT_OK;
    case N_MimicHit: {
      int last = t->last_move, i = copied_slot(E, u, last, MV_mimic, MF_FailMimic);
      if (i < 0) return HIT_FAIL;
      if (!u->n_base_moves) { memcpy(u->base_moves, u->moves, sizeof u->moves); u->n_base_moves = u->n_moves; }
      u->base_moves[i] = u->moves[i];
      u->mimic_mask |= (uint8_t)(1 << i);
      uint8_t pp = move_data(E, last)->pp;
      u->moves[i] = (ps_move_slot){.move = (int16_t)last, .pp = pp, .max_pp = pp};
      return HIT_OK;
    }
    case N_SketchHit: {
      int last = t->last_move, i = copied_slot(E, u, last, MV_sketch, MF_NoSketch);
      if (i < 0) return HIT_FAIL;
      uint8_t pp = move_data(E, last)->pp;
      u->moves[i] = (ps_move_slot){.move = (int16_t)last, .pp = pp, .max_pp = pp};
      if (u->n_base_moves) u->base_moves[i] = u->moves[i];
      return HIT_OK;
    }
    case N_ReflectTypeHit: {
      if (is_arceus_like(E, u->species) || u->terastallized) return HIT_FAIL;
      int8_t raw[2], to[2] = {TY_NONE, TY_NONE}, own[2];
      types_no_added(E, target, raw);
      int n = 0;
      for (int i = 0; i < 2; i++) if (raw[i] != TY_UNKNOWN && (i == 0 || raw[i] != TY_NONE)) to[n++] = raw[i];
      if (!n) {
        if (t->added_type == TY_NONE) return HIT_FAIL;
        to[0] = TY_Normal;
      }
      int apparent = u->apparent_type;
      if (apparent < 0) { mon_types_stored(E, user, own); apparent = apparent_code(own[0], own[1]); }
      set_type_of(E, user, to[0], to[1]);
      u->apparent_type = (int16_t)apparent;
      u->added_type = t->added_type;
      set_req_flag(u, RQ_TYPE_UNKNOWN, true);
      return HIT_OK;
    }
    default: return HIT_OK;
  }
}

void move_secondary_hit(ps_env *E, int user, int target, const ps_mv *mv) { /* 'moveSecondaryHit' */
  static const uint8_t claw[3] = {SID_PSN, SID_PAR, SID_SLP}, tri[3] = {SID_BRN, SID_PAR, SID_FRZ};
  ps_mon *t = mon_of(E, target);
  switch (move_native(E, mv, EV_SecondaryHit)) {
    case N_AlluringVoiceSecondaryHit: if (t->stats_raised) add_volatile(E, target, C_Confusion, user, mv, MOVE_CAUSE); break;
    case N_ThroatChopSecondaryHit: add_volatile(E, target, C_ThroatChop, user, mv, MOVE_CAUSE); break;
    case N_BurningJealousySecondaryHit: if (t->stats_raised) set_status_r(E, target, SID_BRN, user, MOVE_CAUSE, mv, true); break;
    case N_SpiritShackleSecondaryHit: if (mon_of(E, user)->active && !has_type(E, target, TY_Ghost)) add_volatile_linked(E, target, C_Trapped, user, mv, C_Trapper); break;
    case N_DireClawSecondaryHit: try_set_status(E, target, claw[roll(E, 0, 3)], user, MOVE_CAUSE); break;
    case N_EerieSpellSecondaryHit:
      if (t->hp <= 0 || t->last_move < 0) break;
      for (int i = 0; i < t->n_moves; i++)
        if (t->moves[i].move == t->last_move) { t->moves[i].used = 1; t->moves[i].pp = (uint8_t)max_i(0, t->moves[i].pp - 3); }
      break;
    case N_TriAttackSecondaryHit: try_set_status(E, target, tri[roll(E, 0, 3)], user, MOVE_CAUSE); break;
    default: break;
  }
}

/* ---- Whether it can be used at all */
static bool attacks_next(ps_env *E, int target, const ps_action *ac) { /* the queued move is no status move */
  if (ac->arg == SLOT_STRUGGLE) return !E->dx->moves[E->dx->n_moves].status;
  const ps_mon *t = mon_of(E, target);
  return ac->arg >= 0 && ac->arg < t->n_moves && !move_data(E, t->moves[ac->arg].move)->status;
}
static void round_up(ps_env *E, const ps_mv *mv) { /* another Round in the queue comes next */
  ps_battle *b = E->b;
  for (int i = 0; i < b->n_queue; i++) {
    ps_action ac = b->queue[i];
    if (ac.actor < 0 || ac.kind != A_MOVE) continue;
    const ps_mon *m = mon_of(E, ac.actor);
    int ix = ac.arg >= 0 ? (ac.arg < m->n_moves ? m->moves[ac.arg].move : -1) : ac.arg <= -3 ? -(ac.arg + 3) : -1;
    if (ix != MV_round) continue;
    queue_drop(b, i);
    ac.order = 3;
    ac.source = mv->ix;
    queue_put(E, 0, &ac);
    return;
  }
}
bool move_try(ps_env *E, int user, int target, const ps_mv *mv) { /* 'moveTry' */
  int native = move_native(E, mv, EV_Try);
  if (native < 0) return true;
  const ps_mon *u = mon_of(E, user);
  const ps_effect_state *st;
  const ps_attacker *at;
  switch (native) {
    case N_TeleportTry: return can_switch(E->b, PLAYER(user)) > 0;
    case N_AuroraVeilTry: return hail_or_snow(E);
    case N_SuckerPunchTry: { const ps_action *ac = will_move(E, target); return ac && attacks_next(E, target, ac); }
    case N_AuraWheelTry: return E->dx->species[u->species].base_species == SP_morpeko;
    case N_PoltergeistTry: return mon_of(E, target)->item >= 0;
    case N_BelchTry: return u->ate_berry;
    case N_StuffCheeksTry: return is_berry_item(E, u->item);
    case N_MetalBurstTry: case N_ComeuppanceTry: at = last_damaged_by(E, user); return at && at->this_turn;
    case N_RagePowderTry: case N_FollowMeTry: return false;
    case N_SpitUpTry: return has_vol(E, user, C_Stockpile);
    case N_SteelRollerTry: return effective_terrain(E) >= 0;
    case N_RoundTry: round_up(E, mv); return true;
    case N_SplashTry: return !has_pseudo(E, FC_gravity);
    case N_HyperspaceFuryTry: return u->species == SP_hoopaunbound;
    case N_RestTry: return u->status != ST_SLP && !has_ability(E, user, AB_comatose) && u->hp != u->max_hp && !has_ability(E, user, AB_insomnia) && !has_ability(E, user, AB_vitalspirit);
    case N_SleepTalkTry: return u->status == ST_SLP || has_ability(E, user, AB_comatose);
    case N_MagnetRiseTry: return !has_vol(E, target, C_SmackDown) && !has_vol(E, target, C_Ingrain);
    case N_StockpileTry: st = vol_state(E, user, C_Stockpile); return !st || st->a < 3;
    case N_CounterTry: st = vol_state(E, user, counter_vol(mv)); return st && st->b != -1;
    case N_ClangorousTry: return 100 * u->hp > 33 * u->max_hp && u->max_hp != 1;
    case N_FirstImpressionTry: return u->active_move_actions <= 1;
    case N_DarkVoidTry: return E->dx->species[u->species].base_species == SP_darkrai || mv->has_bounced;
    case N_FilletAwayTry: return 2 * u->hp > u->max_hp && u->max_hp != 1;
    case N_UpperHandTry: { const ps_action *ac = will_move(E, target); return ac && ac->priority >= 10 && attacks_next(E, target, ac); }
    case N_NoRetreatTry: return !has_vol(E, user, C_NoRetreat);
    case N_SideGuardTry: return will_act(E) != NULL;
    case N_LastResortTry: {
      bool has = false, rest = true;
      for (int i = 0; i < u->n_moves; i++) {
        if (u->moves[i].move == MV_lastresort) has = true;
        else rest &= u->moves[i].used;
      }
      return u->n_moves >= 2 && has && rest;
    }
    default: return true;
  }
}

static ps_relay charge_turn(ps_env *E, int user, int target, const ps_mv *mv, int native) {
  if (mv->own_volatile >= 0 ? remove_volatile_end(E, user, mv->own_volatile) : false) return RNONE;
  if (mv->ix == MV_dive) {
    const ps_mon *m = mon_of(E, user);
    if (has_ability(E, user, AB_gulpmissile) && m->species == SP_cramorant && !m->transformed)
      forme_change(E, user, m->hp * 2 <= m->max_hp ? SP_cramorantgorging : SP_cramorantgulping, MOVE_CAUSE, false);
  }
  if (native == N_MeteorBeamTryMove || native == N_ElectroShotTryMove) boost_one(E, user, mv, MOVE_CAUSE, user, S_SPA, 1);
  if ((native == N_SolarTryMove && SUN(user)) || (native == N_ElectroShotTryMove && RAIN(user))) return RNONE;
  if (!truthy(run_event(E, EV_ChargeMove, user, target, mv, RNONE))) return RNONE;
  add_volatile(E, user, C_TwoTurnMove, target, mv, MOVE_CAUSE);
  return RNULL;
}
ps_relay move_try_move(ps_env *E, int user, int target, const ps_mv *mv) { /* 'moveTryMove' */
  ps_relay own = RNONE;
  int native = move_native(E, mv, EV_TryMove);
  switch (native) {
    case N_SolarTryMove: case N_MeteorBeamTryMove: case N_PhantomForceTryMove: case N_ElectroShotTryMove: own = charge_turn(E, user, target, mv, native); break;
    case N_EchoedVoiceTryMove: add_pseudo_weather(E, FC_echoedvoice, user); break;
    case N_DoubleShockTryMove: if (!has_type(E, user, mv->ix == MV_burnup ? TY_Fire : TY_Electric)) own = RNULL; break;
    default: break;
  }
  return truthy(own) ? run_event(E, EV_TryMove, user, own_side_target(mv) ? user : target, mv, RNONE) : own;
}

bool move_prepare_hit(ps_env *E, int user, const ps_mv *mv) { /* 'movePrepareHit' */
  switch (move_native(E, mv, EV_PrepareHit)) {
    case N_StallPrepareHit: return will_act(E) && truthy(run_event(E, EV_StallMove, user, -1, NULL, RNONE));
    case N_DestinyBondPrepareHit: return !remove_volatile_end(E, user, C_DestinyBond);
    case N_AllySwitchPrepareHit: return add_volatile(E, user, C_AllySwitch, -1, NULL, KEY_NONE);
    default: return true;
  }
}
void move_priority_charge(ps_env *E, int user, const ps_mv *mv) { /* 'movePriorityCharge' */
  switch (move_native(E, mv, EV_PriorityChargeCallback)) {
    case N_ChillyReceptionCharge: add_volatile(E, user, C_ChillyReception, -1, NULL, KEY_NONE); break;
    case N_FocusPunchPriorityCharge: add_volatile(E, user, C_FocusPunch, -1, NULL, KEY_NONE); break;
    case N_BeakBlastPriorityCharge: add_volatile(E, user, C_BeakBlast, -1, NULL, KEY_NONE); break;
    default: break;
  }
}
bool move_before_move_callback(ps_env *E, int user, const ps_mv *mv) { /* 'moveBeforeMoveCallback' */
  if (move_native(E, mv, EV_BeforeMoveCallback) != N_FocusPunchBeforeMove) return false;
  const ps_effect_state *st = vol_state(E, user, C_FocusPunch);
  return st && st->a == 1;
}
void move_before_turn(ps_env *E, int user, const ps_mv *mv) { /* 'moveBeforeTurn' */
  if (move_native(E, mv, EV_BeforeTurnCallback) == N_CounterBeforeTurn) add_volatile(E, user, counter_vol(mv), -1, NULL, KEY_NONE);
}

bool switch_candidate(const ps_battle *b, int p, int o) { /* 'switchCandidate' */
  if (b->sides[p].mons[o].fainted) return false;
  for (int i = 0; i < b->n_queue; i++) {
    const ps_action *ac = &b->queue[i];
    if (ac->arg == o && (ac->kind == A_SWITCH || ac->kind == A_INSTASWITCH) && ac->actor >= 0 && PLAYER(ac->actor) == p) return false;
  }
  return true;
}
int can_switch(const ps_battle *b, int p) { /* 'canSwitch' */
  const ps_side *s = &b->sides[p];
  if (!s->left) return 0;
  int n = 0;
  for (int i = 1; i < s->n_mons; i++) n += switch_candidate(b, p, s->slots[i]);
  return n;
}

bool move_try_immunity(ps_env *E, int user, int target, const ps_mv *mv) { /* 'moveTryImmunity' */
  const ps_mon *u = mon_of(E, user), *t = mon_of(E, target);
  switch (move_native(E, mv, EV_TryImmunity)) {
    case N_TrickTryImmunity: return !has_ability(E, target, AB_stickyhold);
    case N_AttractTryImmunity: return (t->gender == 0 && u->gender == 1) || (t->gender == 1 && u->gender == 0);
    case N_LeechSeedTryImmunity: return !has_type(E, target, TY_Grass);
    case N_WorrySeedTryImmunity: return t->ability != AB_truant && t->ability != AB_insomnia;
    case N_EndeavorTryImmunity: return u->hp < t->hp;
    case N_MeanLookTryImmunity: return !has_type(E, target, TY_Ghost);
    case N_DreamEaterTryImmunity: return t->status == ST_SLP || has_ability(E, target, AB_comatose);
    default: return true;
  }
}

void move_try_hit(ps_env *E, int user, int target, const ps_mv *mv) { /* 'moveTryHit'; what 'singleMoveEvent' would change of the move is dropped there too */
  switch (move_native(E, mv, EV_TryHit)) {
    case N_ScreenBreakTryHit:
      remove_side_condition(E, PLAYER(target), FC_reflect);
      remove_side_condition(E, PLAYER(target), FC_lightscreen);
      remove_side_condition(E, PLAYER(target), FC_auroraveil);
      break;
    case N_UproarTryHit:
      if (mon_of(E, target)->status == ST_SLP) cure_status(E, target);
      if (mon_of(E, user)->status == ST_SLP) cure_status(E, user);
      break;
    default: break;
  }
}

bool move_status_try_hit(ps_env *E, int user, int target, ps_mv *mv) { /* 'moveStatusTryHit' */
  int native = move_native(E, mv, EV_TryHit);
  if (native < 0) return true;
  const ps_dex *dx = E->dx;
  const ps_mon *u = mon_of(E, user), *t = mon_of(E, target);
  const ps_effect *ua = ability_effect(dx, u->ability), *ta = ability_effect(dx, t->ability);
  switch (native) {
    case N_SubstituteTryHit: return !has_vol(E, user, C_Substitute) && 4 * u->hp > u->max_hp && u->max_hp != 1;
    case N_ShedTailTryHit: return can_switch(E->b, PLAYER(user)) > 0 && !has_vol(E, user, C_Substitute) && u->hp > (u->max_hp + 1) / 2;
    case N_CurseTryHit:
      if (!has_type(E, user, TY_Ghost)) {
        mv->on_hit_n = 0;
        set_self(E, mv, XFX_CURSE);
        return true;
      }
      for (int i = 0; i < mv->on_hit_n; i++) if (dx->moveeffects[mv->on_hit + i].kind == FX_OWNVOLATILE) return !has_vol(E, target, C_Curse);
      return true;
    case N_WorrySeedTryHit: return !ta->cant_suppress;
    case N_HealingWishTryHit: return can_switch(E->b, PLAYER(user)) > 0;
    case N_DisableTryHit: return t->last_move >= 0 && t->last_move != MV_struggle;
    case N_LockOnTryHit: return !has_vol(E, user, C_LockOn);
    case N_RevivalBlessingTryHit: {
      const ps_side *s = side_of(E, PLAYER(user));
      for (int i = 0; i < s->n_mons; i++) if (s->mons[i].fainted) return true;
      return false;
    }
    case N_ClangorousTryHit: {
      const ps_moveeffect *e = &dx->moveeffects[mv->on_hit];
      if (mv->on_hit_n != 2 || e[0].kind != FX_BOOST || e[1].kind != FX_OWNHIT) return true;
      ps_boosts by = {.n = e->n_boosts};
      memcpy(by.at, e->boosts, sizeof e->boosts);
      if (!boost_mon(E, user, mv, MOVE_CAUSE, user, &by)) return false;
      set_on_hit(E, mv, XFX_OWNHIT);
      return true;
    }
    case N_YawnTryHit: return t->status == ST_NONE && run_status_immunity(E, target, SYM_slp);
    case N_EntrainmentTryHit: return !(t->ability == u->ability || ta->cant_suppress || t->ability == AB_truant || ua->flags >> CF_noentrain & 1);
    case N_RolePlayTryHit: return !(t->ability == u->ability || ta->flags >> CF_failroleplay & 1 || ua->cant_suppress);
    case N_SimpleBeamTryHit: return !(ta->cant_suppress || t->ability == AB_simple || t->ability == AB_truant);
    case N_GastroAcidTryHit: return !(ta->cant_suppress || has_item(E, target, IT_abilityshield));
    default: return true;
  }
}

/* ---- After a hit */
void move_after_hit(ps_env *E, int user, int target, const ps_mv *mv) { /* 'moveAfterHit' */
  switch (move_native(E, mv, EV_AfterHit)) {
    case N_HazardSweepAfterHit:
      if (mv->has_sheer_force) break;
      remove_volatile_end(E, user, C_LeechSeed);
      for (int i = 0; i < 4; i++) remove_side_condition(E, PLAYER(user), hazards[i]);
      remove_volatile_end(E, user, C_PartiallyTrapped);
      break;
    case N_IceSpinnerAfterHit: clear_terrain(E); break;
    case N_CeaselessEdgeAfterHit: if (!mv->has_sheer_force) add_side_condition(E, !PLAYER(user), FC_spikes, target); break;
    case N_StoneAxeAfterHit: if (!mv->has_sheer_force) add_side_condition(E, !PLAYER(user), FC_stealthrock, target); break;
    case N_KnockOffAfterHit: take_item(E, target, -1); break;
    case N_ThiefAfterHit: {
      if (mon_of(E, user)->item >= 0 || has_vol(E, user, C_Gem)) break;
      int ix = take_item(E, target, user);
      if (ix < 0) break;
      if (!item_take_event(E, target, user, target, ix, mv) || !set_item(E, user, ix)) restore_item(E, target, ix);
      break;
    }
    default: break;
  }
}
void move_after_sub_damage(ps_env *E, int user, int target, const ps_mv *mv, int damage) { /* 'moveAfterSubDamage' */
  switch (move_native(E, mv, EV_AfterSubDamage)) {
    case N_AfterSubDamage: if (mon_of(E, user)->hp > 0) move_after_hit(E, user, target, mv); break;
    case N_SteelRollerHit: clear_terrain(E); break;
    default: break;
  }
  run_event(E, EV_AfterSubDamage, target, user, mv, RINT(damage));
}

/* ---- Moves that hit the field or a side */
static bool court_condition(int fc) { /* 'courtChangeConditions' that this generation has */
  switch (fc) {
    case FC_mist: case FC_lightscreen: case FC_reflect: case FC_spikes: case FC_safeguard: case FC_tailwind: case FC_toxicspikes: case FC_stealthrock: case FC_stickyweb: case FC_auroraveil: case FC_luckychant: return true;
    default: return false;
  }
}
static int court_change(ps_env *E) {
  ps_effect_state moved[2][PS_MAX_SIDE_CONDS];
  int n[2] = {0, 0};
  for (int p = 0; p < 2; p++) {
    ps_side *s = side_of(E, p);
    int kept = 0;
    for (int i = 0; i < s->n_conds; i++)
      if (court_condition(s->conds[i].id)) moved[p][n[p]++] = s->conds[i];
      else s->conds[kept++] = s->conds[i];
    s->n_conds = (uint8_t)kept;
  }
  for (int p = 0; p < 2; p++) {
    ps_side *s = side_of(E, !p);
    PS_LIMIT(E, s->n_conds + n[p] <= PS_MAX_SIDE_CONDS);
    memcpy(&s->conds[s->n_conds], moved[p], sizeof moved[p][0] * (size_t)n[p]);
    s->n_conds = (uint8_t)(s->n_conds + n[p]);
  }
  if (!n[0] && !n[1]) return HIT_FAIL;
  heard_side(E, 0);
  heard_side(E, 1);
  return HIT_OK;
}
int move_field_hit(ps_env *E, int user, const ps_mv *mv) { /* 'moveFieldHit' */
  int at[2], n = get_all_active(E, false, at);
  switch (move_native(E, mv, EV_HitField)) {
    case N_HazeHitField:
      for (int i = 0; i < n; i++) memset(mon_of(E, at[i])->boosts, 0, sizeof mon_of(E, at[i])->boosts);
      return HIT_OK;
    case N_CourtChangeHitField: return court_change(E);
    case N_TeatimeHitField: {
      int eat[2], k = 0;
      for (int i = 0; i < n; i++) {
        ps_relay r = run_event(E, EV_Invulnerability, at[i], user, mv, RNONE);
        if (r.tag == R_BOOL && !r.i) continue;
        if (truthy(run_event(E, EV_TryHit, at[i], user, mv, RNONE)) && is_berry_item(E, mon_of(E, at[i])->item)) eat[k++] = at[i];
      }
      for (int i = 0; i < k; i++) eat_item(E, eat[i], true, user, MOVE_CAUSE);
      return k ? HIT_OK : HIT_NOTFAIL;
    }
    case N_PerishSongHitField: {
      bool any = false;
      for (int i = 0; i < n; i++) {
        ps_relay r = run_event(E, EV_Invulnerability, at[i], user, mv, RNONE);
        if (r.tag == R_BOOL && !r.i) { any = true; continue; }
        r = run_event(E, EV_TryHit, at[i], user, mv, RNONE);
        if ((r.tag == R_BOOL && !r.i) || r.tag == R_NULL || r.tag == R_BOUNCE) { any = true; continue; }
        if (has_vol(E, at[i], C_PerishSong)) continue;
        add_volatile(E, at[i], C_PerishSong, user, mv, MOVE_CAUSE);
        any = true;
      }
      return hit_of(any);
    }
    default: return HIT_OK;
  }
}
int move_side_hit(ps_env *E, int user, const ps_mv *mv) { /* 'moveSideHit' */
  switch (move_native(E, mv, EV_HitSide)) {
    case N_SideGuardHitSide: add_volatile(E, user, C_Stall, -1, NULL, KEY_NONE); return HIT_OK;
    case N_MagneticFluxHitSide:
      if (mon_of(E, user)->fainted || !(has_ability(E, user, AB_plus) || has_ability(E, user, AB_minus))) return HIT_FAIL;
      return hit_of(two_boosts(E, user, mv, user, S_DEF, 1, S_SPD, 1));
    default: return HIT_OK;
  }
}
void move_self_hit(ps_env *E, int user, const ps_mv *mv) { /* 'moveSelfHit' */
  if (move_native(E, mv, EV_SelfHit) != N_DoubleShockSelfHit) return;
  int lost = mv->ix == MV_burnup ? TY_Fire : TY_Electric;
  int8_t t[2];
  types_no_added(E, user, t);
  for (int i = 0; i < 2; i++) if (t[i] == lost) t[i] = TY_UNKNOWN;
  set_type_of(E, user, t[0], t[1]);
}

bool fling_prepare(ps_env *E, int user, ps_mv *mv) { /* 'flingPrepare' */
  int ix = mon_of(E, user)->item;
  if (ix < 0) return false;
  bool ignoring = ignoring_item_fling(E, user), takes = item_take_event(E, user, user, user, ix, mv);
  const ps_effect *cn = item_effect(E->dx, ix);
  if (ignoring || !takes || cn->fling_power < 0) return false;
  if (cn->is_berry && has_ability(E, user, AB_cudchew)) single_event_fx(E, EV_EatItem, KEY(K_ABILITY, mon_of(E, user)->ability), user, user, mv, MOVE_CAUSE, RTEXT(cn->sym));
  add_volatile(E, user, C_Fling, -1, NULL, KEY_NONE);
  mv->power = cn->fling_power;
  mv->flung_item = -1;
  int extra = -1;
  if (cn->is_berry || cn->fling_effect) {
    set_on_hit(E, mv, XFX_OWNHIT);
    mv->flung_item = (int16_t)ix;
  } else switch (cn->fling_status) {
    case SYM_brn: extra = XFX_STATUS + SID_BRN; break;
    case SYM_par: extra = XFX_STATUS + SID_PAR; break;
    case SYM_psn: extra = XFX_STATUS + SID_PSN; break;
    case SYM_tox: extra = XFX_STATUS + SID_TOX; break;
    case SYM_frz: extra = XFX_STATUS + SID_FRZ; break;
    case SYM_slp: extra = XFX_STATUS + SID_SLP; break;
    default: if (cn->fling_volatile == SYM_flinch) extra = XFX_FLINCH; else if (cn->fling_volatile) PS_BUG(E); break;
  }
  if (extra >= 0) {
    PS_LIMIT(E, mv->secondaries_n < PS_MAX_SECONDARIES);
    mv->secondaries[mv->secondaries_n++] = (ps_secondary){.chance = 100, .target = (uint16_t)(E->dx->fx_extra + extra), .n_target = 1};
  }
  return true;
}
