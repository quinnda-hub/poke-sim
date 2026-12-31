/* Engine.Damage, and the stat formulas of Engine.Stats. */
#include "ps_internal.h"

static inline bool gravity_up(ps_env *E) { return has_pseudo(E, FC_gravity); }

void mon_types_base(ps_env *E, int a, int8_t out[2]) { /* 'monTypesBase' */
  const ps_mon *m = mon_of(E, a);
  if (ps_unlikely(m->ability == AB_multitype) && m->active && !m->transformed && E->dx->species[m->base_species].base_species == SP_arceus) {
    int plate = m->item < 0 ? TY_NONE : E->dx->plate_type[m->item];
    out[0] = (int8_t)(plate != TY_NONE ? plate : TY_Normal);
    out[1] = TY_NONE;
    return;
  }
  out[0] = m->type1;
  out[1] = m->type2;
}

void mon_types_stored(ps_env *E, int a, int8_t t[2]) { /* 'monTypesStored' */
  mon_types_base(E, a, t);
  if (ps_likely(!has_vol(E, a, C_Roost))) return;
  int8_t k[2] = {TY_NONE, TY_NONE};
  int n = 0;
  for (int i = 0; i < 2; i++) if (t[i] != TY_NONE && t[i] != TY_Flying) k[n++] = t[i];
  if (!n) k[0] = TY_Normal;
  t[0] = k[0];
  t[1] = k[1];
}

ps_types mon_types_pre_tera(ps_env *E, int a) { /* 'monTypesPreTera' */
  int8_t t[2];
  mon_types_stored(E, a, t);
  int8_t added = mon_of(E, a)->added_type;
  if (added == TY_NONE) return (ps_types){{t[0], t[1], TY_NONE}};
  if (t[1] == TY_NONE) return (ps_types){{t[0], added, TY_NONE}};
  return (ps_types){{t[0], t[1], added}};
}

bool is_stellar(ps_env *E, int a) { const ps_mon *m = mon_of(E, a); return m->terastallized && m->tera_type == TY_Stellar; }

ps_types mon_types(ps_env *E, int a) { /* 'monTypes' */
  const ps_mon *m = mon_of(E, a);
  if (m->terastallized && m->tera_type != TY_Stellar) return (ps_types){{m->tera_type, TY_NONE, TY_NONE}};
  return mon_types_pre_tera(E, a);
}

static inline bool in_types(ps_types t, int ty) { return t.t[0] == ty || t.t[1] == ty || t.t[2] == ty; }

bool has_type(ps_env *E, int a, int ty) { return ty >= 0 && in_types(mon_types(E, a), ty); } /* 'hasTypeId' */

bool stellar_boosts(ps_env *E, int a, const ps_mv *mv) { /* 'stellarBoosts' */
  return is_stellar(E, a) && mv->type >= 0 && (!((mon_of(E, a)->stellar_boosted >> mv->type) & 1) || mv->stellar_boosted);
}

/* 'ignoringAbilityMon' */
bool ignoring_ability(ps_env *E, int a) {
  const ps_mon *m = mon_of(E, a);
  if (!m->active) return true;
  const ps_effect *ab = ability_effect(E->dx, m->ability);
  if (ps_unlikely(m->transformed) && (ab->flags >> CF_notransform & 1)) return true;
  if (ab->cant_suppress) return false;
  if (has_vol(E, a, C_GastroAcid)) return true;
  if (m->ability == AB_neutralizinggas) return false;
  for (int p = 0; p < 2; p++) {
    if (!side_of(E, p)->has_active) continue;
    int o = active_actor(E, p);
    const ps_mon *x = mon_of(E, o);
    if (ps_unlikely(x->ability == AB_neutralizinggas) && !x->fainted && !has_vol(E, o, C_GastroAcid) && x->ability_state.a != 1 && !x->transformed)
      return !has_item(E, a, IT_abilityshield);
  }
  return false;
}

/* 'ignoringItemWith' */
static bool ignoring_item_with(ps_env *E, bool fling, int a) {
  const ps_mon *m = mon_of(E, a);
  if (!m->active) return true;
  if (has_vol(E, a, C_Embargo)) return true;
  if (E->b->n_pseudo && has_pseudo(E, FC_magicroom)) return true;
  if (ps_likely(m->ability != AB_klutz)) return false;
  bool exempt = m->item >= 0 && item_effect(E->dx, m->item)->ignore_klutz;
  return (fling || !exempt) && !ignoring_ability(E, a);
}
bool ignoring_item(ps_env *E, int a) { return ignoring_item_with(E, false, a); }
bool ignoring_item_fling(ps_env *E, int a) { return ignoring_item_with(E, true, a); }

bool suppressing_ability(ps_env *E, int a) { /* 'suppressingAbility' */
  const ps_active_move *am = &E->b->active_move;
  return am->present && am->ignore_ability && am->user != a && mon_of(E, am->user)->active && !has_item(E, a, IT_abilityshield);
}

bool suppressing_secondaries(ps_env *E) { /* 'suppressingSecondaries' */
  const ps_active_move *am = &E->b->active_move;
  return am->present && am->has_sheer_force && has_ability(E, am->user, AB_sheerforce);
}

bool is_grounded_with(ps_env *E, bool negate, int a) { /* 'isGroundedWith' */
  if (gravity_up(E)) return true;
  if (has_vol(E, a, C_Ingrain) || has_vol(E, a, C_SmackDown)) return true;
  if (has_item(E, a, IT_ironball)) return true;
  if (!negate) {
    ps_types t = mon_types(E, a);
    if (in_types(t, TY_Flying) && !(in_types(t, TY_UNKNOWN) && has_vol(E, a, C_Roost))) return false;
  }
  if ((has_ability(E, a, AB_levitate) || has_ability(E, a, AB_eelevate)) && !suppressing_ability(E, a)) return false;
  if (has_vol(E, a, C_MagnetRise) || has_vol(E, a, C_Telekinesis)) return false;
  return !has_item(E, a, IT_airballoon);
}

bool is_immune_neg(ps_env *E, bool negate, int a, int type) { /* 'isImmuneNeg' */
  if (type == TY_NONE) return false;
  if (type == TY_Ground) return !is_grounded_with(E, negate, a);
  if (negate) return false;
  ps_types t = mon_types(E, a);
  return slot_effect(E, t.t[0], type) == 3 || slot_effect(E, t.t[1], type) == 3 || slot_effect(E, t.t[2], type) == 3;
}
bool is_immune(ps_env *E, int a, int type) { return is_immune_neg(E, has_item(E, a, IT_ringtarget), a, type); }

bool is_semi_invulnerable(ps_env *E, int a) { /* 'isSemiInvulnerable' */
  if (!has_vols(E, a)) return false;
  return has_vol(E, a, C_PhantomForce) || has_vol(E, a, C_Fly) || has_vol(E, a, C_Bounce) || has_vol(E, a, C_Dive) || has_vol(E, a, C_Dig) || has_vol(E, a, C_ShadowForce) ||
         has_vol(E, a, C_SkyDrop);
}

bool type_immune_to(ps_env *E, int a, int sym) { /* 'typeImmuneTo' */
  ps_types t = mon_types(E, a);
  for (int i = 0; i < 3; i++)
    if (t.t[i] >= 0)
      for (int k = 0; k < E->dx->n_typeimmune[t.t[i]]; k++) if (E->dx->typeimmune[t.t[i]][k] == sym) return true;
  return false;
}

static inline int eff_level(int code) { return code == 1 ? 1 : code == 2 ? -1 : 0; }

int type_mod(ps_env *E, int type, int a) { /* 'typeMod' */
  if (type == TY_NONE) return 0;
  if (type == TY_Stellar && mon_of(E, a)->terastallized) return 1;
  ps_types t = mon_types(E, a);
  return clamp_stage(eff_level(slot_effect(E, t.t[0], type)) + eff_level(slot_effect(E, t.t[1], type)) + eff_level(slot_effect(E, t.t[2], type)));
}

int move_type_mod(ps_env *E, const ps_mv *mv, int a) { /* 'moveTypeMod' */
  const ps_handler *h = move_spec(E, mv, EV_Effectiveness);
  bool tar = mv->type == TY_Fire && has_vol(E, a, C_TarShot);
  if (!h && !tar) return type_mod(E, mv->type, a);
  if (mv->type == TY_NONE) return 0;
  ps_types t = mon_types(E, a);
  if (!h) return clamp_stage(eff_level(slot_effect(E, t.t[0], mv->type)) + 1 + eff_level(slot_effect(E, t.t[1], mv->type)) + eff_level(slot_effect(E, t.t[2], mv->type)));
  if (mv->type == TY_Stellar && mon_of(E, a)->terastallized) return 1;
  int sum = 0;
  for (int i = 0; i < 3; i++) {
    int ty = t.t[i];
    if (ty == TY_NONE) continue;
    int one = eff_level(slot_effect(E, ty, mv->type));
    if (h->body == BODY_NATIVE) {
      if (h->a == N_FreezeDryEffectiveness) { if (ty == TY_Water) one = 1; }
      else if (h->a == N_FlyingPressEffectiveness) one += eff_level(slot_effect(E, ty, TY_Flying));
    }
    sum += one + (tar && ty == t.t[0] ? 1 : 0);
  }
  return clamp_stage(sum);
}

static bool sub_takes_hit(ps_env *E, int target, const ps_mv *mv) { return has_vol(E, target, C_Substitute) && !mv->bypass_sub && !mv->infiltrates; }
static bool type_may_hit(ps_env *E, int target, const ps_mv *mv) {
  return mv->ignore_immunity || (mv->type >= 0 && (mv->ignore_immunity_types >> mv->type & 1)) || !is_immune(E, target, mv->type);
}

bool ice_face_guards(ps_env *E, int target, const ps_mv *mv) { /* 'iceFaceGuards' */
  const ps_mon *m = mon_of(E, target);
  return m->ability == AB_iceface && mv->physical && !mv->status && m->species == SP_eiscue && has_ability(E, target, AB_iceface) && !suppressing_ability(E, target) &&
         !sub_takes_hit(E, target, mv) && type_may_hit(E, target, mv);
}

bool disguise_guards(ps_env *E, int target, const ps_mv *mv) { /* 'disguiseGuards' */
  const ps_mon *m = mon_of(E, target);
  return m->ability == AB_disguise && (m->species == SP_mimikyu || m->species == SP_mimikyutotem) && has_ability(E, target, AB_disguise) && !suppressing_ability(E, target) &&
         !sub_takes_hit(E, target, mv) && type_may_hit(E, target, mv);
}

bool tera_shell_active(ps_env *E, int target) { /* 'teraShellActive' */
  return mon_of(E, target)->species == SP_terapagosterastal && has_ability(E, target, AB_terashell) && !suppressing_ability(E, target);
}

int hit_type_mod(ps_env *E, int target, const ps_mv *mv) { /* 'hitTypeMod' */
  const ps_mon *m = mon_of(E, target);
  if (!mv->status && disguise_guards(E, target, mv)) return 0;
  if (m->item == IT_ironball && !mv->status && mv->type == TY_Ground && has_item(E, target, IT_ironball) &&
      !(has_vol(E, target, C_Ingrain) || has_vol(E, target, C_SmackDown) || gravity_up(E)) && has_type(E, target, TY_Flying))
    return 0;
  if (ice_face_guards(E, target, mv)) return 0;
  if (tera_shell_active(E, target) && m->ability_state.a == 1) return -1; /* 'teraShellMod' */
  return move_type_mod(E, mv, target);
}

int base_damage(int level, int power, int atk, int def) { /* 'baseDamage' */
  int64_t t1 = 2 * level / 5 + 2;
  int64_t x = trunc32(t1 * power * atk);
  return (int)trunc32(trunc32(def == 0 ? 0 : x / def) / 50);
}

static bool is_stab(ps_env *E, int a, const ps_mv *mv) { /* 'stabIsSTAB' */
  return mv->type >= 0 && (in_types(mon_types(E, a), mv->type) || in_types(mon_types_pre_tera(E, a), mv->type));
}

int stab_modifier(ps_env *E, int a, const ps_mv *mv) { /* 'stabModifier' */
  const ps_mon *m = mon_of(E, a);
  if (!is_stab(E, a, mv)) return 4096;
  return m->terastallized && m->tera_type == mv->type && in_types(mon_types_pre_tera(E, a), mv->type) ? 8192 : 6144;
}

int modify_damage(ps_env *E, int attacker, int tm, const ps_mv *mv, bool crit, bool guts, int stab_mod, int roll16, int base) { /* 'modifyDamage' */
  int64_t d = crit ? trunc32((int64_t)base * 3 / 2) : base;
  d = trunc32(trunc32(d * (100 - roll16)) / 100);
  if (stellar_boosts(E, attacker, mv)) d = modify((int)d, is_stab(E, attacker, mv) ? 8192 : 4915);
  else if (mv->type != TY_NONE) d = modify((int)d, stab_mod);
  if (tm > 0) d = d * (1LL << tm);
  else for (; tm < 0; tm++) d = trunc32(d / 2);
  if (mon_of(E, attacker)->status == ST_BRN && mv->physical && !guts && mv->ix != MV_facade) d = modify((int)d, 2048);
  return (int)d;
}

int tera_floor(ps_env *E, int user, const ps_mv *mv, int power) { /* 'teraFloor' */
  const ps_mon *m = mon_of(E, user);
  if (!m->terastallized || power >= 60 || mv->hits != HITS_ONE) return power;
  if ((mv->ix >= 0 ? E->dx->moves[mv->ix].priority : mv->priority) > 0) return power;
  bool of_type = is_stellar(E, user) ? mv->type < 0 || !((m->stellar_boosted >> mv->type) & 1) : mv->type != TY_NONE && in_types(mon_types(E, user), mv->type);
  if (!of_type) return power;
  if ((mv->power == 0 || mv->power == 150) && move_spec(E, mv, EV_BasePowerCallback)) return power;
  return 60;
}

void spread_stats(ps_env *E, const ps_spread *sp, int level, int species, int *hp, uint16_t stats[5]) { /* 'spreadStats' */
  const ps_species *s = &E->dx->species[species];
  const int8_t *nat = E->dx->natures[sp->nature];
  if (hp) *hp = (2 * s->base[0] + sp->points[0] + 100) * level / 100 + 10;
  for (int i = 1; i < 6; i++) {
    int raw = (2 * s->base[i] + sp->points[i]) * level / 100 + 5;
    if (nat[0] == i - 1) raw = (raw * 110 & 0xffff) / 100;
    else if (nat[1] == i - 1) raw = (raw * 90 & 0xffff) / 100;
    stats[i - 1] = (uint16_t)raw;
  }
}
