/* What the files of native handlers (ps_native_*.c) share: the helpers in the 'where' of runNative and the small ones around it. How to port a handler:
 * c-backend/DESIGN.md, "Native handlers". */
#ifndef PS_NATIVE_H
#define PS_NATIVE_H

#include "ps_internal.h"

/* A handler that only writes to the log in the reference. The macro is empty: tools/natives.py reads it. */
#define KEEPS(id)

static inline ps_mon *holder_mon(ps_env *E, const ps_ctx *c) { return mon_of(E, c->holder); }
static inline ps_effect_state *own_state(ps_env *E, const ps_ctx *c) { return owner_state(E, c->owner, c->key); } /* NULL when the effect is gone */
static inline void set_own_a(ps_env *E, const ps_ctx *c, int v) { ps_effect_state *st = own_state(E, c); if (st) st->a = v; } /* 'setState c (esA = v)' */
static inline int own_a(ps_env *E, const ps_ctx *c, int dflt) { const ps_effect_state *st = own_state(E, c); return st ? st->a : dflt; }
static inline int foe_of(ps_env *E, int a) { return active_actor(E, !PLAYER(a)); } /* 'activeActor (other p)': also when it has fainted */
static inline bool from_foe(const ps_ctx *c) { return c->mv && c->source >= 0 && c->source != c->holder; }
static inline ps_relay keep_after_damage(ps_env *E, const ps_ctx *c, int amount) { damage_mon(E, c->holder, -1, NULL, c->key, amount); return KEEP; } /* 'damageKeep' */
static inline ps_relay chain_if(ps_ctx *c, bool cond, int n, int d) { return cond ? chained(c, n, d) : KEEP; }
static inline bool move_is(const ps_mv *mv, int id) { return mv && mv->ix == id; } /* 'isMove' */
static inline bool of_type(const ps_mv *mv, int type) { return mv && mv->type == type; }
static inline bool special(const ps_mv *mv) { return mv && !mv->physical && !mv->status; }
static inline bool key_kind_is(ps_key k, int kind) { return k != KEY_NONE && KEY_KIND(k) == kind; }
static inline bool by_ability(const ps_ctx *c, int ability) { return c->effect == KEY(K_ABILITY, ability); }
static inline bool boots(ps_env *E, int a) { return has_item(E, a, IT_heavydutyboots); }
static inline bool terrain_is(ps_env *E, int fc) { return effective_terrain(E) == fc; }
static inline bool own_weather(ps_env *E, const ps_ctx *c, int a) { return effective_weather_of(E, a) == KEY_ID(c->key); }
static inline bool in_sun(ps_env *E, int a) { int w = effective_weather_of(E, a); return w == FC_sunnyday || w == FC_desolateland; }
static inline bool weather_effect_is(const ps_ctx *c, int fc) { return c->effect == KEY(K_WEATHER, fc); }
static inline bool gravity_up(ps_env *E) { return has_pseudo(E, FC_gravity); }
static inline ps_relay duration_for(ps_env *E, const ps_ctx *c, int item) { return RINT(c->source >= 0 && has_item(E, c->source, item) ? 8 : 5); }

static inline ps_relay contact_status(ps_env *E, const ps_ctx *c, int sid) { /* 'contactStatus' */
  if (c->mv && c->source >= 0 && check_contact(E, c->mv, c->source) && random_chance(E, 3, 10)) try_set_status(E, c->source, sid, c->holder, c->key);
  return KEEP;
}
static inline ps_relay absorb_boost(ps_env *E, const ps_ctx *c, int type, int stat) { /* 'absorbBoost' */
  if (!from_foe(c) || c->mv->type != type) return KEEP;
  boost_one(E, c->source, c->mv, c->key, c->holder, stat, 1);
  return STOP;
}
static inline ps_relay absorb_heal(ps_env *E, const ps_ctx *c, int type) { /* 'absorbHeal' */
  if (!from_foe(c) || c->mv->type != type) return KEEP;
  battle_heal(E, c->holder, c->source, NULL, c->key, max_i(1, holder_mon(E, c)->max_hp / 4));
  return STOP;
}
static inline ps_relay move_type_power(ps_ctx *c, int type, bool cond, int n, int d) { return chain_if(c, cond && of_type(c->mv, type), n, d); } /* 'moveTypePower' */
static inline ps_relay weather_stat(ps_env *E, const ps_ctx *c, ps_relay r, int type) { /* 'weatherStat' */
  return r.tag == R_INT && has_type(E, c->holder, type) && own_weather(E, c, c->holder) ? RINT(modify(r.i, 6144)) : KEEP;
}
static inline void disable_slot(ps_mon *m, int i) { m->moves[i].disabled = 1; m->hidden &= ~(1u << i); } /* 'disableSlots', one slot at a time */
static inline void disable_slot_hidden(ps_mon *m, int i) { /* 'disableSlotsHidden' */
  if (!m->moves[i].disabled) m->hidden |= 1u << i;
  m->moves[i].disabled = 1;
}
static inline bool switch_forced_any(ps_env *E) { /* 'switchForcedAny' */
  for (int p = 0; p < 2; p++) if (side_of(E, p)->has_active && !active_mon(E, p)->fainted && active_mon(E, p)->switch_flag == SW_FORCED) return true;
  return false;
}
/* 'embodyAspect' */
static inline ps_relay embody_aspect(ps_env *E, const ps_ctx *c, int species, int stat) {
  ps_mon *m = holder_mon(E, c);
  if (m->species != species || !m->terastallized || m->ability_state.a == 1) return KEEP;
  m->ability_state.a = 1;
  boost_one(E, -1, NULL, c->key, c->holder, stat, 1);
  return KEEP;
}
/* 'protectBlock': whether the move was blocked; then contact says whether it touched, and the caller returns RTEXT(0) after what that costs */
static inline bool protect_blocks(ps_env *E, const ps_ctx *c, bool *contact) {
  if (!c->mv || c->source < 0 || !c->mv->protect) return false;
  const ps_effect_state *st = vol_state(E, c->source, C_LockedMove);
  if (st && st->duration == 2) remove_volatile(E, c->source, C_LockedMove);
  *contact = check_contact(E, c->mv, c->source);
  return true;
}

/* 'mirrorBoostsOf' and 'mirrorPack': the boosts that Mirror Herb and Opportunist gather in the state of the item or the ability. b holds their number and,
   above it, three bits of stat an entry. The reference packs six bits a stat into a 64-bit a; here a holds the first five stats, and the fields that such a
   state leaves unused hold accuracy (id) and evasion (has_target). ps_canon.c puts them together again. */
static inline ps_boosts stored_boosts(const ps_effect_state *st) {
  ps_boosts t = {.n = 0};
  if (st->b < 0) return t;
  for (int k = 0; k < (st->b & 7); k++) {
    int stat = (st->b >> (3 + 3 * k)) & 7;
    t.at[t.n].stat = (int8_t)stat;
    t.at[t.n++].by = (int8_t)(stat == S_ACC ? st->id : stat == S_EVA ? st->has_target : (st->a >> (6 * stat)) & 63);
  }
  return t;
}
static inline void store_boosts(ps_effect_state *st, const int8_t *stat, const int *by, int n) {
  st->a = st->b = n ? 0 : -1;
  st->id = st->has_target = 0;
  if (n) st->b = n;
  for (int k = 0; k < n; k++) {
    int v = min_i(63, by[k]);
    st->b |= stat[k] << (3 + 3 * k);
    if (stat[k] == S_ACC) st->id = (uint8_t)v;
    else if (stat[k] == S_EVA) st->has_target = (uint8_t)v;
    else st->a |= v << (6 * stat[k]);
  }
}

#endif
