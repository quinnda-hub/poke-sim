/* The engine's own types and helpers. Names follow the Haskell modules they port (src/Engine/...). */
#ifndef PS_INTERNAL_H
#define PS_INTERNAL_H

#include <setjmp.h>
#include <stdbool.h>

#include "pokesim_c.h"
#include "ps_ids.h"
#include "ps_rng.h"

#define PS_UNUSED __attribute__((unused))
#define PS_COLD __attribute__((cold, noinline))
#define ps_likely(x) __builtin_expect(!!(x), 1)
#define ps_unlikely(x) __builtin_expect(!!(x), 0)

/* ids that the dex of this generation lacks; a comparison with one is never true, as with -1 in the reference */
enum { PS_NONE = -1, TY_NONE = -1, TY_UNKNOWN = -2 };
enum { PS_MAX_HANDLERS = 96 };

/* ---- Effects: 'EffectKind', 'EffectKey'. */
enum { K_STATUS, K_VOLATILE, K_ABILITY, K_ITEM, K_SIDE, K_WEATHER, K_TERRAIN, K_PSEUDO, K_MOVE, K_RECOIL, K_DRAIN, K_SLOT, K_CRASH };
typedef int32_t ps_key;
#define KEY(kind, id) ((ps_key)(((kind) << 16) | ((id) & 0xffff)))
#define KEY_NONE ((ps_key)-1)
#define KEY_KIND(k) ((k) >> 16)          /* -1 for KEY_NONE */
#define KEY_ID(k) ((int)(int16_t)((k) & 0xffff))
#define MOVE_CAUSE KEY(K_MOVE, 0)        /* 'moveCause' */
#define FUTURE_MOVE_CAUSE KEY(K_MOVE, 1) /* 'futureMoveCause' */
#define DRAIN_CAUSE KEY(K_DRAIN, 0)
#define CALLED_BACK KEY(K_RECOIL, -1)    /* 'calledBackKey' */

/* 'Actor': player * 8 + original position, -1 for none. 'Owner': the Pokemon 0-15, then the sides, the slots and the field. */
#define ACTOR(p, o) ((p) * 8 + (o))
#define PLAYER(a) ((a) >> 3)
#define OWN_SIDE(p) (16 + (p))
#define OWN_SLOT(p) (18 + (p))
#define OWN_FIELD 20

/* 'MonStatus' */
enum { ST_NONE, ST_FAINTED, ST_BRN, ST_PAR, ST_PSN, ST_TOX, ST_FRZ, ST_SLP };
/* 'StatusId' */
enum { SID_BRN, SID_PAR, SID_PSN, SID_TOX, SID_FRZ, SID_SLP };
/* 'BoostStat', also the order of ps_mon.stats and boosts */
enum { S_ATK, S_DEF, S_SPA, S_SPD, S_SPE, S_ACC, S_EVA };
/* 'MoveResult' */
enum { MR_UNDEFINED, MR_NULL, MR_FALSE, MR_TRUE };
enum { STALE_NONE, STALE_INTERNAL, STALE_EXTERNAL };
enum { SW_NONE, SW_FORCED, SW_REVIVE, SW_MOVE };
enum { REQ_NONE, REQ_TEAM, REQ_MOVE, REQ_SWITCH };
/* 'ActionKind' */
enum { A_TEAM, A_START, A_INSTASWITCH, A_BEFORETURN, A_RUNSWITCH, A_SWITCH, A_TERASTALLIZE, A_PRIORITYCHARGE, A_BEFORETURNMOVE, A_MOVE, A_RESIDUAL, A_REVIVAL };
/* move slots of an action that are no slot: Struggle, a recharge turn, a move not known; -(3 + move) is a move by its id */
enum { SLOT_STRUGGLE = -1, SLOT_RECHARGE = -2, SLOT_UNKNOWN = -9999 };
/* 'reqOf': bits of ps_mon.hidden above the low byte */
enum {
  RQ_MAYBE_DISABLED = 1 << 8, RQ_MAYBE_TRAPPED = 2 << 8, RQ_TRAP_HIDDEN = 4 << 8, RQ_TYPE_UNKNOWN = 8 << 8
  /* the reference's higher bits record a rejected choice, which this engine refuses without a record: they are always 0 */
};
enum { FORME_REGRESSION = 1, FORME_HERO_SHOWN = 2, FORME_SHINY = 4 };

/* What the fixed-width sets of the state can name. */
_Static_assert(EV_COUNT <= 128, "an event mask has 128 bits");
_Static_assert(C_COUNT <= 128, "ps_side.volatile_ids has 128 bits");
_Static_assert(TY_COUNT <= 30, "stellar_boosted has a bit a type, and apparent_type packs two in five bits each");
_Static_assert(PFX_Any == 4 && PFX_Side == 5, "ps_battle.active_by has the five prefixes of a Pokemon's effects, which come first");
_Static_assert(C_COUNT + AB_COUNT + IT_COUNT + FC_COUNT + MV_COUNT + 1 <= INT16_MAX, "ps_mv.effect is an index in 16 bits");
_Static_assert(sizeof(ps_battle) % 16 == 0, "a battle is a whole number of 16-byte words");

/* ---- Relays. A handler returns R_KEEP to leave the relay as it is, R_KEEPMARKED to also mark the move ('KeepMarked'), or the relay that takes its place. */
enum { R_KEEP, R_NONE, R_BOOL, R_INT, R_TEXT, R_BOOSTS, R_MOVEEDITS, R_SECONDARIES, R_NULL, R_FUTURE, R_BOUNCE, R_KEEPMARKED };
typedef struct {
  int32_t tag, i;
  void *p; /* R_BOOSTS: ps_boosts; R_MOVEEDITS and R_SECONDARIES: the ps_mv that the handlers edit in place */
} ps_relay;
#define KEEP ((ps_relay){R_KEEP, 0, NULL})
#define RNONE ((ps_relay){R_NONE, 0, NULL})
#define RBOOL(v) ((ps_relay){R_BOOL, (v), NULL})
#define RINT(v) ((ps_relay){R_INT, (v), NULL})
#define RTEXT(s) ((ps_relay){R_TEXT, (s), NULL})
#define RNULL ((ps_relay){R_NULL, 0, NULL})
#define STOP RBOOL(0) /* 'stop' */

static inline bool truthy(ps_relay r) { /* 'relayTruthy' */
  switch (r.tag) {
    case R_BOOL: case R_INT: case R_TEXT: return r.i != 0; /* the empty text is symbol 0 */
    case R_NULL: case R_BOUNCE: return false;
    default: return true;
  }
}

typedef struct {
  int n;
  struct { int8_t stat; int8_t by; } at[8];
} ps_boosts;

/* ---- The dex. */
typedef struct ps_env ps_env;
typedef struct ps_ctx ps_ctx;
typedef ps_relay (*ps_native)(ps_env *E, ps_ctx *c, ps_relay r);

enum { BODY_NONE, BODY_CHAIN, BODY_USEITEM, BODY_NATIVE, BODY_CONST };
enum { RC_MOVETYPE, RC_HP_AT_MOST, RC_WEATHER, RC_TERRAIN };
typedef struct {
  int32_t kind, a, b, ids[3];
} ps_rulecond; /* RC_WEATHER, RC_TERRAIN: a is the count, then b and ids hold the conditions */

typedef struct { /* 'HandlerSpec', with its prefix and event */
  ps_native fn;
  int32_t order, priority, suborder;
  int32_t a, b; /* BODY_CHAIN: the fraction; BODY_NATIVE: the N_ id; BODY_CONST: the relay */
  uint16_t conds;
  uint8_t n_conds, prefix, event, body, sub_default;
} ps_handler;

typedef struct { /* 'Condition' */
  uint64_t events[2];
  uint64_t by[PFX_COUNT][2];
  uint32_t flags; /* CF_ bits */
  uint16_t handlers, sym;
  int16_t duration;
  uint8_t n_handlers;
  uint8_t supported, breakable, cant_suppress, fail_skill_swap, is_berry, ignore_klutz, suppress_weather, no_copy;
  int16_t fling_power; /* -1: cannot be flung */
  uint16_t fling_status, fling_volatile;
  uint8_t fling_effect, n_boosts;
  struct { int8_t stat, by; } boosts[5];
} ps_effect;

typedef struct { /* 'Effect' of Engine.Rule */
  int8_t kind, n_boosts;
  int16_t a, b;
  struct { int8_t stat, by; } boosts[7];
} ps_moveeffect;

typedef struct { /* 'Secondary' */
  int16_t chance;
  uint16_t target, self;
  uint8_t n_target, n_self;
} ps_secondary;

typedef struct {
  int16_t base[6];
  int16_t max_hp, weight, base_species, ability0, battle_only, traps[3];
  int8_t type1, type2;
  uint8_t gender, supported, paradox, nfe, n_traps;
} ps_species;

/* A move in use: 'MoveData' with its 'MoveRule'. The dex's row is copied where the engine edits it. X(type, field): the field is the column of that name. */
#define PS_MV_FIELDS(X) \
  X(int16_t, ix) X(uint16_t, sym) X(int16_t, power) X(int16_t, accuracy) X(int16_t, flung_item) X(int16_t, type_changer_boosted) X(int16_t, source_effect) \
  X(int16_t, side_condition) X(int16_t, weather) X(int16_t, terrain) X(int16_t, pseudo_weather) X(int16_t, slot_condition) X(int16_t, damage) X(int16_t, own_volatile) \
  X(uint16_t, on_hit) X(uint16_t, self) X(int16_t, self_boost) X(int16_t, self_chance) X(int32_t, total_damage) X(uint32_t, flags) \
  X(int8_t, type) X(int8_t, priority) X(int8_t, crit_ratio) X(uint8_t, pp) X(int8_t, hits) X(int8_t, target) X(int8_t, override_off_stat) X(int8_t, override_def_stat) \
  X(int8_t, hit_type_mod) X(int8_t, ruined_atk) X(int8_t, ruined_def) X(int8_t, ruined_spa) X(int8_t, ruined_spd) X(uint8_t, hit) \
  X(uint8_t, drain_n) X(uint8_t, drain_d) X(uint8_t, recoil_n) X(uint8_t, recoil_d) X(uint8_t, on_hit_n) X(uint8_t, self_n) X(uint8_t, secondaries_n) X(uint8_t, ohko) \
  X(uint8_t, self_destruct) \
  X(bool, physical) X(bool, status) X(bool, no_pp_boosts) X(bool, struggle_recoil) X(bool, supported) X(bool, self_switch) X(bool, stellar_boosted) X(bool, ignore_ability) \
  X(bool, ignore_evasion) X(bool, infiltrates) X(bool, prankster_boosted) X(bool, has_bounced) X(bool, has_sheer_force) X(bool, hit_crit) X(bool, external) X(bool, damaging) \
  X(bool, thaws_target) X(bool, defrost) X(bool, ignore_immunity) X(bool, contact) X(bool, protect) X(bool, powder) X(bool, override_off_pokemon) X(bool, ignore_defensive) \
  X(bool, rule_ignore_evasion) X(bool, rule_self_switch) X(bool, force_switch) X(bool, fail_encore) X(bool, bypass_sub) X(bool, slicing) X(bool, sound) X(bool, bullet) \
  X(bool, must_pressure) X(bool, reflectable) X(bool, breaks_protect) X(bool, sleep_usable) X(bool, charge) X(bool, no_sleep_talk) X(bool, calls_move) X(bool, heal) \
  X(bool, future_move) X(bool, multi_accuracy) X(bool, will_crit) X(bool, cant_use_twice) X(bool, crash_damage) X(bool, mind_blown_recoil) X(bool, punch) \
  X(bool, rule_ignore_ability) X(bool, sheer_force_boost) X(bool, spread_target) X(bool, chloroblast_recoil) X(bool, accuracy_on_user) X(bool, type_unknown_maker)

enum { PS_MAX_SECONDARIES = 5 };
typedef struct ps_mv {
#define X(t, f) t f;
  PS_MV_FIELDS(X)
#undef X
  int16_t effect;                 /* the move's own handlers: an index of ps_dex.effects, -1 for none ('bareEffect') */
  uint32_t ignore_immunity_types; /* one bit a type */
  uint8_t n_allies;
  int8_t allies[PS_TEAM];
  ps_secondary secondaries[PS_MAX_SECONDARIES];
} ps_mv;

enum { HITS_ONE = 0, HITS_TWO_TO_FIVE = -1 };                             /* mv.hits; else that many */
enum { DAMAGE_NONE = 0, DAMAGE_LEVEL = -1 };                              /* mv.damage; else that much */
enum { OHKO_NO, OHKO_ANY, OHKO_IMMUNE_TYPE };                             /* mv.ohko; from 2 on, 2 + the immune type */
enum { DESTRUCT_NO, DESTRUCT_ALWAYS, DESTRUCT_IF_HIT };
enum { T_FOE, T_SELF, T_FOE_SIDE, T_ALLY_SIDE, T_ALL, T_ALLY_TEAM, T_NONE }; /* 'RuleTarget' */

struct ps_dex {
  uint64_t hash;
  int n_species, n_moves, n_effects, n_handlers, n_natures;
  /* where each kind starts in effects */
  int ability0, item0, field0;
  ps_species *species;
  ps_mv *moves; /* Struggle's own entry is the last, moves[n_moves] */
  ps_effect *effects;
  ps_handler *handlers;
  ps_rulecond *conds;
  ps_moveeffect *moveeffects;
  int fx_extra; /* where the effects of XFX_ start in moveeffects */
  int8_t (*natures)[2];
  uint8_t typechart[TY_COUNT][TY_COUNT];         /* [defending][attacking]: 0 neutral, 1 super effective, 2 resisted, 3 immune */
  uint8_t n_typeimmune[TY_COUNT];
  uint16_t typeimmune[TY_COUNT][8];              /* symbols */
  uint16_t type_syms[TY_COUNT];
  int8_t *plate_type;                            /* by item */
  int16_t *metronome;
  int n_metronome;
  int16_t *sym_move;                             /* by symbol: the move of that id, -1 for none */
  uint32_t *data;                                /* the file */
  size_t words;                                  /* its size, as the loader checked it */
  int32_t name_rows[8];
};

/* ---- A call's environment. */
typedef struct { /* how a damage query answers the draws: no draw at all, or, for the hit, the critical hit's and the damage roll's */
  bool hit, crit, will_crit, rolled;
  int crit_den, roll; /* the range of the critical hit's draw once it is made; the value of the damage roll */
} ps_ask;
struct ps_env {
  ps_battle *b;
  const ps_dex *dx;
  ps_rng *rng;
  jmp_buf *out;
  ps_ask *ask; /* a damage query's; then rng has a tape, so that every draw comes to ps_tape_roll */
};

PS_COLD __attribute__((noreturn)) void ps_fail(ps_env *E, int code, int detail);
void ps_error_set(int code, int detail);
int ps_error_code(void); /* of the last failure on this thread */
#define PS_BUG(E) ps_fail((E), PS_ERR_INTERNAL, __LINE__)
#define PS_LIMIT(E, ok) do { if (ps_unlikely(!(ok))) ps_fail((E), PS_ERR_LIMIT, __LINE__); } while (0)
#define PS_UNPORTED(E, native) ps_fail((E), PS_ERR_UNPORTED, (native))

/* 'roll': the only source of chance */
PS_COLD int ps_tape_roll(ps_env *E, int lo, int hi);
static inline int roll(ps_env *E, int lo, int hi) {
  if (ps_unlikely(E->rng->tape != NULL)) return ps_tape_roll(E, lo, hi);
  return ps_sample(E->rng, lo, hi);
}
static inline bool random_chance(ps_env *E, int n, int d) { return roll(E, 0, d) < n; }

/* ---- The state. */
static inline ps_side *side_of(ps_env *E, int p) { return &E->b->sides[p]; }
static inline ps_mon *mon_of(ps_env *E, int a) { return &E->b->sides[a >> 3].mons[a & 7]; }
static inline int active_actor(ps_env *E, int p) { return ACTOR(p, E->b->sides[p].slots[0]); }
static inline ps_mon *active_mon(ps_env *E, int p) { return mon_of(E, active_actor(E, p)); }
static inline bool is_active_slot(ps_env *E, int a) { const ps_side *s = side_of(E, a >> 3); return s->has_active && s->slots[0] == (a & 7); }

static inline const ps_effect *effect_of(const ps_dex *dx, ps_key k) { /* 'effectOf' */
  int i = KEY_ID(k);
  if (i < 0) return NULL;
  switch (KEY_KIND(k)) {
    case K_STATUS: case K_VOLATILE: return &dx->effects[i];
    case K_ABILITY: return &dx->effects[dx->ability0 + i];
    case K_ITEM: return &dx->effects[dx->item0 + i];
    case K_SIDE: case K_WEATHER: case K_TERRAIN: case K_PSEUDO: case K_SLOT: return &dx->effects[dx->field0 + i];
    default: return NULL;
  }
}
static inline const ps_effect *ability_effect(const ps_dex *dx, int i) { return &dx->effects[dx->ability0 + i]; }
static inline const ps_effect *item_effect(const ps_dex *dx, int i) { return &dx->effects[dx->item0 + i]; }
static inline int ability_sym(const ps_dex *dx, int i) { return dx->effects[dx->ability0 + i].sym; }
static inline int item_sym(const ps_dex *dx, int i) { return i < 0 ? 0 : dx->effects[dx->item0 + i].sym; }

static inline bool ev_in(const uint64_t m[2], int ev) { return (m[ev >> 6] >> (ev & 63)) & 1; }
static inline bool has_entry(const ps_effect *cn, int pfx, int ev) { return ev_in(cn->by[pfx], ev); }
static inline const ps_handler *cond_spec(const ps_dex *dx, const ps_effect *cn, int pfx, int ev) { /* 'condSpec' */
  if (!has_entry(cn, pfx, ev)) return NULL;
  const ps_handler *h = &dx->handlers[cn->handlers];
  while (h->event != ev || h->prefix != pfx) h++;
  return h;
}
static inline const ps_handler *move_spec(ps_env *E, const ps_mv *mv, int ev) { /* 'moveSpec' for the own prefix */
  return mv->effect < 0 ? NULL : cond_spec(E->dx, &E->dx->effects[mv->effect], PFX_Own, ev);
}
/* the N_ id of a move's own native handler for an event, -1 without one */
static inline int move_native(ps_env *E, const ps_mv *mv, int ev) {
  const ps_handler *h = move_spec(E, mv, ev);
  return h && h->body == BODY_NATIVE ? h->a : -1;
}

/* volatiles */
static inline bool has_vol(ps_env *E, int a, int c) { /* 'hasVolatileId' */
  const ps_side *s = side_of(E, a >> 3);
  return s->vol_owner == (a & 7) && ((s->volatile_ids[c >> 6] >> (c & 63)) & 1);
}
static inline bool has_vols(ps_env *E, int a) { const ps_side *s = side_of(E, a >> 3); return s->vol_owner == (a & 7) && s->n_volatiles; }
static inline ps_effect_state *vol_state(ps_env *E, int a, int c) {
  if (!has_vol(E, a, c)) return NULL;
  ps_side *s = side_of(E, a >> 3);
  for (int i = 0; i < s->n_volatiles; i++) if (s->volatiles[i].id == c) return &s->volatiles[i];
  return NULL;
}
static inline bool has_pseudo(ps_env *E, int fc) { /* a pseudo-weather is up, whatever suppresses it */
  const ps_battle *b = E->b;
  for (int i = 0; i < b->n_pseudo; i++) if (b->pseudo[i].id == fc) return true;
  return false;
}
static inline const ps_handler *body_of(const ps_dex *dx, const ps_effect *cn, int pfx, int ev) { /* condSpec >>= hsBody */
  const ps_handler *h = cond_spec(dx, cn, pfx, ev);
  return h && h->body != BODY_NONE ? h : NULL;
}
static inline int status_cond(int status) { /* 'statusCond', -1 for none */
  static const int8_t to[8] = {-1, -1, C_Brn, C_Par, C_Psn, C_Tox, C_Frz, C_Slp};
  return to[status];
}
ps_effect_state *owner_state(ps_env *E, int owner, ps_key key); /* 'ownerState': NULL when the effect is gone */

/* 'monHeard' and the masks above it: call after a change of what a Pokemon, a side, a slot or the field holds */
void heard_mon(ps_env *E, int a);
void heard_side(ps_env *E, int p);
void heard_slot(ps_env *E, int p);
void heard_field(ps_env *E);
void heard_reach(ps_env *E, int p);
bool heard_away(ps_env *E, int ev, int target, int source);
bool masks_follow(const ps_dex *dx, const ps_battle *b); /* for tests: whether every mask is what the state makes it */
#ifdef PS_COVERAGE
long ps_coverage(int native); /* how often the handler N_ native ran, in this process */
#define CHECK_MASKS(E) do { if (!masks_follow((E)->dx, (E)->b)) PS_BUG(E); } while (0) /* the test build looks at every event */
#else
#define CHECK_MASKS(E) ((void)0)
#endif
/* 'eventHeard': whether any handler could run. Most events end here, so this is all that they cost. A Pokemon that is not in play listens to its own events too. */
static inline bool event_heard(ps_env *E, int ev, int target, int source) {
  const ps_battle *b = E->b;
  CHECK_MASKS(E);
  uint32_t who = 1u << target | (uint32_t)(source >= 0) << (source & 15);
  bool heard = ev_in(b->heard, ev) || (ps_unlikely(who & ~b->in_play) && heard_away(E, ev, target, source));
#ifdef PS_COVERAGE
  if (heard != heard_away(E, ev, target, source)) PS_BUG(E); /* the test build compares it with the definition */
#endif
  return heard;
}

/* ---- Arithmetic: Engine.Format, Engine.Modifier, Engine.Stats. */
static inline int64_t trunc32(int64_t x) { return x & 0xffffffffLL; }
static inline int chain_mod(int a, int b) { return (int32_t)(uint32_t)((int64_t)a * b + 2048) >> 12; }
static inline int chain_modify(int prev, int n, int d) { return chain_mod(prev, (int)trunc32((int64_t)n * 4096 / d)); }
static inline int modify(int v, int m) { return (int)trunc32((trunc32((int64_t)v * m) + 2047) / 4096); }
static inline int clamp_stage(int s) { return s > 6 ? 6 : s < -6 ? -6 : s; }
static inline int boosted_stat(int stat, int stage) { /* 'boostedStat' */
  if (stage == 0) return stat;
  return stage >= 0 ? stat * (2 + (stage > 6 ? 6 : stage)) / 2 : stat * 2 / (2 + (-stage > 6 ? 6 : -stage));
}
static inline int max_i(int a, int b) { return a > b ? a : b; }
static inline int min_i(int a, int b) { return a < b ? a : b; }

/* ---- Events: Engine.Dispatch. */
struct ps_ctx {
  int holder, owner;
  ps_key key;
  int source;       /* -1 for none */
  const ps_mv *mv;  /* NULL for none */
  int mod;
  ps_key effect;    /* what caused the event, KEY_NONE for nothing */
  bool crit;
  int target;
};
static inline ps_relay chained(ps_ctx *c, int n, int d) { c->mod = chain_modify(c->mod, n, d); return KEEP; }
#define NATIVE(id) ps_relay ps_h_##id(ps_env *E PS_UNUSED, ps_ctx *c PS_UNUSED, ps_relay r PS_UNUSED)

ps_relay run_heard(ps_env *E, bool crit, const ps_handler *own, ps_key eff, int ev, int target, int source, const ps_mv *mv, ps_relay r, ps_mv *marked);
/* the relay of an event that nothing hears: 'finishRelay' with a modifier of 1, which only matters where the product wraps at 32 bits */
static inline ps_relay unheard(ps_relay r) {
  if (r.tag == R_INT && ps_unlikely(r.i >= 1 << 20)) r.i = modify(r.i, 4096);
  return r;
}
static inline ps_relay run_event_eff(ps_env *E, ps_key eff, int ev, int target, int source, const ps_mv *mv, ps_relay r) {
  return event_heard(E, ev, target, source) ? run_heard(E, false, NULL, eff, ev, target, source, mv, r, NULL) : unheard(r);
}
static inline ps_relay run_event(ps_env *E, int ev, int target, int source, const ps_mv *mv, ps_relay r) { return run_event_eff(E, KEY_NONE, ev, target, source, mv, r); }
/* 'runEventFullMove': crit, onEffect, and the caller's own copy of the move when it wants the mark that a handler puts on it (then marked == mv), else NULL */
static inline ps_relay run_event_full(ps_env *E, bool crit, bool on_effect, ps_key eff, int ev, int target, int source, const ps_mv *mv, ps_relay r, ps_mv *marked) {
  const ps_handler *own = on_effect && mv ? move_spec(E, mv, ev) : NULL; /* 'ownHandlers' */
  return own || event_heard(E, ev, target, source) ? run_heard(E, crit, own, eff, ev, target, source, mv, r, marked) : unheard(r);
}
ps_relay run_event_side(ps_env *E, ps_key eff, int ev, int p, int source, ps_relay r);
ps_relay single_event(ps_env *E, int ev, ps_key key, int owner, int source, const ps_mv *mv, ps_relay r);
ps_relay single_event_fx(ps_env *E, int ev, ps_key key, int owner, int source, const ps_mv *mv, ps_key eff, ps_relay r);
ps_relay single_body(ps_env *E, int ev, const ps_handler *h, ps_key key, int owner, int holder, int source, const ps_mv *mv, ps_key eff, ps_relay r);
ps_relay run_body(ps_env *E, const ps_handler *h, ps_ctx *c, ps_relay r);
void each_event(ps_env *E, int ev);
void each_event_fx(ps_env *E, ps_key eff, int ev);
void speed_sort_actors(ps_env *E, int *at, int n);
void field_event(ps_env *E, int ev, int only_a, int only_b); /* only_a -2: every Pokemon; else just those two actors (-1 for none) */
int holder_of(ps_env *E, int owner);

/* ---- Damage and what it asks of the state: Engine.Damage. */
typedef struct { int8_t t[3]; } ps_types;
ps_types mon_types(ps_env *E, int a);
ps_types mon_types_pre_tera(ps_env *E, int a);
void mon_types_base(ps_env *E, int a, int8_t out[2]);
void mon_types_stored(ps_env *E, int a, int8_t out[2]);
bool has_type(ps_env *E, int a, int ty);
bool is_stellar(ps_env *E, int a);
bool ignoring_item(ps_env *E, int a);
bool ignoring_item_fling(ps_env *E, int a);
bool ignoring_ability(ps_env *E, int a);
bool suppressing_ability(ps_env *E, int a);
bool suppressing_secondaries(ps_env *E);
static inline bool has_item(ps_env *E, int a, int item) { return mon_of(E, a)->item == item && item >= 0 && !ignoring_item(E, a); }
static inline bool has_ability(ps_env *E, int a, int ability) { return mon_of(E, a)->ability == ability && !ignoring_ability(E, a); }
bool is_grounded_with(ps_env *E, bool negate, int a);
static inline bool is_grounded(ps_env *E, int a) { return is_grounded_with(E, false, a); }
bool is_immune_neg(ps_env *E, bool negate, int a, int type);
bool is_immune(ps_env *E, int a, int type);
bool is_semi_invulnerable(ps_env *E, int a);
bool type_immune_to(ps_env *E, int a, int sym);
static inline int slot_effect(ps_env *E, int t, int atk) { return t < 0 || atk < 0 ? 0 : E->dx->typechart[t][atk]; }
int type_mod(ps_env *E, int type, int a);
int move_type_mod(ps_env *E, const ps_mv *mv, int a);
int hit_type_mod(ps_env *E, int target, const ps_mv *mv);
bool disguise_guards(ps_env *E, int target, const ps_mv *mv);
bool ice_face_guards(ps_env *E, int target, const ps_mv *mv);
bool tera_shell_active(ps_env *E, int target);
bool stellar_boosts(ps_env *E, int a, const ps_mv *mv);
int base_damage(int level, int power, int atk, int def);
int stab_modifier(ps_env *E, int a, const ps_mv *mv);
int modify_damage(ps_env *E, int attacker, int type_mod, const ps_mv *mv, bool crit, bool guts, int stab_mod, int roll16, int base);
int tera_floor(ps_env *E, int user, const ps_mv *mv, int power);
static inline int final_damage(int d) { return d == 0 ? 1 : d & 0xffff; }
void spread_stats(ps_env *E, const ps_spread *sp, int level, int species, int *hp, uint16_t stats[5]);

/* ---- What the handlers and the turn share: Engine.Dispatch. */
enum { AT_OK, AT_FALSE, AT_NULL }; /* 'Attempt' */
bool remove_volatile(ps_env *E, int a, int c);     /* without its End; whether it was there */
bool remove_volatile_end(ps_env *E, int a, int c); /* 'removeVolatileEnd' */
void clear_volatiles(ps_env *E, int a);
void clear_status(ps_env *E, int a);
bool cure_status(ps_env *E, int a);
int add_volatile_r(ps_env *E, int a, int c, int source, const ps_mv *mv, ps_key eff); /* 'addVolatileSrcR' */
static inline bool add_volatile(ps_env *E, int a, int c, int source, const ps_mv *mv, ps_key eff) { return add_volatile_r(E, a, c, source, mv, eff) == AT_OK; }
bool add_volatile_linked(ps_env *E, int a, int c, int source, const ps_mv *mv, int linked);
void remove_linked_volatiles(ps_env *E, int a);
int set_status_r(ps_env *E, int a, int sid, int source, ps_key eff, const ps_mv *mv, bool try_only); /* 'setStatusFxMvR' */
static inline bool try_set_status(ps_env *E, int a, int sid, int source, ps_key eff) { return set_status_r(E, a, sid, source, eff, NULL, true) == AT_OK; }
bool run_status_immunity(ps_env *E, int a, int sym);
int best_stat(ps_env *E, bool wonder_room, int a);
static inline int effective_terrain(ps_env *E) { return E->b->terrain; } /* -1 for none */
bool suppressing_weather(ps_env *E);
int effective_weather(ps_env *E);         /* -1 for none */
int effective_weather_of(ps_env *E, int a);
bool is_umbrella_weather(int fc);
bool pinch_berry_ready(ps_env *E, int a);
bool move_own_disable(ps_env *E, int a, const ps_mv *mv);
bool eat_item(ps_env *E, int a, bool force, int source, ps_key source_effect);
bool item_has_on_eat(ps_env *E, int item);
bool use_item(ps_env *E, int a, ps_key source_effect);
bool item_take_event(ps_env *E, int owner, int target, int source, int item, const ps_mv *mv);
static inline bool is_choice_item(int item) { return item == IT_choiceband || item == IT_choicescarf || item == IT_choicespecs; }
static inline bool is_berry_item(ps_env *E, int item) { return item >= 0 && item_effect(E->dx, item)->is_berry; }
enum { TOOK_NONE = -1, TOOK_REFUSED = -2 };
int take_item(ps_env *E, int a, int source); /* the item, TOOK_NONE or TOOK_REFUSED */
void restore_item(ps_env *E, int a, int took);
bool set_item(ps_env *E, int a, int item);
int get_locked_move(ps_env *E, int a);       /* a symbol, -1 for none */
void battle_start_species(ps_env *E, int a);
bool check_contact(ps_env *E, const ps_mv *mv, int attacker); /* 'checkMoveMakesContact' */
bool try_trap(ps_env *E, bool hidden, int a);
bool maybe_trap_guard(ps_env *E, int ability, int victim);
int set_ability_r(ps_env *E, int a, int ability, int source, ps_key eff, bool forme_change, bool transform);
int skill_swap_r(ps_env *E, int source, int target);
bool set_weather(ps_env *E, int fc, int source, bool is_ability);
void clear_weather(ps_env *E);
bool set_terrain(ps_env *E, int fc, int source, ps_key eff);
void clear_terrain(ps_env *E);
bool add_pseudo_weather(ps_env *E, int fc, int source);
void remove_pseudo_weather(ps_env *E, int fc);
bool add_side_condition(ps_env *E, int p, int fc, int source);
bool remove_side_condition(ps_env *E, int p, int fc);
bool add_slot_condition(ps_env *E, int p, int fc, int source);
bool remove_slot_condition(ps_env *E, int p, int fc, bool future_hits);
bool future_sight_try(ps_env *E, int user, int target, const ps_mv *mv);
int state_order_for(ps_env *E, int a);
bool is_immune_ev(ps_env *E, int a, int type); /* 'isImmuneEv', 'runImmunityMsg' */
int get_weight(ps_env *E, int a);
bool battle_heal(ps_env *E, int target, int source, const ps_mv *mv, ps_key cause, int amount);
void heal_mon(ps_env *E, int a, int amount);
int move_priority_event(ps_env *E, int user, int target, const ps_mv *mv);
int get_action_speed(ps_env *E, int a);
int modify_boost_heard(ps_env *E, int a, int stat, int stage);
static inline int modify_boost(ps_env *E, int a, int stat, int stage) { return event_heard(E, EV_ModifyBoost, a, -1) ? modify_boost_heard(E, a, stat, stage) : stage; }
void update_speed_all(ps_env *E);
bool boost_mon(ps_env *E, int source, const ps_mv *mv, ps_key cause, int a, const ps_boosts *changes);
static inline ps_boosts one_boost(int stat, int by) { ps_boosts t = {.n = 1}; t.at[0].stat = (int8_t)stat; t.at[0].by = (int8_t)by; return t; }
static inline bool boost_one(ps_env *E, int source, const ps_mv *mv, ps_key cause, int a, int stat, int by) { ps_boosts t = one_boost(stat, by); return boost_mon(E, source, mv, cause, a, &t); }
enum { DMG_NONE = -1 };
int damage_mon(ps_env *E, int target, int source, const ps_mv *mv, ps_key cause, int amount); /* the damage dealt, DMG_NONE when an event stopped it */
void direct_damage(ps_env *E, int a, int source, ps_key eff, int d);
void apply_damage(ps_env *E, int a, int source, ps_key eff, int d);
static inline void faint_mon(ps_env *E, int a, int source, ps_key eff) { apply_damage(E, a, source, eff, mon_of(E, a)->hp); }
void resolve_faints(ps_env *E, bool check_if_none, bool check);
bool check_win(ps_env *E, int faint);
void ps_win(ps_env *E, int player); /* -1: a tie */
void move_fail(ps_env *E, int user, const ps_mv *mv);
void move_after_move(ps_env *E, int user, int target, const ps_mv *mv);
void move_after_secondary_self(ps_env *E, int user, int target, const ps_mv *mv);
void end_ability_and_item(ps_env *E, int a, bool called_back);
void set_species_mon(ps_env *E, int a, int species);
void revert_forme(ps_env *E, int a);
void revert_ability(ps_mon *m);
void regress_forme(ps_env *E, int a);
void update_max_hp(ps_env *E, int a);
void forme_change(ps_env *E, int a, int species, ps_key source, bool permanent);
bool transform_into(ps_env *E, int self, int target, ps_key eff);
void illusion_before_switch_in(ps_env *E, int a);
void clear_volatile_turn_state(ps_env *E, int a);
void restore_move_slots(ps_env *E, int a);
void locked_move_reset(ps_env *E, int a);
void cancel_move(ps_env *E, int a); /* Engine.Queue */
static inline int apparent_code(int a, int b) { return (a + 2) + 32 * (b + 2); }
void set_req_flag(ps_mon *m, uint32_t bits, bool on);
int get_all_active(ps_env *E, bool fainted, int out[2]);
void future_hit(ps_env *E, int source, int target, const ps_mv *mv); /* Engine.Turn */
/* what the damage query runs of the turn (Engine.Turn, Engine.Choice, Engine.Team) */
void terastallize(ps_env *E, int a);
bool prepare_move_in_use(ps_env *E, int user, int target, ps_mv *mv);
int hit_damage(ps_env *E, int user, int target, ps_mv *mv);
enum { HIT_NONE, HIT_FIXED, HIT_ROLLED };
int hit_rolls(ps_env *E, int user, int target, ps_mv *mv, int *n, int32_t out[16]);
void run_action(ps_env *E, const ps_action *ac);
void commit_actions(ps_env *E, ps_action *ac, int n);
void end_turn(ps_env *E);
bool hard_locked(const ps_battle *b, int p);
bool set_ok(const ps_dex *dx, const ps_set *t);
ps_spread spread_of(const ps_set *t);
/* the states a damage batch builds, for the differential check too (ps_query.c) */
int ps_replace_sets(const ps_battle *b, const ps_dex *dx, const ps_team *const teams[2], ps_battle *out, uint8_t unsupported[2]);
int ps_with_pair(const ps_battle *b, const ps_dex *dx, const int in[2], bool next_turn, ps_battle *out);
static inline uint8_t full_pp(const ps_mv *mv) { return (uint8_t)(mv->no_pp_boosts || mv->ix == MV_trumpcard ? mv->pp : mv->pp * 8 / 5); }

/* ---- Queue: Engine.Queue. */
void resolve_action(ps_env *E, ps_action *ac);
void action_speed_of(ps_env *E, ps_action *ac);
void insert_choice(ps_env *E, ps_action ac);
void sort_queue(ps_env *E, ps_action *at, int n);
void queue_put(ps_env *E, int i, const ps_action *ac);
void queue_drop(ps_battle *b, int i);
void cancel_actions(ps_env *E, int a);
const ps_mv *move_in_slot(ps_env *E, int a, int slot);
const ps_action *will_act(ps_env *E);
const ps_action *will_move(ps_env *E, int a);

/* ---- What a move does at its own call sites: the callbacks of Engine.Dispatch that are no event handlers. */
enum { FX_HEAL, FX_BOOST, FX_STATUS, FX_FLINCH, FX_ROOST, FX_OWNHIT, FX_OWNVOLATILE, FX_OWNHITFIELD, FX_CONFUSE, FX_SECONDARYHIT, FX_LOCKEDMOVE, FX_MUSTRECHARGE, FX_OWNSELFVOLATILE, FX_OWNHITSIDE };
/* effects that a callback gives to a move and that no move of the dex has: they follow the dex's own in moveeffects, from dx->fx_extra on */
enum { XFX_HEAL_QUARTER, XFX_GROWTH_SUN, XFX_TERA_STELLAR, XFX_CURSE, XFX_OWNHIT, XFX_STATUS, XFX_FLINCH = XFX_STATUS + 6, XFX_COUNT };
/* 'HitResult': the called or instructed move is above the low three bits */
enum { HIT_OK, HIT_NOTFAIL, HIT_FAIL, HIT_NULL, HIT_CALL, HIT_INSTRUCT };
enum { NO_DAMAGE_HIT = INT32_MIN + 1, DEALT_NOTHING = INT32_MIN }; /* below what a damage callback can answer (Endeavor's difference of two HPs) */
static inline bool own_side_target(const ps_mv *mv) { return mv->target == T_SELF || mv->target == T_ALLY_SIDE || mv->target == T_ALLY_TEAM || mv->target == T_ALL; }
int base_power_callback(ps_env *E, int user, int target, ps_mv *mv);
int damage_callback(ps_env *E, int user, int target, const ps_mv *mv); /* DEALT_NOTHING without one */
void single_move_event(ps_env *E, int ev, int user, int target, ps_mv *mv);
int move_own_hit(ps_env *E, int user, int target, ps_mv *mv);
void move_secondary_hit(ps_env *E, int user, int target, const ps_mv *mv);
bool move_try(ps_env *E, int user, int target, const ps_mv *mv);
ps_relay move_try_move(ps_env *E, int user, int target, const ps_mv *mv);
bool move_prepare_hit(ps_env *E, int user, const ps_mv *mv);
void move_priority_charge(ps_env *E, int user, const ps_mv *mv);
bool move_before_move_callback(ps_env *E, int user, const ps_mv *mv);
void move_before_turn(ps_env *E, int user, const ps_mv *mv);
bool move_try_immunity(ps_env *E, int user, int target, const ps_mv *mv);
void move_try_hit(ps_env *E, int user, int target, const ps_mv *mv);
bool move_status_try_hit(ps_env *E, int user, int target, ps_mv *mv);
void move_after_sub_damage(ps_env *E, int user, int target, const ps_mv *mv, int damage);
void move_after_hit(ps_env *E, int user, int target, const ps_mv *mv);
int move_field_hit(ps_env *E, int user, const ps_mv *mv);
int move_side_hit(ps_env *E, int user, const ps_mv *mv);
void move_self_hit(ps_env *E, int user, const ps_mv *mv);
bool fling_prepare(ps_env *E, int user, ps_mv *mv);
int can_switch(const ps_battle *b, int p);
bool switch_candidate(const ps_battle *b, int p, int o);
bool set_type_of(ps_env *E, int a, int t1, int t2);
void types_no_added(ps_env *E, int a, int8_t out[2]); /* the second is TY_NONE where there is one type */
bool is_arceus_like(ps_env *E, int species);
void apparent_type_lines(ps_env *E, int a);
void mental_herb_cure(ps_env *E, int a);
const ps_attacker *last_damaged_by(ps_env *E, int a);
void add_attacker(ps_env *E, int a, const ps_attacker *at);
/* Pokemon i of a side comes onto the field: the entry of 'attackedBy' that it kept since it fainted, if any, is the side's list again. */
static inline void take_killer(ps_side *s, int i) {
  ps_mon *m = &s->mons[i];
  if (!m->has_killer) return;
  m->has_killer = 0;
  s->att_owner = (int8_t)i;
  s->n_attackers = 1;
  s->n_forgotten = s->forgotten_before = 0;
  s->attackers[0] = m->killer;
}
static inline int substitute_hp(ps_env *E, int a) { const ps_effect_state *st = vol_state(E, a, C_Substitute); return st ? st->a : -1; } /* 'monSubstituteHp', -1 for none */
bool weather_is(ps_env *E, int a, int fc1, int fc2); /* 'weatherIs' for one or two weathers */
static inline bool hail_or_snow(ps_env *E) { int w = effective_weather(E); return w >= 0 && (w == FC_hail || w == FC_snowscape); }

#endif
