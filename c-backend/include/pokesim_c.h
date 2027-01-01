/* poke-sim, C backend: the public interface.
 *
 * A battle is one flat struct without pointers. ps_step changes it in place and allocates nothing; a copy is a memcpy. The dex is read-only after
 * ps_dex_load and may be shared between threads. The engine makes the draws of Pokemon Showdown 0.11.11 (format gen9ou), in the same order, as the Haskell
 * engine in this repository does; that engine is the reference, and c-backend/oracle and c-backend/test check this one against it.
 */
#ifndef POKESIM_C_H
#define POKESIM_C_H

#include <stddef.h>
#include <stdint.h>
#include <string.h>

#ifdef __cplusplus
extern "C" {
#endif

/* ---- Capacities. A battle that needs more stops with PS_ERR_LIMIT; it never writes past them. */
enum {
  PS_TEAM = 6,
  PS_MOVES = 4,
  PS_MAX_VOLATILES = 40, /* an estimate of the most that the rules let one Pokemon have; no compared battle had more than 6 */
  PS_MAX_SIDE_CONDS = 14,
  PS_MAX_SLOT_CONDS = 5,
  PS_MAX_PSEUDO = 8,
  PS_MAX_QUEUE = 14,
  PS_MAX_FAINTS = 6,
  PS_MAX_ATTACKERS = 16,
  PS_MAX_CHOICES = 16
};

/* ---- Results of a call. */
enum {
  PS_OK = 0,
  PS_ERR_FINISHED = 1,   /* the battle is over */
  PS_ERR_MISSING = 2,    /* a side that must choose gave no choice */
  PS_ERR_ILLEGAL = 3,    /* a choice that is not legal */
  PS_ERR_UNEXPECTED = 4, /* a choice from a side that is not asked */
  PS_ERR_TAPE = 5,       /* replay: the engine asked for another draw than the recorded one, or the recorded value is outside its range */
  PS_ERR_UNPORTED = 6,   /* a handler that is not ported yet; ps_error_detail is its N_ id */
  PS_ERR_LIMIT = 7,      /* a capacity above is too small; ps_error_detail is the line that found it */
  PS_ERR_INTERNAL = 8,   /* a state the engine cannot be in; ps_error_detail is the line that found it */
  PS_ERR_TEAM = 9,       /* a team that the engine cannot play; ps_error_detail is 10 * player + the set's position, or 10 * player + 6 for the team's size */
  PS_ERR_DRAW = 10,      /* inside a damage query only, which answers it with PS_DAMAGE_UNEXPECTED_DRAW */
  PS_ERR_ARGUMENT = 11   /* a count below zero */
};

/* ---- Chance. The generator is SplitMix64 as in System.Random.SplitMix; a tape replays recorded draws and checks the range and the value of each. */
typedef struct {
  int32_t lo, hi, value;
} ps_draw;

typedef struct {
  uint64_t seed, gamma;
  const ps_draw *tape; /* NULL: draw from the generator */
  uint32_t tape_len;
  uint32_t count;      /* draws made */
} ps_rng;

void ps_rng_seed(ps_rng *r, uint64_t seed); /* mkSMGen */
void ps_rng_replay(ps_rng *r, const ps_draw *tape, uint32_t len);
/* One draw: uniform in [lo, hi), where lo < hi, always one step of the generator. For callers that pick choices from the battle's own generator. It needs a seeded
 * generator (ps_rng_seed): it does not read a tape. */
int ps_rng_roll(ps_rng *r, int lo, int hi);

/* ---- The battle. */

/* The state of an effect: 'EffectState' of the reference. What a and b hold depends on the effect. */
typedef struct {
  int32_t a, b;
  int32_t order;
  int16_t duration;
  uint8_t id; /* the condition, where the state is an entry of a list */
  uint8_t has_target;
} ps_effect_state;

typedef struct {
  int16_t move;
  uint8_t pp, max_pp;
  uint8_t disabled, used;
} ps_move_slot;

typedef struct {
  int16_t damage, move;
  int8_t source;
  uint8_t numeric, this_turn, physical;
} ps_attacker;

typedef struct {
  int32_t stellar_boosted; /* Stellar: the types already boosted */
  int32_t speed;
  uint32_t hidden;       /* 'mtHidden': slots disabled in secret (the low byte), and what the request says */
  uint64_t heard[2];     /* the events that the status, the volatiles, the ability and the item listen to */
  ps_effect_state status_state, ability_state, item_state;
  int16_t species, base_species;
  int16_t hp, max_hp;
  uint16_t stats[5], base_stats[5];
  int16_t ability, base_ability, set_ability, item, last_item;
  int16_t last_move, last_move_used, active_turns, apparent_type;
  int16_t hurt_this_turn, times_attacked, active_move_actions;
  uint16_t forme_flags;
  int8_t boosts[7];
  int8_t last_move_used_type;
  int8_t type1, type2, added_type, tera_type;
  int8_t illusion;
  uint8_t level, gender, status;
  uint8_t switch_flag;   /* 0 none, 1 forced, 2 revive, 3 by a move (switch_move) */
  int16_t switch_move;
  uint8_t move_this_turn, move_last_turn, staleness, pending_staleness;
  uint8_t n_moves, n_base_moves, mimic_mask;
  uint8_t terastallized, fainted, faint_queued, active, force_switch, trapped;
  uint8_t shield_boost, sword_boost, bond_triggered, syrup_triggered;
  uint8_t newly_switched, stats_raised, stats_lowered, used_item, volatile_staleness, ate_berry, transformed, no_tera;
  uint8_t has_killer;    /* fainted: killer is the entry of 'attackedBy' made after it fainted, which it keeps off the field */
  ps_attacker killer;
  ps_move_slot moves[PS_MOVES], base_moves[PS_MOVES];
} ps_mon;

/* What a change of forme recomputes the stats from: 'SetSpread'. */
typedef struct {
  int16_t species;
  uint8_t points[6]; /* the IV plus a quarter of the EVs, by stat, HP first */
  uint8_t nature, has_recycle;
  uint16_t rest[3];  /* the IVs and the EVs modulo 4: with points, the set's own numbers, which the damage batch compares */
} ps_spread;

typedef struct {
  ps_mon mons[PS_TEAM];
  uint64_t conds_heard[2], slot_heard[2], reach[2];
  uint64_t volatile_ids[2]; /* the conditions in volatiles, one bit each */
  ps_effect_state volatiles[PS_MAX_VOLATILES]; /* of the Pokemon vol_owner */
  ps_effect_state conds[PS_MAX_SIDE_CONDS];
  ps_effect_state slot_conds[PS_MAX_SLOT_CONDS];
  ps_attacker attackers[PS_MAX_ATTACKERS];     /* 'attackedBy' of the Pokemon att_owner; of earlier turns only the entries that can still be read */
  ps_spread spreads[PS_TEAM];
  int16_t set_items[PS_TEAM];
  int8_t slots[PS_TEAM];                       /* the Pokemon (by original position) in each slot; slot 0 is the active one */
  uint8_t n_mons, left, has_active, tera_used;
  int16_t total_fainted;
  int8_t fainted_this_turn, fainted_last_turn;
  int8_t vol_owner, att_owner;
  uint8_t n_volatiles, n_conds, n_slot_conds, n_attackers;
  /* After ps_step, attackers[n_attackers .. n_attackers + n_forgotten) are the entries that the reference keeps and this engine does not need (their source still
   * active, this_turn cleared, oldest first): what the step's end of turn took out of the list. forgotten_before is how many of them are older than the older of two
   * kept entries, so that the reference's whole list can be put together again: f[0 .. forgotten_before), kept[0], f[forgotten_before ..), kept[1]; with one kept
   * entry all are before it. ps_step sets both to 0 when it starts, and so does whatever empties the list. ps_canon leaves them out: the reference has no such fields. */
  uint8_t n_forgotten, forgotten_before;
} ps_side;

typedef struct {
  int32_t priority, speed;
  int32_t arg;
  int16_t order, fractional, source;
  int8_t actor;
  uint8_t kind, prankster;
} ps_action;

typedef struct {
  int32_t effect;
  int8_t target, source;
} ps_faint;

typedef struct {
  int8_t user;
  uint8_t present, ignore_ability, has_sheer_force, external;
  int8_t type;
  int16_t move;
} ps_active_move;

typedef struct {
  int32_t turn, effect_order;
  uint8_t request; /* 0 none, 1 team preview, 2 move, 3 switch */
  uint8_t result;  /* 0 going on, 1 and 2 won by that player, 3 tie */
  uint8_t mid_turn;
  uint8_t n_queue, n_faints, n_pseudo, n_speed_order;
  int8_t speed_order[2];
  int16_t last_move, last_successful;
  int16_t weather, terrain;
  ps_active_move active_move;
  uint64_t field_heard[2];
  uint64_t heard[2];  /* the events that something in play or on the field listens to: both sides' reach and field_heard */
  uint64_t active_by[2][5][2]; /* the events of each side's active Pokemon by the handler's prefix, PFX_Own to PFX_Any */
  uint32_t in_play;   /* one bit for each Pokemon in play */
  ps_effect_state weather_state, terrain_state;
  ps_effect_state pseudo[PS_MAX_PSEUDO];
  ps_action queue[PS_MAX_QUEUE];
  ps_faint faints[PS_MAX_FAINTS];
  ps_side sides[2];
} ps_battle;

/* ---- Teams. Every id is the engine's (ps_ids.h). */
typedef struct {
  int16_t species, ability, item; /* item -1: none */
  int8_t gender;                  /* -1 unset (a draw decides where the species allows both), 0 male, 1 female, 2 none */
  int8_t tera_type;               /* -1 unset: the species' first type */
  uint8_t level, nature, shiny, n_moves;
  int16_t moves[PS_MOVES];
  uint8_t evs[6], ivs[6];         /* hp, atk, def, spa, spd, spe; an IV is at most 31 */
} ps_set;

typedef struct {
  int n;
  ps_set sets[PS_TEAM];
} ps_team;

/* ---- Choices: the kind in the low three bits, the argument above it. Slots and team positions count from 1. A team choice holds the whole order, three bits a
 * position, the lead lowest. */
typedef int32_t ps_choice;
enum { PS_CHOICE_NONE = 0, PS_CHOICE_TEAM = 1, PS_CHOICE_MOVE = 2, PS_CHOICE_MOVE_TERA = 3, PS_CHOICE_SWITCH = 4, PS_CHOICE_TESTFIGHT = 5 };
#define PS_CHOICE(kind, arg) ((ps_choice)((kind) + (arg) * 8))
#define PS_CHOICE_KIND(c) ((c) & 7)
#define PS_CHOICE_ARG(c) ((c) >> 3)

enum { PS_REQ_P1_WON = 1, PS_REQ_P2_WON = 2, PS_REQ_TIE = 3, PS_REQ_TEAM = 4, PS_REQ_MOVE = 5, PS_REQ_SWITCH = 6 };

/* ---- Calls. */
typedef struct ps_dex ps_dex;

/* The stack that a thread needs to call the library, with room for a caller of its own; a larger build (a sanitizer, no optimisation) needs more. PROGRESS.md has
 * how it was measured. */
enum { PS_STACK_BYTES = 256 * 1024 };

ps_dex *ps_dex_load(const char *path, char *error, size_t error_size); /* NULL, with a message in error, when the file is missing or not this build's */
void ps_dex_free(ps_dex *dx);
uint64_t ps_dex_hash(const ps_dex *dx);

/* PS_ERR_TEAM, before any draw, for an id out of range, or a species, move, ability or item that the engine does not support. Whether a team is legal in a format is not asked. */
int ps_battle_init(ps_battle *b, const ps_dex *dx, const ps_team *p1, const ps_team *p2, ps_rng *rng);
static inline void ps_battle_clone(ps_battle *to, const ps_battle *from) { memcpy(to, from, sizeof *to); }

/* What is asked now (PS_REQ_), and of which players. */
int ps_request(const ps_battle *b, int *p1, int *p2);
/* The legal choices of a player (0 or 1), in the reference's order; at most PS_MAX_CHOICES. Any other player has none, and need not struggle. At team preview it lists
 * one order for each lead (the others behind it in team order); ps_step accepts any order of the whole team, each position from 1 to the team's size once. */
int ps_legal_choices(const ps_battle *b, int player, ps_choice *out);
int ps_must_struggle(const ps_battle *b, int player);

/* Play the choices up to the next decision point. A choice outside ps_legal_choices is refused (PS_ERR_ILLEGAL), also where the player could not know: a switch
 * or a move that something hidden forbids. The reference says there what the player learns ('ChoiceRejected'); this call does not. At a move request one choice is legal and not
 * listed: PS_CHOICE_TESTFIGHT, for a Pokemon that is locked into its move or can only Struggle (at team preview, the orders that the list leaves out). On an error other than PS_ERR_FINISHED, MISSING, ILLEGAL and UNEXPECTED, which change nothing, the battle is
 * left part way and must be dropped. */
int ps_step(ps_battle *b, const ps_dex *dx, ps_choice p1, ps_choice p2, ps_rng *rng);
int ps_error_detail(void); /* of the last failed call on this thread: read it at once, a later call may overwrite or clear it */

static inline int ps_is_terminal(const ps_battle *b) { return b->result != 0; }
static inline int ps_winner(const ps_battle *b) { return b->result == 1 ? 0 : b->result == 2 ? 1 : -1; } /* -1: a tie, or not over */

/* ---- The damage query: Engine.DamageQuery of the reference, whose module comment says what runs and what the numbers mean. No call draws, allocates or changes
 * the battle, and any number of threads may ask about one battle and one dex. Each call copies the battle to its own stack (about 13 kB for a query, 20 kB for a batch). */

/* What a query and a cell of a batch answer. */
enum {
  PS_DAMAGE_OK = 0,
  PS_DAMAGE_NO_DAMAGE = 1,       /* a status move, or a move that fails before the hit */
  PS_DAMAGE_IMMUNE = 2,          /* the target is immune to the move's type */
  PS_DAMAGE_UNEXPECTED_DRAW = 3, /* the path makes another draw than the critical hit's and the damage roll's (Present, a speed tie of two handlers); in a batch also a replaced
                                  * Pokemon that has transformed or whose stats something rewrote */
  PS_DAMAGE_INVALID = 4,         /* the question makes no sense for this battle: ps_damage_out.reason */
  PS_DAMAGE_STAND_IN = 5,        /* batch only, as OK: the switch would have drawn, so the Pokemon that come in stand in the active slots as they were on the bench */
  PS_DAMAGE_ERROR = 6            /* the engine failed (PS_ERR_LIMIT, PS_ERR_INTERNAL): ps_error_detail, in a batch the last such cell's */
};
enum { /* ps_damage_out.reason */
  PS_INVALID_REQUEST = 1,  /* not at a decision point where both players choose a move */
  PS_INVALID_ACTIVE = 2,   /* an active Pokemon is missing or has fainted */
  PS_INVALID_SLOT = 3,     /* the attacker has no such move slot, or there is no such player */
  PS_INVALID_TERA = 4,     /* the attacker cannot Terastallize now */
  PS_INVALID_OGERPON = 5   /* its Terastallization has no effect (an Ogerpon with a Tera type that is none of its own) */
};
typedef struct {
  int32_t rolls[16];          /* by the value of the damage roll; of the critical hit where that is certain. The highest first, as long as the damage is below 65,536: from there on
                               * Showdown keeps the low 16 bits, and the sixteen start again from 0 somewhere (the strongest hits on a Pokemon of a low level);
                               * from a base damage of some hundred thousand on a product is cut to 32 bits too, and they are in no order */
  int32_t crit_rolls[16];     /* all 0 unless crit_num is 1 */
  int32_t crit_num, crit_den; /* the chance of a critical hit: 0/1 impossible, 1/1 certain */
  int32_t draw_lo, draw_hi;   /* UNEXPECTED_DRAW: the draw's range [lo, hi) */
  uint8_t status, reason;
} ps_damage_out;

/* The damage of the move in a slot (0 to 3) of the active Pokemon of player (0 or 1) against the other active Pokemon, as the first hit of the move, if it hit now; with tera, after the
 * attacker's Terastallization. A callback that gives less than 0 (Endeavor against a target with less HP than the user, a move that then fails) is damage of 0. The attacker may be locked into another move: the answer is the
 * hit that this one would make if it were chosen, in the state that the lock leaves, and it keeps what a use under a lock takes from the move of the lock (Moongeist Beam still ignores the target's ability). Returns out->status; every number that the status does not speak of is 0. ('damageQuery') */
int ps_damage_query(const ps_battle *b, const ps_dex *dx, int player, int move_slot, int tera, ps_damage_out *out);
/* The greatest and the least of ps_damage_out.rolls, in a fraction of the time; 0 unless it returns PS_DAMAGE_OK. ('damageRange') */
int ps_damage_range(const ps_battle *b, const ps_dex *dx, int player, int move_slot, int tera, int *high, int *low);

/* One question of a batch: a move of one Pokemon against a Pokemon of the other side, both by their place in the team, on the field or not. */
typedef struct { int8_t player, attacker, move_slot, defender, tera; } ps_damage_cell;
typedef struct {
  int32_t high, low; /* as ps_damage_range; 0 unless the status is OK or STAND_IN */
  int32_t status;
} ps_damage_cell_out;
/* Answers n cells ('damageBatch'), at any request. A Pokemon that is not on the field comes in first, by the engine's own switch on a copy; the state is made once for each pair that comes
 * in. A team that is not NULL replaces the sets of that side's Pokemon first ('replaceMember'); it needs a set for each. Returns PS_OK, or PS_ERR_TEAM with every cell INVALID,
 * or PS_ERR_ARGUMENT for n < 0, which writes nothing. */
int ps_damage_batch(const ps_battle *b, const ps_dex *dx, const ps_team *p1, const ps_team *p2, const ps_damage_cell *cells, int n, ps_damage_cell_out *out);

/* ---- The canonical state, for comparison: the sections of c-backend/oracle/Canon.hs, as integers. */
enum { PS_SECTIONS = 17, PS_SECTION_WORDS = 1024 };
/* Writes one section and returns its length; -1, for no such section or one longer than PS_SECTION_WORDS, of which nothing may be used. With labels, also the name of
 * each number. */
int ps_canon(const ps_battle *b, int section, int64_t *out, const char **labels);

#ifdef __cplusplus
}
#endif
#endif
