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
  PS_ERR_TAPE = 5,       /* replay: the engine asked for another draw than the recorded one */
  PS_ERR_UNPORTED = 6,   /* a handler that is not ported yet; ps_error_detail is its N_ id */
  PS_ERR_LIMIT = 7,      /* a capacity above is too small; ps_error_detail is the line that found it */
  PS_ERR_INTERNAL = 8,   /* a state the engine cannot be in; ps_error_detail is the line that found it */
  PS_ERR_TEAM = 9        /* a team that the engine cannot play; ps_error_detail is 10 * player + the set's position, or 10 * player + 6 for the team's size */
};

/* ---- Chance. The generator is SplitMix64 as in System.Random.SplitMix; a tape replays recorded draws and checks the range of each. */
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
/* One draw: uniform in [lo, hi), always one step of the generator. For callers that pick choices from the battle's own generator. */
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
  uint8_t evs[6], ivs[6];         /* hp, atk, def, spa, spd, spe */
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

ps_dex *ps_dex_load(const char *path, char *error, size_t error_size); /* NULL, with a message in error, when the file is missing or not this build's */
void ps_dex_free(ps_dex *dx);
uint64_t ps_dex_hash(const ps_dex *dx);

/* PS_ERR_TEAM, before any draw, for an id out of range, or a species, move, ability or item that the engine does not support. Whether a team is legal in a format is not asked. */
int ps_battle_init(ps_battle *b, const ps_dex *dx, const ps_team *p1, const ps_team *p2, ps_rng *rng);
static inline void ps_battle_clone(ps_battle *to, const ps_battle *from) { memcpy(to, from, sizeof *to); }

/* What is asked now (PS_REQ_), and of which players. */
int ps_request(const ps_battle *b, int *p1, int *p2);
/* The legal choices of a player (0 or 1), in the reference's order; at most PS_MAX_CHOICES. */
int ps_legal_choices(const ps_battle *b, int player, ps_choice *out);
int ps_must_struggle(const ps_battle *b, int player);

/* Play the choices up to the next decision point. A choice outside ps_legal_choices is refused (PS_ERR_ILLEGAL), also where the player could not know: a switch
 * or a move that something hidden forbids. The reference says there what the player learns ('ChoiceRejected'); this call does not. One choice is legal and not
 * listed: PS_CHOICE_TESTFIGHT, for a Pokemon that is locked into its move or can only Struggle. On an error other than PS_ERR_FINISHED, MISSING, ILLEGAL and UNEXPECTED, which change nothing, the battle is
 * left part way and must be dropped. */
int ps_step(ps_battle *b, const ps_dex *dx, ps_choice p1, ps_choice p2, ps_rng *rng);
int ps_error_detail(void); /* of the last failed call on this thread */

static inline int ps_is_terminal(const ps_battle *b) { return b->result != 0; }
static inline int ps_winner(const ps_battle *b) { return b->result == 1 ? 0 : b->result == 2 ? 1 : -1; } /* -1: a tie, or not over */

/* ---- The canonical state, for comparison: the sections of c-backend/oracle/Canon.hs, as integers. */
enum { PS_SECTIONS = 17, PS_SECTION_WORDS = 1024 };
/* Writes one section and returns its length. With labels, also the name of each number. */
int ps_canon(const ps_battle *b, int section, int64_t *out, const char **labels);

#ifdef __cplusplus
}
#endif
#endif
