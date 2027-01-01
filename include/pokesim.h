/* pokesim.h: the C ABI of the poke-sim battle engine (Gen 9 OU singles, Pokemon Showdown 0.11.11 semantics).
 *
 * The one contract for C and for Python's cffi `cdef` (python/pokesim/_lib.py reads this file). docs/ffi.md describes it at length.
 *
 * Conventions
 *  - Every function returns int32_t, a status: 0 PS_OK, a positive PS_REJECTED_* (not an error), or a negative error.
 *    ps_exit and the *_free functions return nothing.
 *  - No Haskell exception crosses the boundary: an export catches it, keeps its message for ps_last_error, returns
 *    PS_ERR_INTERNAL and leaves the handle as it was. An internal error is an engine bug.
 *  - A call that returns an error other than PS_ERR_INTERNAL's own leaves the battle, its generator and its pending log unchanged.
 *  - Handles (ps_dex, ps_team, ps_battle, ps_parser) are opaque. A handle is not thread-safe: use it from one thread at a time. The
 *    library runs ONE Haskell runtime per process (see ps_init); prefer one process per actor.
 *  - ps_last_error is one message per process, not per thread.
 *  - Buffers: a call with `char *buf, size_t len, size_t *needed` always writes `needed` (the size in bytes, without the
 *    NUL of a text), and writes the bytes (and, for a text, a NUL, so a text needs needed+1 bytes of room) only when `len` is
 *    large enough; otherwise it returns PS_ERR_ARG and writes nothing else. Call once with len 0 (buf may be NULL) to size.
 *  - Integers in the binary log encoding are little-endian.
 */
#ifndef POKESIM_H
#define POKESIM_H

#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

#define PS_ABI_VERSION 7

/* ---- Status codes ---- */
#define PS_OK 0
/* The side's action was offered by its request but Showdown does not accept it (a switch out of a hidden trap, a move that
 * Imprison disables behind a request that shows it enabled). Not an error: no draws, nothing logged for the other side; the battle
 * differs only in that side's request (ps_request_json(player) has "update": true, and shows the trap or the disabled move) and
 * an `|error|[Unavailable choice] ...` line is pending in that player's channel (and the omniscient one) when logging is on.
 * That side must choose again; send the step again with a new action for it. The other side's action is not applied by the
 * rejected step and is not stored: send it again (Showdown keeps it; here the caller does), and it may be rejected on the next
 * step in its turn. When both sides' actions are offered but not accepted, the status names p1 first. */
#define PS_REJECTED_P1 1
#define PS_REJECTED_P2 2
/* ps_damage and ps_damage_batch (not errors: the battle is as it was; ps_damage writes nothing to `out`, ps_damage_batch has them in its rows): */
#define PS_DAMAGE_NONE 3        /* no damage: a status move, a move with no power in this use, a move that fails before the hit */
#define PS_DAMAGE_IMMUNE 4      /* the target is immune to the move's type */
#define PS_DAMAGE_UNSUPPORTED 5 /* the hit makes a random draw besides the critical hit and the damage roll (Present, Fickle Beam, ...); the reason is in ps_last_error */
#define PS_DAMAGE_INVALID 6     /* not a move decision point, an active Pokemon missing or fainted, no such move slot, or a Terastallization that cannot happen; the reason is in ps_last_error */
/* ps_damage_batch only, in a row of `out` (the others above are used there too, without a reason): the row has damage, as for PS_OK, but on the stand-in state (see ps_damage_batch). */
#define PS_DAMAGE_OK_STANDIN 7
#define PS_ERR_ILLEGAL (-1)    /* an action that the side's request does not offer (and the engine does not accept) */
#define PS_ERR_FINISHED (-2)   /* the battle is over */
#define PS_ERR_MISSING (-3)    /* a side that must choose was given -1 */
#define PS_ERR_UNEXPECTED (-4) /* a side that is not asked was given an action */
#define PS_ERR_ARG (-5)        /* bad index, NULL, bad length, buffer too small */
#define PS_ERR_PARSE (-6)      /* a team that is not valid JSON, or that the engine does not accept; a line of a known kind that ps_parser_feed cannot parse; a description that ps_battle_from_view or ps_battle_from_view_seeded refuses */
#define PS_ERR_READ_ONLY (-7)  /* ps_step, ps_step_team or ps_step_many on a battle made by ps_battle_from_view: it answers reads and queries, and does not step */
#define PS_ERR_INTERNAL (-100) /* an exception inside the engine: a bug */

/* ---- The action space (singles) ----
 * 0..3 Move 1..4; 4..7 MoveTera 1..4 (the move with Terastallization); 8..13 Switch 1..6 (a slot of the side's team in the
 * order the request lists it). -1 is "no choice": what a side that is not asked is given. Team preview has ps_step_team.
 * The client's `testfight` probe is not an action. */
#define PS_NUM_ACTIONS 14
#define PS_NO_ACTION (-1)

/* Channels of the log: the omniscient stream, a spectator, and each player's. */
#define PS_CHANNEL_OMNISCIENT 0
#define PS_CHANNEL_SPECTATOR 1
#define PS_CHANNEL_P1 2
#define PS_CHANNEL_P2 3

/* ps_request: out[0] kind */
#define PS_KIND_PREVIEW 0
#define PS_KIND_MOVE 1
#define PS_KIND_SWITCH 2
#define PS_KIND_FINISHED 3
/* ps_request: out[3] winner */
#define PS_WINNER_NONE 0
#define PS_WINNER_P1 1
#define PS_WINNER_P2 2
#define PS_WINNER_TIE 3

typedef struct ps_dex ps_dex;
typedef struct ps_team ps_team;
typedef struct ps_battle ps_battle;
typedef struct ps_parser ps_parser;

/* ---- The runtime ---- */

/* The ABI version this library implements (PS_ABI_VERSION). Needs no runtime: ask it before ps_init. */
int32_t ps_abi_version(void);

/* Start the Haskell runtime, once per process, before any other call. `rts_opts` are GHC RTS options as in `+RTS ... -RTS`
 * (for example "-A64m"), or NULL. The runtime is told not to install signal handlers. A second call is PS_OK and does nothing
 * (its options are ignored). After ps_exit the runtime cannot be started again: ps_init then returns PS_ERR_INTERNAL.
 *
 * Two ways the host process can still die, which no status reports: an invalid RTS option in `rts_opts` (or a bad `GHCRTS`
 * environment variable) makes ps_init print the runtime's usage and exit the process; and heap exhaustion under a `-M` limit makes
 * the runtime exit the process ("Heap exhausted"), it is not a Haskell exception. Pass options you have tried, and size `-M` with room. */
int32_t ps_init(const char *rts_opts);

/* Shut the runtime down. Free every handle first. Optional at process exit. */
void ps_exit(void);

/* The message of the last error in this process, NUL-terminated and truncated to `len` bytes including the NUL. */
int32_t ps_last_error(char *buf, size_t len);

/* ---- Data, teams, battles ---- */

/* Load the game data (the engine's data/gen9 directory). */
int32_t ps_dex_load(const char *dir, ps_dex **out);

/* A team from a Showdown PokemonSet JSON array of 1 to 6 sets (UTF-8, `len` bytes). PS_ERR_PARSE carries the message. */
int32_t ps_team_parse(ps_dex *dex, const char *json, size_t len, ps_team **out);

/* A battle at team preview. The roster (player names, nicknames from the teams) is fixed here; NULL names are "P1" and "P2",
 * and avatars and ratings are empty. The randomness is the engine's `Sample` generator seeded with `seed` (no Showdown seed
 * compatibility). Logging is off, but the messages of creation (the header, the players, the team sizes, the preview) are pending
 * so that ps_battle_set_logging(b, 1) right after creation gives a log from the first line; ps_battle_set_logging(b, 0) or
 * ps_log_clear drops them. */
int32_t ps_battle_new(ps_dex *dex, ps_team *p1, ps_team *p2, uint64_t seed, const char *name1, const char *name2, ps_battle **out);

/* A battle at a move decision point (or, for a description with "request": "switch", at the request to replace a fainted Pokemon), built from the description of one side's view of it (UTF-8 JSON, `len` bytes, version 1; docs/ffi.md, "A battle from a view"): both
 * sides' sets (one's own real ones; for the other side any sets the client gives, such as guesses) and the public state of the battle as a Showdown client sees it (turn, field,
 * HP, status, boosts, volatiles, conditions, item and ability as known, ...). It makes no random draw. The handle answers every read (ps_request, ps_request_json, the masks,
 * ps_damage, ps_damage_batch, ps_log_*) as a battle in that state would wherever the description carries what the answer depends on; a description leaves out what a client cannot
 * know, and the documented defaults stand in. ps_step, ps_step_team and ps_step_many on it return PS_ERR_READ_ONLY and change nothing; ps_battle_fork gives another handle of the same kind (ps_battle_from_view_seeded makes one that steps).
 * PS_ERR_PARSE, with the reason in ps_last_error, for a description that is not valid or that the engine cannot take (an unknown id or key, a version other than 1, a team and
 * a pokemon list of different sizes, a fainted active Pokemon, a Pokemon that has transformed or is under Illusion). The roster has the names "P1" and "P2". */
int32_t ps_battle_from_view(ps_dex *dex, const char *json, size_t len, ps_battle **out);

/* The same description (and the same refusals, with the reason in ps_last_error), as a battle that steps: a handle like one of ps_battle_new, whose generator is seeded with `seed` the way
 * ps_battle_new seeds its own. ps_step, ps_step_team, ps_step_many, ps_battle_fork and ps_battle_reseed work on it as on any battle; the log is empty and off (ps_battle_set_logging). It is a
 * battle in the state the description gives, played forward by the engine's own rules: what the description leaves out takes the documented defaults, which a played turn can read
 * (docs/ffi.md, "A battle from a view": "Playing a view forward"). A description of a request in the middle of a turn whose other side still has a move to run (`move_pending`) is refused with
 * PS_ERR_PARSE here, since the move that side queued is not in the description; ps_battle_from_view still takes it, to read. */
int32_t ps_battle_from_view_seeded(ps_dex *dex, const char *json, size_t len, uint64_t seed, ps_battle **out);

/* A copy of the battle in O(1): the generator, the log mode and the pending messages are copied. The two evolve independently,
 * and a fork stepped with the same actions as the original reaches the same state. */
int32_t ps_battle_fork(ps_battle *b, ps_battle **out);

/* Replace the generator (search branches that must diverge). */
int32_t ps_battle_reseed(ps_battle *b, uint64_t seed);

/* Log mode, off by default. Off: steps run without logging (the fast path). On: each step appends its messages to the pending list, from
 * the next step on. Turning it off drops the pending messages. */
int32_t ps_battle_set_logging(ps_battle *b, int32_t on);

/* The value of the `|t:|` lines of later steps (default 0): the library reads no clock. */
int32_t ps_battle_set_time(ps_battle *b, int64_t t);

/* ---- The decision point ---- */

/* out[0] kind (PS_KIND_*), out[1] 1 if p1 must choose, out[2] 1 if p2 must choose, out[3] winner (PS_WINNER_*; 0 until the end). */
int32_t ps_request(ps_battle *b, int32_t out[4]);

/* The player's (1 or 2) request as Showdown's JSON text: `{"active": [...], "side": {...}}`, `{"forceSwitch": [true], ...}`,
 * `{"teamPreview": true, ...}`, `{"wait": true, ...}`, or `null` once the battle is over. */
int32_t ps_request_json(ps_battle *b, int32_t player, char *buf, size_t len, size_t *needed);

/* The two masks of the action space (player 1 or 2; mask[i] is 1 when action i is available; both are all zero at team preview and
 * for a side that is not asked). They differ in who may use them:
 *  - ps_offered_mask: what the player's request offers. This is what a player sees, and what a bot playing under hidden
 *    information must choose from. An offered action can be rejected (PS_REJECTED_*).
 *  - ps_legal_mask: what the engine accepts (omniscient). For self-play and for search over known states, never for a bot's decision
 *    under hidden information: it leaks what the request hides (a trap, a disable by Imprison). */
int32_t ps_offered_mask(ps_battle *b, int32_t player, uint8_t mask[PS_NUM_ACTIONS]);
int32_t ps_legal_mask(ps_battle *b, int32_t player, uint8_t mask[PS_NUM_ACTIONS]);

/* ---- The damage query ---- */

/* The damage that `player`'s (1 or 2) active Pokemon's move in move slot `slot` (0 to 3) would deal to the foe's active Pokemon, if that hit
 * happened now, as the first hit of the move, for each of the 16 values of the damage roll, with and without a critical hit. With `tera` not 0 the
 * attacker Terastallizes first. It draws nothing and changes nothing: it runs on a copy of the battle (the generator and the log included).
 * Valid at a move decision point (ps_request kind PS_KIND_MOVE) with both active Pokemon present and not fainted, `slot` a move slot of the attacker
 * and, with `tera`, only while the attacker can Terastallize (a PS_DAMAGE_INVALID otherwise). It is the damage of the hit only: no accuracy, no
 * Protect or absorbing ability, no Substitute, no Focus Sash or Sturdy; the number is `getDamage`'s, before it is capped at the target's HP.
 *
 * Returns PS_OK and writes 34 integers to `out`: out[0..15] the damage for the roll draw 0..15 (the engine's own order: out[0] is the highest and the
 * list does not increase, as long as the damage is below 65,536, where Showdown's 16-bit truncation starts it again from 0, and no product of the formula passes 32 bits, which takes a base damage of some hundred thousand); out[16..31] the same for a critical hit, each -1 when no critical hit can happen; out[32], out[33] the chance of a critical
 * hit as numerator and denominator (1/24, 1/8, 1/2, 1/1 for a certain one, in which case out[0..15] are the damage of the critical hit; 0/1 for none).
 * Otherwise returns PS_DAMAGE_NONE, PS_DAMAGE_IMMUNE, PS_DAMAGE_UNSUPPORTED or PS_DAMAGE_INVALID and writes nothing (the last two leave their reason in
 * ps_last_error). A player other than 1 or 2, a slot outside 0..3 or a NULL `out` is PS_ERR_ARG. docs/ffi.md has the rest. */
int32_t ps_damage(ps_battle *b, int32_t player, int32_t slot, int32_t tera, int32_t *out);

/* The damage of many moves at once, for Pokemon that are on the field or not, optionally with a side's sets replaced. `cells` is `n` rows of 5 int32_t: the
 * attacker's player (1 or 2), its team index on its side (0 to 5: the order of the team handle the battle was made from, whatever the current order on the field),
 * the move slot (0 to 3), tera (0 or 1: the attacker Terastallizes first, as for ps_damage), and the defender's team index on the other side. `out` is `n` rows of 3
 * int32_t: a status, the greatest and the least damage of the 16 rolls, each without a critical hit (a hit that is certain to crit gives the critical hit's damage:
 * the greatest and the least of ps_damage's out[0..15]); the damage is 0 unless the status is PS_OK or PS_DAMAGE_OK_STANDIN.
 *
 * A status is PS_OK, PS_DAMAGE_OK_STANDIN, PS_DAMAGE_NONE, PS_DAMAGE_IMMUNE, PS_DAMAGE_UNSUPPORTED or PS_DAMAGE_INVALID, with the meanings of ps_damage's; there is no reason text for a
 * row. A bad cell (a player, index, slot or tera flag out of range, a Pokemon that has fainted, a Tera that cannot happen) is a PS_DAMAGE_INVALID row and does not fail the call or
 * change the other rows: each row is the answer to its cell alone. The call is valid at every request but the end of the battle (team preview and a switch request
 * included: every row is PS_DAMAGE_INVALID once the battle is over).
 *
 * `as_p1`, `as_p2`: NULL for the side as it is, or a team (ps_team_parse) with as many sets as the side has Pokemon (otherwise PS_ERR_ARG), whose set i replaces the set of the
 * side's Pokemon i: its nature, EVs, IVs and level (so its stats and maximum HP: the HP is the same fraction of the new maximum, and stays below it for a Pokemon below full), ability, item, Tera type (unless the Pokemon has
 * Terastallized) and moves. What the battle has made public stays: species and forme, HP as a fraction, status, stat stages, volatiles, types, Terastallization. An ability
 * changed in the battle (Skill Swap, Mummy, ...) stays; the set's item is the Pokemon's item, held or not. A Pokemon that has transformed on a replaced side gives PS_DAMAGE_UNSUPPORTED.
 *
 * A Pokemon that is not on the field comes in by the engine's own switch, on a copy, before its cells are read (the foe's Intimidate, a weather or terrain setter, an entry hazard,
 * a berry that acts on entry, Download, Protosynthesis with Booster Energy and the rest happen), as a turn makes its switches: the switch actions are sorted as the engine sorts a
 * turn's choices and run in the queue's order. Of two Pokemon that both come in at a move request the first one's entry effects act before the second comes in; two replacements come in
 * together. Where the defender comes in at a move request, or at a switch request with a move of the other side still queued (a pivot's), the hit is in the same turn (at that pivot's request
 * the entering Pokemon's own attacking cells are read in the turn as it stands too, although its hit would come next turn: an approximation). Where the attacker comes in at a move request, at team
 * preview (both are leads) and at a switch request with no move of the other side queued, it is the hit of the next turn: the engine's end of turn runs after the switch (at a move request with no residual
 * phase, at a switch request after everything still queued, a slow pivot's residual phase included), so per-turn state such as Stakeout's newly switched is the next turn's. A Pokemon that faints of the
 * hazards as it comes in, a switch that the entry itself forces (Eject Pack, Emergency Exit), a battle that ends, and an active Pokemon that the request replaces (fainted, or flagged to switch
 * out by a pivoting move, an Eject Button and the like: it leaves before any hit) give PS_DAMAGE_INVALID. A switch that would make a random draw (a speed tie) is not
 * run: the Pokemon are placed in the active slots as they are on the bench and no switch event or end of turn runs, and PS_DAMAGE_OK_STANDIN replaces PS_OK in the rows read there.
 * A Pokemon whose spread is replaced while the stats it stores are not its old spread's (Power Split, Guard Split, Speed Swap; Power Trick's swap is kept, but a forme change after it reads so too)
 * gives PS_DAMAGE_UNSUPPORTED.
 *
 * It draws nothing and changes nothing (the battle, the generator and the log are as they were). `n` of 0 writes nothing; a NULL `cells` or `out` with `n` above 0, or a negative `n`, is
 * PS_ERR_ARG. The hypothetical states have no referee: they are the engine's own formula and handlers on a state the engine builds as stated here (docs/ffi.md). */
int32_t ps_damage_batch(ps_battle *b, const ps_team *as_p1, const ps_team *as_p2, int32_t n, const int32_t *cells, int32_t *out);

/* ---- Stepping ---- */

/* One decision: the action of each side (-1 for a side that is not asked). Returns PS_OK, PS_REJECTED_P1 or PS_REJECTED_P2 (see
 * above), or an error that changes nothing. The battle steps with the dex it was created with; `dex` is only checked for NULL (it is
 * not dereferenced, so a dex already freed does no harm). */
int32_t ps_step(ps_dex *dex, ps_battle *b, int32_t a1, int32_t a2);

/* The team preview decision: each side's order, 1-based and a permutation of 1..n (the first is the lead); n of 0 is no choice.
 * Returns what ps_step returns. */
int32_t ps_step_team(ps_dex *dex, ps_battle *b, const int32_t *order1, size_t n1, const int32_t *order2, size_t n2);

/* ps_step over n battles, one status per battle in `status`. The return value is PS_OK, or PS_ERR_INTERNAL if one of them was, or
 * PS_ERR_ARG for a NULL array. */
int32_t ps_step_many(ps_dex *dex, ps_battle **bs, const int32_t *a1, const int32_t *a2, int32_t *status, size_t n);

/* ps_request, ps_offered_mask and ps_legal_mask over n battles into the caller's arrays (out: n x 4 int32_t; masks: n x
 * PS_NUM_ACTIONS bytes, row-major). A battle that fails leaves its row zero; the return value is the first error, or PS_OK. */
int32_t ps_request_many(ps_battle **bs, int32_t *out, size_t n);
int32_t ps_offered_mask_many(ps_battle **bs, int32_t player, uint8_t *masks, size_t n);
int32_t ps_legal_mask_many(ps_battle **bs, int32_t player, uint8_t *masks, size_t n);

/* ---- The log ---- */

/* The pending messages as a channel sees them, rendered as Showdown's lines byte for byte, joined by '\n', UTF-8. Channel 0
 * shows everything (exact HP); 1 a spectator's view, 2 and 3 a player's (exact HP for the player's own Pokemon, a percentage for the
 * foe's, and the player's own `|error|` and `|-hint|` lines). Nothing is removed by reading. */
int32_t ps_log_text(ps_battle *b, int32_t channel, char *buf, size_t len, size_t *needed);

/* The same messages, typed, in the binary encoding described by ps_msg_schema: u32 count, then each message. A message is a
 * constructor index (u16), then its fields in order; Int is an i64, Bool a u8, Text a u32 length and its UTF-8, a list a u32
 * count and its elements, Maybe a u8 tag (0 or 1) and the value; a nested sum is written the same way. No NUL. */
int32_t ps_log_binary(ps_battle *b, int32_t channel, uint8_t *buf, size_t len, size_t *needed);

/* Drop the pending messages (read every channel you want first). */
int32_t ps_log_clear(ps_battle *b);

/* A JSON description of every type of the binary encoding, derived from the engine's types, so a decoder can be written once, from
 * the schema: {"root": "Msg", "types": [{"name": ..., "constructors": [{"name": ..., "fields": [{"name": <selector or null>,
 * "type": "int" | "bool" | "text" | {"list": t} | {"maybe": t} | {"named": <type name>}}]}]}]}. A constructor's index is its position. */
int32_t ps_msg_schema(char *buf, size_t len, size_t *needed);

/* ---- The protocol parser ----
 * Showdown's lines from outside the engine (a live battle stream, a saved log) as the same typed messages that ps_log_binary gives. */

/* A parser of one channel's Showdown lines (`channel` is a PS_CHANNEL_*; it decides whether HP is read as exact or as a percentage, as in ps_log_text).
 * p1/p2: the team of a side whose team is known (its team order is the order of the team indices in the messages), or NULL for a side learned from
 * the log (team preview |poke| lines, then nicknames at first switch-in). The format is gen9ou. A known side's player info is empty until a |player| line gives it. */
int32_t ps_parser_new(ps_dex *dex, int32_t channel, ps_team *p1, ps_team *p2, ps_parser **out);

/* Parse `text` (text_len bytes of UTF-8: one or more lines separated by '\n'; a trailing '\r' on a line and empty lines are ignored) and write the
 * messages, in ps_log_binary's encoding, under the buffer rule (`needed` is written even when `len` is too small). All or nothing: the parser's
 * state advances only when the messages are written (`needed` is written only when the call returns PS_OK or PS_ERR_ARG for a buffer too small, not for PS_ERR_PARSE). A line of a known kind that does not parse is PS_ERR_PARSE with the 1-based line number
 * (empty lines count), the line and the reason in ps_last_error, and the state is unchanged. Lines of unknown kinds come back as the unknown
 * message carrying the line. */
int32_t ps_parser_feed(ps_parser *p, const char *text, size_t text_len, uint8_t *buf, size_t len, size_t *needed);

/* A copy of the parser in O(1); the two evolve independently. */
int32_t ps_parser_fork(ps_parser *p, ps_parser **out);

/* ---- The battle as numbers (pokesim_snapshot.h) ----
 * A flat, versioned, read-only image of a battle and the static tables that its ids index, for a reader that wants numbers instead of the
 * request and the log. pokesim_snapshot.h (a separate header, which this one does not include) has the layout: every offset and code as a #define. docs/ffi.md describes each word. */

/* The number of int32 words of a snapshot (PS_SNAP_WORDS). Needs no runtime. */
int32_t ps_snapshot_words(void);

/* Write the snapshot of the battle to out[0..n): n must be at least ps_snapshot_words(), else PS_ERR_ARG and nothing is written. It reads the
 * handle and changes nothing (a battle from a view works too). */
int32_t ps_battle_snapshot(ps_battle *b, int32_t *out, int32_t n);

/* A static table of the dex (a PS_DEX_* kind) as row-major int32 words. Returns the number of words of the table (>= 0), and writes them to
 * `out` only when n is at least that: call with out NULL and n 0 to size. A kind that is no table is PS_ERR_ARG. Each call builds the table
 * again: ask once and keep it. */
int32_t ps_dex_table(ps_dex *dex, int32_t kind, int32_t *out, int32_t n);

/* The toID name of an entry (a PS_DEXNAME_* kind and an id) as a NUL-terminated string. Returns the length in bytes without the NUL (>= 0),
 * and writes the name and the NUL to buf only when n is at least the length plus 1. A kind with no names, or an id outside its table, is PS_ERR_ARG. */
int32_t ps_dex_name(ps_dex *dex, int32_t kind, int32_t id, char *buf, int32_t n);

/* ---- Debugging ---- */

/* `show` of the battle state: full information; for debugging and tests only. */
int32_t ps_battle_debug(ps_battle *b, char *buf, size_t len, size_t *needed);

/* ---- Freeing: a NULL handle is a no-op ---- */
void ps_dex_free(ps_dex *dex);
void ps_team_free(ps_team *team);
void ps_battle_free(ps_battle *b);
void ps_parser_free(ps_parser *p);

#ifdef __cplusplus
}
#endif

#endif
