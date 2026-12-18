/* pokesim_snapshot.h: the layout of the battle snapshot of poke-sim (ps_battle_snapshot, ps_snapshot_words) and the codes of the static
 * dex tables (ps_dex_table, ps_dex_name). Every offset is a #define so that a C reader never hard-codes a number; the Haskell module
 * Engine.Snapshot defines the same names (`snapshotLayout`), and a test compares the two. docs/ffi.md describes each word.
 *
 * The snapshot is a flat array of PS_SNAP_WORDS int32 words, read-only: a header, then side 1 at PS_SNAP_SIDE1 and side 2 at
 * PS_SNAP_SIDE2. A side is PS_SNAP_SIDE_WORDS words: side fields, then six Pokemon blocks of PS_SNAP_MON_WORDS words in team (original)
 * order, from PS_SNAP_S_MONS. Offsets named PS_SNAP_H_* are from the start of the snapshot, PS_SNAP_S_* from the start of a side block and
 * PS_SNAP_M_* from the start of a Pokemon block. Ids are the engine's own (species, move, item, ability, type, condition and field-condition
 * tables of the dex); -1 means none unless a word says otherwise. A list with a capacity keeps the engine's insertion order; entries past
 * the capacity are dropped and the count word holds the true count. A list entry is PS_SNAP_ENTRY_WORDS words: id, duration, esA, esB (the
 * effect's state; esA is the layers of a hazard, the toxic stage, a substitute's hp, ...). Unused entries have id -1 and 0s.
 * Words described as reserved are 0. */
#ifndef POKESIM_SNAPSHOT_H
#define POKESIM_SNAPSHOT_H

/* ---- Shape ---- */
#define PS_SNAP_VERSION                 1  /* the layout version, word 0 of a snapshot */
#define PS_SNAP_WORDS                   1552  /* int32 words in a snapshot (6,208 bytes) */
#define PS_SNAP_HEADER_WORDS            48
#define PS_SNAP_SIDE_WORDS              752  /* 80 side words + 6 Pokemon blocks */
#define PS_SNAP_MON_WORDS               112
#define PS_SNAP_ENTRY_WORDS             4
#define PS_SNAP_SIDE1                   48  /* offset of side 1 */
#define PS_SNAP_SIDE2                   800  /* offset of side 2 */

/* ---- Header (from the start of the snapshot) ---- */
#define PS_SNAP_H_VERSION               0
#define PS_SNAP_H_TURN                  1  /* battle turn */
#define PS_SNAP_H_MID_TURN              2  /* 0/1: a decision inside a turn (a forced switch) */
#define PS_SNAP_H_REQUEST               3  /* PS_SNAP_REQ_* */
#define PS_SNAP_H_ASKED_P1              4  /* 0/1: the request asks side 1 to choose */
#define PS_SNAP_H_ASKED_P2              5  /* 0/1 */
#define PS_SNAP_H_RESULT                6  /* PS_SNAP_RESULT_* */
#define PS_SNAP_H_WEATHER               7  /* field-condition id, -1 none */
#define PS_SNAP_H_WEATHER_DURATION      8  /* its duration (0 none) */
#define PS_SNAP_H_TERRAIN               9  /* field-condition id, -1 none */
#define PS_SNAP_H_TERRAIN_DURATION      10
#define PS_SNAP_H_PSEUDO_COUNT          11  /* true number of pseudo-weathers */
#define PS_SNAP_H_PSEUDO                16  /* entries of PS_SNAP_ENTRY_WORDS words, field-condition ids */
#define PS_SNAP_PSEUDO_CAP              8  /* capacity */

/* PS_SNAP_H_REQUEST */
#define PS_SNAP_REQ_NONE 0      /* the battle is over */
#define PS_SNAP_REQ_PREVIEW 1
#define PS_SNAP_REQ_MOVE 2
#define PS_SNAP_REQ_SWITCH 3
/* PS_SNAP_H_RESULT */
#define PS_SNAP_RESULT_ONGOING 0
#define PS_SNAP_RESULT_P1 1
#define PS_SNAP_RESULT_P2 2
#define PS_SNAP_RESULT_TIE 3

/* ---- Side (from the start of a side block) ---- */
#define PS_SNAP_S_ACTIVE                0  /* team index of the active Pokemon, -1 before the lead is out */
#define PS_SNAP_S_SLOTS                 1  /* 6 words: the team index in each slot (slot 0 is the active Pokemon), -1 past the team */
#define PS_SNAP_S_LEFT                  7  /* Pokemon not fainted */
#define PS_SNAP_S_TERA_USED             8  /* 0/1 */
#define PS_SNAP_S_TOTAL_FAINTED         9
#define PS_SNAP_S_FAINTED_LAST_TURN     10  /* team index, -1 none */
#define PS_SNAP_S_COND_COUNT            11  /* true number of side conditions */
#define PS_SNAP_S_SLOT_COND_COUNT       12  /* true number of slot conditions (Wish, Healing Wish, Future Sight) */
#define PS_SNAP_S_CONDS                 16  /* entries, field-condition ids; esA is the layers of a hazard */
#define PS_SNAP_S_COND_CAP              12
#define PS_SNAP_S_SLOT_CONDS            64  /* entries, field-condition ids */
#define PS_SNAP_S_SLOT_COND_CAP         4
#define PS_SNAP_S_MONS                  80  /* 6 Pokemon blocks, in team order */

/* ---- Pokemon (from the start of a Pokemon block; a block past the team has species -1) ---- */
#define PS_SNAP_M_SPECIES               0
#define PS_SNAP_M_BASE_SPECIES          1
#define PS_SNAP_M_LEVEL                 2
#define PS_SNAP_M_GENDER                3  /* 0 none, 1 male, 2 female */
#define PS_SNAP_M_HP                    4
#define PS_SNAP_M_MAX_HP                5
#define PS_SNAP_M_STATUS                6  /* PS_SNAP_STATUS_*; 0 for a fainted Pokemon (see PS_SNAP_M_FAINTED) */
#define PS_SNAP_M_STATUS_DURATION       7  /* the status state's duration, esA (toxic stage, sleep turns) and esB; 0 when there is no status */
#define PS_SNAP_M_STATUS_A              8
#define PS_SNAP_M_STATUS_B              9
#define PS_SNAP_M_FAINTED               10  /* 0/1 */
#define PS_SNAP_M_ACTIVE                11  /* 0/1: on the field */
#define PS_SNAP_M_ACTIVE_TURNS          12  /* turns on the field */
#define PS_SNAP_M_TRAPPED               13  /* 0/1: the active Pokemon's request would say trapped (a lock, or a trap while a member can switch in); 0 for the others */
#define PS_SNAP_M_TERASTALLIZED         14  /* 0/1 */
#define PS_SNAP_M_TERA_TYPE             15  /* type id */
#define PS_SNAP_M_TYPES                 16  /* 3 words: the current types (type ids; -1 none, -2 the ??? type) */
#define PS_SNAP_M_ITEM                  19  /* item id, -1 none */
#define PS_SNAP_M_ABILITY               20
#define PS_SNAP_M_BASE_ABILITY          21
#define PS_SNAP_M_LAST_MOVE             22  /* move id, -1 none */
#define PS_SNAP_M_ITEM_A                23  /* the item state's esA (Booster Energy started, ...) */
#define PS_SNAP_M_STATS                 24  /* 5 words: atk, def, spa, spd, spe, unboosted */
#define PS_SNAP_M_SPEED                 29  /* the cached speed that the turn order sorts by */
#define PS_SNAP_M_BOOSTS                30  /* 7 words: atk, def, spa, spd, spe, accuracy, evasion stages */
#define PS_SNAP_M_MOVE_COUNT            37  /* number of move slots */
#define PS_SNAP_M_MOVES                 38  /* slots of PS_SNAP_M_MOVE_WORDS words: move id, pp, max pp, disabled 0/1, used 0/1; unused slots: -1, 0, 0, 0, 0 */
#define PS_SNAP_M_MOVE_WORDS            5
#define PS_SNAP_M_MOVE_CAP              4
#define PS_SNAP_M_VOLATILE_COUNT        58  /* true number of volatiles */
#define PS_SNAP_M_SUBSTITUTE_HP         59  /* the substitute's hp, 0 if none */
#define PS_SNAP_M_VOLATILES             64  /* entries; the id is the dex condition-table index */
#define PS_SNAP_M_VOLATILE_CAP          12

/* PS_SNAP_M_STATUS */
#define PS_SNAP_STATUS_NONE 0
#define PS_SNAP_STATUS_BRN 1
#define PS_SNAP_STATUS_PAR 2
#define PS_SNAP_STATUS_PSN 3
#define PS_SNAP_STATUS_TOX 4
#define PS_SNAP_STATUS_FRZ 5
#define PS_SNAP_STATUS_SLP 6

/* ---- Static dex tables: ps_dex_table kinds, int32 row-major; the first call with n too small returns the words needed ---- */
#define PS_DEX_COUNTS                   0  /* 1 row: species, moves, items, abilities, types, conditions, field conditions, natures */
#define PS_DEX_SPECIES                  1  /* species rows: base hp, atk, def, spa, spd, spe, type 1, type 2 (-1 none), weight (tenths of a kg), base species id, supported */
#define PS_DEX_MOVES                    2  /* move rows: power, accuracy (-1 never misses), priority, category (0 physical, 1 special, 2 status), type, pp, crit ratio, flags (bits PS_MOVE_FLAG_*), target code, drain num, drain den, recoil num, recoil den, fewest hits, most hits, supported */
#define PS_DEX_TYPE_CHART               3  /* types x types: the engine's code for (defender row, attacker column): 0 neutral, 1 super effective, 2 resisted, 3 immune */
#define PS_DEX_ITEMS                    4  /* item rows: supported, fling power (0 when it cannot be flung) */
#define PS_DEX_ABILITIES                5  /* ability rows: supported */
/* Columns of the PS_DEX_COUNTS row (the number of entries of each table) */
#define PS_DEX_COUNTS_COLS              8
#define PS_DEX_COUNT_SPECIES            0
#define PS_DEX_COUNT_MOVES              1
#define PS_DEX_COUNT_ITEMS              2
#define PS_DEX_COUNT_ABILITIES          3
#define PS_DEX_COUNT_TYPES              4
#define PS_DEX_COUNT_CONDS              5
#define PS_DEX_COUNT_FIELD_CONDS        6
#define PS_DEX_COUNT_NATURES            7

/* Columns of a PS_DEX_SPECIES row */
#define PS_DEX_SPECIES_COLS             11
#define PS_DEX_SPECIES_BASE_HP          0
#define PS_DEX_SPECIES_BASE_ATK         1
#define PS_DEX_SPECIES_BASE_DEF         2
#define PS_DEX_SPECIES_BASE_SPA         3
#define PS_DEX_SPECIES_BASE_SPD         4
#define PS_DEX_SPECIES_BASE_SPE         5
#define PS_DEX_SPECIES_TYPE1            6
#define PS_DEX_SPECIES_TYPE2            7
#define PS_DEX_SPECIES_WEIGHT           8
#define PS_DEX_SPECIES_BASE_SPECIES     9
#define PS_DEX_SPECIES_SUPPORTED        10

/* Columns of a PS_DEX_MOVES row (PS_MOVE_PHYSICAL.. are the values of the category column) */
#define PS_DEX_MOVES_COLS               16
#define PS_DEX_MOVE_POWER               0
#define PS_DEX_MOVE_ACCURACY            1
#define PS_DEX_MOVE_PRIORITY            2
#define PS_DEX_MOVE_CATEGORY            3
#define PS_DEX_MOVE_TYPE                4
#define PS_DEX_MOVE_PP                  5
#define PS_DEX_MOVE_CRIT_RATIO          6
#define PS_DEX_MOVE_FLAGS               7
#define PS_DEX_MOVE_TARGET              8
#define PS_DEX_MOVE_DRAIN_NUM           9
#define PS_DEX_MOVE_DRAIN_DEN           10
#define PS_DEX_MOVE_RECOIL_NUM          11
#define PS_DEX_MOVE_RECOIL_DEN          12
#define PS_DEX_MOVE_HITS_MIN            13
#define PS_DEX_MOVE_HITS_MAX            14
#define PS_DEX_MOVE_SUPPORTED           15
#define PS_MOVE_PHYSICAL                0
#define PS_MOVE_SPECIAL                 1
#define PS_MOVE_STATUS                  2

/* Columns of a PS_DEX_ITEMS row, and of a PS_DEX_ABILITIES row */
#define PS_DEX_ITEMS_COLS               2
#define PS_DEX_ITEM_SUPPORTED           0
#define PS_DEX_ITEM_FLING_POWER         1
#define PS_DEX_ABILITIES_COLS           1
#define PS_DEX_ABILITY_SUPPORTED        0

/* ps_dex_name kinds (the toID name of an entry) */
#define PS_DEXNAME_SPECIES              1
#define PS_DEXNAME_MOVES                2
#define PS_DEXNAME_ITEMS                3
#define PS_DEXNAME_ABILITIES            4
#define PS_DEXNAME_TYPES                5
#define PS_DEXNAME_CONDS                6
#define PS_DEXNAME_FIELD_CONDS          7
#define PS_DEXNAME_NATURES              8

/* Move flag bits of a PS_DEX_MOVES row */
#define PS_MOVE_FLAG_CONTACT            0
#define PS_MOVE_FLAG_PROTECT            1
#define PS_MOVE_FLAG_SOUND              2
#define PS_MOVE_FLAG_BULLET             3
#define PS_MOVE_FLAG_SLICING            4
#define PS_MOVE_FLAG_POWDER             5
#define PS_MOVE_FLAG_SELF_SWITCH        6
#define PS_MOVE_FLAG_FORCE_SWITCH       7
#define PS_MOVE_FLAG_HEALS              8
#define PS_MOVE_FLAG_SIDE_CONDITION     9
#define PS_MOVE_FLAG_WEATHER            10
#define PS_MOVE_FLAG_TERRAIN            11
#define PS_MOVE_FLAG_SELF_BOOST         12
#define PS_MOVE_FLAG_BREAKS_PROTECT     13
#define PS_MOVE_FLAG_BYPASS_SUBSTITUTE  14
#define PS_MOVE_FLAG_REFLECTABLE        15

/* Move target codes (the index of Showdown's `target`): 0 normal, 1 self, 2 allAdjacentFoes, 3 adjacentFoe, 4 any, 5 all, 6 allAdjacent, 7 allySide,
 * 8 randomNormal, 9 adjacentAlly, 10 scripted, 11 allies, 12 foeSide, 13 allyTeam, 14 adjacentAllyOrSelf; -1 for another. */

#endif
