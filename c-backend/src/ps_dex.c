/* Reads ps_dex.bin, written by c-backend/oracle/Export.hs: a header of eight words, then tables of 32-bit integers.
 *
 * The header: "PSDX", version 2, the hash of the data (low, high: the identity that ps_ids.h carries), the number of tables, the bytes of the body, and the FNV-1a-64
 * of the body (low, high: against a damaged file). The engine indexes with what these tables hold and does arithmetic on it, so every count, span and id is checked
 * here, before anything is narrowed or used. */
#include <stdio.h>
#include <stdlib.h>

#include "ps_internal.h"

extern const ps_native ps_natives[N_COUNT];
static const uint64_t native_events[N_COUNT][2] = PS_NATIVE_EVENTS; /* the events that the data binds each native handler to */

enum { HEADER_WORDS = 8, ENTRY_WORDS = 6, NAME_BYTES = 48, MAX_BYTES = 1 << 26 };

typedef struct { const int32_t *at; int rows, cols; } table;

/* The table whose entry starts at word 'at' (at <= words): false when it does not end inside the file. *next is the word behind it. */
static bool table_at(const uint32_t *data, size_t words, size_t at, char name[17], table *t, size_t *next) {
  if (words - at < ENTRY_WORDS) return false;
  memcpy(name, &data[at], 16);
  name[16] = 0;
  uint32_t rows = data[at + 4], cols = data[at + 5];
  size_t room = words - at - ENTRY_WORDS;
  if (rows > INT32_MAX || cols > INT32_MAX || (cols && rows > room / cols)) return false; /* a product that cannot wrap */
  *t = (table){(const int32_t *)&data[at + ENTRY_WORDS], (int)rows, (int)cols};
  *next = at + ENTRY_WORDS + (size_t)rows * cols;
  return true;
}

static bool find(const uint32_t *data, size_t words, const char *which, int cols, table *t) {
  size_t at = HEADER_WORDS, next;
  char name[17];
  for (uint32_t i = 0; i < data[4]; i++, at = next) {
    if (!table_at(data, words, at, name, t, &next)) return false;
    if (!strcmp(name, which)) return t->cols == cols;
  }
  return false;
}

/* The tables end inside the file, nothing is behind the last one, and every name (the tables of twelve columns) ends in its row. */
static bool directory_ok(const uint32_t *data, size_t words) {
  size_t at = HEADER_WORDS, next;
  char name[17];
  table t;
  for (uint32_t i = 0; i < data[4]; i++, at = next) {
    if (!table_at(data, words, at, name, &t, &next)) return false;
    if (t.cols == NAME_BYTES / 4)
      for (int r = 0; r < t.rows; r++) if (!memchr(t.at + (size_t)r * t.cols, 0, NAME_BYTES)) return false;
  }
  return at == words;
}

/* ---- What each column may hold. A column without a range of its own here must fit what the engine stores it in. */
typedef struct { int32_t lo, hi; } range;
#define R_int8_t {INT8_MIN, INT8_MAX}
#define R_uint8_t {0, UINT8_MAX}
#define R_int16_t {INT16_MIN, INT16_MAX}
#define R_uint16_t {0, UINT16_MAX}
#define R_int32_t {INT32_MIN, INT32_MAX}
#define R_uint32_t {INT32_MIN, INT32_MAX}
#define R_bool {0, 1}
#define ANY {INT32_MIN, INT32_MAX}
#define FLAG {0, 1}
#define BELOW(n) {0, (n) - 1}
#define OR_NONE(n) {-1, (n) - 1}
/* bounds for the numbers that go into products and sums, far above what the data has */
enum { MOST_POWER = 1000, MOST_PP = 100, MOST_HITS = 10, MOST_ORDER = 1 << 24, MOST_FRACTION = 1 << 15, MOST_BOOST = 12, MOST_HP = 999, MOST_BASE = 255 };

static bool within(const table *t, const range *col) {
  for (int r = 0; r < t->rows; r++)
    for (int c = 0; c < t->cols; c++) {
      int32_t v = t->at[(size_t)r * t->cols + c];
      if (v < col[c].lo || v > col[c].hi) return false;
    }
  return true;
}
static bool in(int32_t v, int32_t lo, int32_t hi) { return v >= lo && v <= hi; }
static bool span(int32_t at, int32_t n, int rows) { return at >= 0 && n >= 0 && n <= rows && at <= rows - n; }

static bool species_ok(const table *t) {
  static const range col[SCOL_COUNT] = {
      [SCOL_type1] = BELOW(TY_COUNT), [SCOL_type2] = OR_NONE(TY_COUNT),
      /* a base stat may be 0 (MissingNo.'s Defense); nothing divides by one */
      [SCOL_hp] = {0, MOST_BASE}, [SCOL_atk] = {0, MOST_BASE}, [SCOL_def] = {0, MOST_BASE}, [SCOL_spa] = {0, MOST_BASE}, [SCOL_spd] = {0, MOST_BASE}, [SCOL_spe] = {0, MOST_BASE},
      [SCOL_gender] = {0, 3}, [SCOL_max_hp] = {0, MOST_HP}, [SCOL_supported] = FLAG, [SCOL_weight] = {0, INT16_MAX}, [SCOL_paradox] = FLAG,
      [SCOL_base_species] = BELOW(SP_COUNT), [SCOL_ability0] = OR_NONE(AB_COUNT), [SCOL_battle_only] = OR_NONE(SP_COUNT), [SCOL_nfe] = FLAG,
      [SCOL_trap_n] = {0, 3}, [SCOL_trap0] = OR_NONE(AB_COUNT), [SCOL_trap1] = OR_NONE(AB_COUNT), [SCOL_trap2] = OR_NONE(AB_COUNT)};
  return t->rows == SP_COUNT && within(t, col);
}

static bool moves_ok(const table *t, int effects, int secondaries) {
  range col[MCOL_COUNT] = {
#define X(type, field) [MCOL_##field] = R_##type,
      PS_MV_FIELDS(X)
#undef X
      [MCOL_secondaries] = ANY};
  col[MCOL_ix] = (range)OR_NONE(MV_COUNT);
  col[MCOL_sym] = (range)BELOW(SYM_COUNT);
  col[MCOL_type] = (range)OR_NONE(TY_COUNT);
  col[MCOL_power] = (range){0, MOST_POWER};
  col[MCOL_accuracy] = (range){-1, MOST_POWER};
  col[MCOL_damage] = (range){-1, MOST_POWER};
  col[MCOL_pp] = (range){0, MOST_PP};
  col[MCOL_hits] = (range){HITS_TWO_TO_FIVE, MOST_HITS};
  col[MCOL_target] = (range){0, T_NONE};
  col[MCOL_flung_item] = (range)OR_NONE(IT_COUNT);
  col[MCOL_source_effect] = (range)OR_NONE(MV_COUNT);
  /* a move in use fills these; the data has none */
  col[MCOL_ruined_atk] = col[MCOL_ruined_def] = col[MCOL_ruined_spa] = col[MCOL_ruined_spd] = (range){-1, -1};
  col[MCOL_total_damage] = (range){0, 0};
  col[MCOL_self_boost] = (range){-1, effects <= INT16_MAX ? effects - 1 : INT16_MAX};
  col[MCOL_secondaries_n] = (range){0, PS_MAX_SECONDARIES};
  col[MCOL_side_condition] = col[MCOL_weather] = col[MCOL_terrain] = col[MCOL_pseudo_weather] = col[MCOL_slot_condition] = (range)OR_NONE(FC_COUNT);
  col[MCOL_override_off_stat] = col[MCOL_override_def_stat] = (range)OR_NONE(5);
  col[MCOL_ohko] = (range){OHKO_NO, OHKO_IMMUNE_TYPE + TY_COUNT - 1};
  col[MCOL_own_volatile] = (range)OR_NONE(C_COUNT);
  if (t->rows != MV_COUNT + 1 || !within(t, col)) return false;
  for (int i = 0; i < t->rows; i++) {
    const int32_t *r = t->at + (size_t)i * t->cols;
    if (i < MV_COUNT && r[MCOL_ix] != i) return false;
    if (!span(r[MCOL_on_hit], r[MCOL_on_hit_n], effects) || !span(r[MCOL_self], r[MCOL_self_n], effects) || !span(r[MCOL_secondaries], r[MCOL_secondaries_n], secondaries)) return false;
    if (!r[MCOL_drain_n] != !r[MCOL_drain_d] || !r[MCOL_recoil_n] != !r[MCOL_recoil_d]) return false; /* a fraction or none */
  }
  return true;
}

static bool effects_ok(const table *t, int handlers) {
  range col[28] = {
      [ECOL_duration] = R_int16_t, [ECOL_handlers] = R_uint16_t, [ECOL_handlers_n] = R_uint8_t, [ECOL_supported] = FLAG, [ECOL_breakable] = FLAG, [ECOL_cant_suppress] = FLAG,
      [ECOL_fail_skill_swap] = FLAG, [ECOL_is_berry] = FLAG, [ECOL_ignore_klutz] = FLAG, [ECOL_suppress_weather] = FLAG, [ECOL_no_copy] = FLAG, [ECOL_flags] = ANY,
      [ECOL_sym] = BELOW(SYM_COUNT), [ECOL_fling_power] = {-1, MOST_POWER}, [ECOL_fling_status] = BELOW(SYM_COUNT), [ECOL_fling_volatile] = BELOW(SYM_COUNT),
      [ECOL_fling_effect] = FLAG, [ECOL_boosts_n] = {0, 5}};
  for (int i = 0; i < 5; i++) { col[ECOL_boosts + 2 * i] = (range){0, S_EVA}; col[ECOL_boosts + 2 * i + 1] = (range){-MOST_BOOST, MOST_BOOST}; }
  _Static_assert(ECOL_boosts + 2 * 5 == 28, "five item boosts end a row of effects");
  if (t->rows != C_COUNT + AB_COUNT + IT_COUNT + FC_COUNT + MV_COUNT + 1 || !within(t, col)) return false;
  for (int i = 0; i < t->rows; i++) {
    const int32_t *r = t->at + (size_t)i * t->cols;
    if (!span(r[ECOL_handlers], r[ECOL_handlers_n], handlers)) return false;
  }
  return true;
}

static bool handlers_ok(const table *t, int conds) {
  static const range col[11] = {BELOW(PFX_COUNT), BELOW(EV_COUNT), {-MOST_ORDER, MOST_ORDER}, {-MOST_ORDER, MOST_ORDER}, R_int8_t /* the collector's width */, FLAG,
                                {BODY_NONE, BODY_CONST}, ANY, ANY, R_uint16_t, R_uint8_t};
  if (t->rows > UINT16_MAX || !within(t, col)) return false;
  for (int i = 0; i < t->rows; i++) {
    const int32_t *r = t->at + (size_t)i * t->cols;
    int event = r[1], body = r[6], a = r[7], b = r[8];
    if (!span(r[9], r[10], conds)) return false;
    if (body == BODY_CHAIN && (!in(a, 0, 2 * MOST_FRACTION) || !in(b, 1, 2 * MOST_FRACTION))) return false;
    if (body == BODY_NATIVE && (!in(a, 0, N_COUNT - 1) || !ev_in(native_events[a], event))) return false;
    if (body == BODY_CONST) { /* a relay that carries no pointer */
      bool tag = a == R_NONE || a == R_BOOL || a == R_INT || a == R_TEXT || a == R_NULL || a == R_FUTURE || a == R_BOUNCE;
      if (!tag || (a == R_TEXT && !in(b, 0, SYM_COUNT - 1)) || (a == R_BOOL && !in(b, 0, 1)) || (a == R_INT && !in(b, -MOST_POWER, MOST_ORDER))) return false;
    }
  }
  return true;
}

static bool conds_ok(const table *t) {
  static const range col[6] = {{RC_MOVETYPE, RC_TERRAIN}, ANY, ANY, ANY, ANY, ANY};
  if (t->rows > UINT16_MAX || !within(t, col)) return false;
  for (int i = 0; i < t->rows; i++) {
    const int32_t *r = t->at + (size_t)i * t->cols;
    switch (r[0]) {
      case RC_MOVETYPE: if (!in(r[1], -1, TY_COUNT - 1)) return false; break;
      case RC_HP_AT_MOST: if (!in(r[1], 0, MOST_FRACTION) || !in(r[2], 1, MOST_FRACTION)) return false; break;
      default: /* a count, then that many field conditions */
        if (!in(r[1], 0, 4)) return false;
        for (int k = 2; k < 6; k++) if (!in(r[k], -1, FC_COUNT - 1)) return false;
    }
  }
  return true;
}

static bool moveeffects_ok(const table *t) {
  range col[18] = {{FX_HEAL, FX_OWNHITSIDE}, R_int16_t, R_int16_t, {0, 7}};
  for (int i = 0; i < 7; i++) { col[4 + 2 * i] = (range){0, S_EVA}; col[5 + 2 * i] = (range){-MOST_BOOST, MOST_BOOST}; }
  if (t->rows > UINT16_MAX - XFX_COUNT || !within(t, col)) return false;
  for (int i = 0; i < t->rows; i++) {
    const int32_t *r = t->at + (size_t)i * t->cols;
    if (r[0] == FX_STATUS && !in(r[1], SID_BRN, SID_SLP)) return false;
    if (r[0] == FX_HEAL && (r[1] < 0 || r[2] < 1)) return false;
  }
  return true;
}

static bool secondaries_ok(const table *t, int effects) {
  static const range col[5] = {R_int16_t, R_uint16_t, R_uint8_t, R_uint16_t, R_uint8_t};
  if (t->rows > UINT16_MAX || !within(t, col)) return false;
  for (int i = 0; i < t->rows; i++) {
    const int32_t *r = t->at + (size_t)i * t->cols;
    if (!span(r[1], r[2], effects) || !span(r[3], r[4], effects)) return false;
  }
  return true;
}

static bool typeimmune_ok(const table *t) {
  range col[9] = {{0, 8}};
  for (int k = 1; k < 9; k++) col[k] = (range)BELOW(SYM_COUNT);
  return t->rows == TY_COUNT && within(t, col);
}
static bool typechart_ok(const table *t) {
  range col[TY_COUNT];
  for (int k = 0; k < TY_COUNT; k++) col[k] = (range){0, 3};
  return t->rows == TY_COUNT && within(t, col);
}
/* A table of 'rows' rows (any number for -1) whose columns, one or two, are all in [lo, hi]. */
static bool ids_ok(const table *t, int rows, int32_t lo, int32_t hi) {
  range col[2] = {{lo, hi}, {lo, hi}};
  return (rows < 0 || t->rows == rows) && within(t, col);
}

static void load_effect(ps_effect *e, const int32_t *r, const ps_handler *handlers) {
  e->duration = (int16_t)r[ECOL_duration];
  e->handlers = (uint16_t)r[ECOL_handlers];
  e->n_handlers = (uint8_t)r[ECOL_handlers_n];
  e->supported = (uint8_t)r[ECOL_supported];
  e->breakable = (uint8_t)r[ECOL_breakable];
  e->cant_suppress = (uint8_t)r[ECOL_cant_suppress];
  e->fail_skill_swap = (uint8_t)r[ECOL_fail_skill_swap];
  e->is_berry = (uint8_t)r[ECOL_is_berry];
  e->ignore_klutz = (uint8_t)r[ECOL_ignore_klutz];
  e->suppress_weather = (uint8_t)r[ECOL_suppress_weather];
  e->no_copy = (uint8_t)r[ECOL_no_copy];
  e->flags = (uint32_t)r[ECOL_flags];
  e->sym = (uint16_t)r[ECOL_sym];
  e->fling_power = (int16_t)r[ECOL_fling_power];
  e->fling_status = (uint16_t)r[ECOL_fling_status];
  e->fling_volatile = (uint16_t)r[ECOL_fling_volatile];
  e->fling_effect = (uint8_t)r[ECOL_fling_effect];
  e->n_boosts = (uint8_t)r[ECOL_boosts_n];
  for (int i = 0; i < e->n_boosts; i++) {
    e->boosts[i].stat = (int8_t)r[ECOL_boosts + 2 * i];
    e->boosts[i].by = (int8_t)r[ECOL_boosts + 2 * i + 1];
  }
  for (int i = 0; i < e->n_handlers; i++) {
    const ps_handler *h = &handlers[e->handlers + i];
    e->events[h->event >> 6] |= 1ULL << (h->event & 63);
    e->by[h->prefix][h->event >> 6] |= 1ULL << (h->event & 63);
  }
}

/* The whole file is checked before the first entry is built. */
static const char *build(ps_dex *dx, const uint32_t *data, size_t words) {
  table sp, mv, nat, chart, imm, tsym, eff, hnd, cnd, mef, sec, plate, metro, nsym, nmov, nab, nit, nfc;
  if (!directory_ok(data, words)) return "has a table that does not fit the file";
  if (!find(data, words, "species", SCOL_COUNT, &sp) || !find(data, words, "moves", MCOL_COUNT, &mv) || !find(data, words, "natures", 2, &nat) ||
      !find(data, words, "typechart", TY_COUNT, &chart) || !find(data, words, "typeimmune", 9, &imm) || !find(data, words, "typesyms", 1, &tsym) ||
      !find(data, words, "effects", 28, &eff) || !find(data, words, "handlers", 11, &hnd) || !find(data, words, "ruleconds", 6, &cnd) ||
      !find(data, words, "moveeffects", 18, &mef) || !find(data, words, "secondaries", 5, &sec) || !find(data, words, "platetype", 1, &plate) ||
      !find(data, words, "metronome", 1, &metro) || !find(data, words, "n_syms", 12, &nsym) || !find(data, words, "n_moves", 12, &nmov) ||
      !find(data, words, "n_abilities", 12, &nab) || !find(data, words, "n_items", 12, &nit) || !find(data, words, "n_fields", 12, &nfc))
    return "a table is missing or has another shape";
  if (nsym.rows != SYM_COUNT || !species_ok(&sp) || !moves_ok(&mv, mef.rows, sec.rows) || !ids_ok(&nat, NAT_COUNT, -1, S_SPE) || !typechart_ok(&chart) ||
      !typeimmune_ok(&imm) || !ids_ok(&tsym, TY_COUNT, 0, SYM_COUNT - 1) || !effects_ok(&eff, hnd.rows) || !handlers_ok(&hnd, cnd.rows) || !conds_ok(&cnd) ||
      !moveeffects_ok(&mef) || !secondaries_ok(&sec, mef.rows) || !ids_ok(&plate, IT_COUNT, -1, TY_COUNT - 1) || !ids_ok(&metro, -1, 0, MV_COUNT - 1))
    return "has a count or an id that is out of range";
  dx->n_species = sp.rows;
  dx->n_moves = MV_COUNT;
  dx->n_effects = eff.rows;
  dx->n_handlers = hnd.rows;
  dx->ability0 = C_COUNT;
  dx->item0 = C_COUNT + AB_COUNT;
  dx->field0 = C_COUNT + AB_COUNT + IT_COUNT;
  dx->species = calloc((size_t)sp.rows, sizeof *dx->species);
  dx->moves = calloc((size_t)mv.rows, sizeof *dx->moves);
  dx->effects = calloc((size_t)eff.rows, sizeof *dx->effects);
  dx->handlers = calloc((size_t)hnd.rows, sizeof *dx->handlers);
  dx->conds = calloc((size_t)cnd.rows + 1, sizeof *dx->conds);
  dx->moveeffects = calloc((size_t)mef.rows + XFX_COUNT, sizeof *dx->moveeffects);
  dx->natures = calloc((size_t)nat.rows, sizeof *dx->natures);
  dx->n_natures = nat.rows;
  dx->plate_type = calloc((size_t)plate.rows, 1);
  dx->metronome = calloc((size_t)metro.rows + 1, sizeof *dx->metronome);
  dx->sym_move = calloc(SYM_COUNT, sizeof *dx->sym_move);
  if (!dx->species || !dx->moves || !dx->effects || !dx->handlers || !dx->conds || !dx->moveeffects || !dx->natures || !dx->plate_type || !dx->metronome || !dx->sym_move)
    return "out of memory";

  for (int i = 0; i < sp.rows; i++) {
    const int32_t *r = sp.at + i * sp.cols;
    ps_species *s = &dx->species[i];
    s->type1 = (int8_t)r[SCOL_type1];
    s->type2 = (int8_t)r[SCOL_type2];
    for (int k = 0; k < 6; k++) s->base[k] = (int16_t)r[SCOL_hp + k];
    s->gender = (uint8_t)r[SCOL_gender];
    s->max_hp = (int16_t)r[SCOL_max_hp];
    s->supported = (uint8_t)r[SCOL_supported];
    s->weight = (int16_t)r[SCOL_weight];
    s->paradox = (uint8_t)r[SCOL_paradox];
    s->base_species = (int16_t)r[SCOL_base_species];
    s->ability0 = (int16_t)r[SCOL_ability0];
    s->battle_only = (int16_t)r[SCOL_battle_only];
    s->nfe = (uint8_t)r[SCOL_nfe];
    s->n_traps = (uint8_t)r[SCOL_trap_n];
    for (int k = 0; k < 3; k++) s->traps[k] = (int16_t)r[SCOL_trap0 + k];
  }
  for (int i = 0; i < nat.rows; i++) {
    dx->natures[i][0] = (int8_t)nat.at[2 * i];
    dx->natures[i][1] = (int8_t)nat.at[2 * i + 1];
  }
  for (int d = 0; d < TY_COUNT; d++) {
    for (int a = 0; a < TY_COUNT; a++) dx->typechart[d][a] = (uint8_t)chart.at[d * TY_COUNT + a];
    const int32_t *r = imm.at + d * 9;
    dx->n_typeimmune[d] = (uint8_t)r[0];
    for (int k = 0; k < 8; k++) dx->typeimmune[d][k] = (uint16_t)r[1 + k];
    dx->type_syms[d] = (uint16_t)tsym.at[d];
  }
  for (int i = 0; i < cnd.rows; i++) memcpy(&dx->conds[i], cnd.at + 6 * i, 6 * sizeof(int32_t));
  for (int i = 0; i < hnd.rows; i++) {
    const int32_t *r = hnd.at + 11 * i;
    ps_handler *h = &dx->handlers[i];
    h->prefix = (uint8_t)r[0];
    h->event = (uint8_t)r[1];
    h->order = r[2] ? r[2] : INT32_MAX; /* 'absentLast' */
    h->priority = r[3];
    h->suborder = r[4];
    h->sub_default = (uint8_t)r[5];
    h->body = (uint8_t)r[6];
    h->a = r[7];
    h->b = r[8];
    h->conds = (uint16_t)r[9];
    h->n_conds = (uint8_t)r[10];
    if (h->body == BODY_NATIVE) h->fn = ps_natives[h->a];
  }
  for (int i = 0; i < eff.rows; i++) load_effect(&dx->effects[i], eff.at + i * eff.cols, dx->handlers);
  for (int i = 0; i < mef.rows; i++) {
    const int32_t *r = mef.at + 18 * i;
    ps_moveeffect *e = &dx->moveeffects[i];
    e->kind = (int8_t)r[0];
    e->a = (int16_t)r[1];
    e->b = (int16_t)r[2];
    e->n_boosts = (int8_t)r[3];
    for (int k = 0; k < r[3]; k++) {
      e->boosts[k].stat = (int8_t)r[4 + 2 * k];
      e->boosts[k].by = (int8_t)r[5 + 2 * k];
    }
  }
  static const ps_moveeffect extra[XFX_COUNT] = {
      [XFX_HEAL_QUARTER] = {.kind = FX_HEAL, .a = 1, .b = 4},
      [XFX_GROWTH_SUN] = {.kind = FX_BOOST, .n_boosts = 2, .boosts = {{S_ATK, 2}, {S_SPA, 2}}},
      [XFX_TERA_STELLAR] = {.kind = FX_BOOST, .n_boosts = 2, .boosts = {{S_ATK, -1}, {S_SPA, -1}}},
      [XFX_CURSE] = {.kind = FX_BOOST, .n_boosts = 3, .boosts = {{S_SPE, -1}, {S_ATK, 1}, {S_DEF, 1}}},
      [XFX_OWNHIT] = {.kind = FX_OWNHIT},
      [XFX_STATUS + SID_BRN] = {.kind = FX_STATUS, .a = SID_BRN},
      [XFX_STATUS + SID_PAR] = {.kind = FX_STATUS, .a = SID_PAR},
      [XFX_STATUS + SID_PSN] = {.kind = FX_STATUS, .a = SID_PSN},
      [XFX_STATUS + SID_TOX] = {.kind = FX_STATUS, .a = SID_TOX},
      [XFX_STATUS + SID_FRZ] = {.kind = FX_STATUS, .a = SID_FRZ},
      [XFX_STATUS + SID_SLP] = {.kind = FX_STATUS, .a = SID_SLP},
      [XFX_FLINCH] = {.kind = FX_FLINCH},
  };
  dx->fx_extra = mef.rows;
  memcpy(&dx->moveeffects[mef.rows], extra, sizeof extra);
  for (int i = 0; i < mv.rows; i++) {
    const int32_t *r = mv.at + i * mv.cols;
    ps_mv *m = &dx->moves[i];
#define X(t, f) m->f = (t)r[MCOL_##f];
    PS_MV_FIELDS(X)
#undef X
    m->effect = (int16_t)(dx->field0 + FC_COUNT + i);
    for (int k = 0; k < m->secondaries_n; k++) {
      const int32_t *q = sec.at + 5 * (r[MCOL_secondaries] + k);
      m->secondaries[k] = (ps_secondary){(int16_t)q[0], (uint16_t)q[1], (uint16_t)q[3], (uint8_t)q[2], (uint8_t)q[4]};
    }
  }
  for (int i = 0; i < plate.rows; i++) dx->plate_type[i] = (int8_t)plate.at[i];
  dx->n_metronome = metro.rows;
  for (int i = 0; i < metro.rows; i++) dx->metronome[i] = (int16_t)metro.at[i];
  for (int i = 0; i < SYM_COUNT; i++) dx->sym_move[i] = -1;
  for (int i = 0; i < MV_COUNT; i++) dx->sym_move[dx->moves[i].sym] = (int16_t)i;
  return NULL;
}

/* FNV-1a, 64 bit, as 'Export.hs' computes it. */
static uint64_t checksum(const unsigned char *at, size_t n) {
  uint64_t h = 14695981039346656037ULL;
  while (n--) h = (h ^ *at++) * 1099511628211ULL;
  return h;
}

ps_dex *ps_dex_load(const char *path, char *error, size_t error_size) {
  const char *why = "cannot be read";
  ps_dex *dx = calloc(1, sizeof *dx);
  uint32_t *data = NULL;
  FILE *f = fopen(path, "rb");
  long size = -1;
  if (f && !fseek(f, 0, SEEK_END)) size = ftell(f);
  if (dx && size >= 4 * HEADER_WORDS && size <= MAX_BYTES && size % 4 == 0 && !fseek(f, 0, SEEK_SET) && (data = malloc((size_t)size)) && fread(data, 1, (size_t)size, f) == (size_t)size) {
    size_t words = (size_t)size / 4, body = (size_t)size - 4 * HEADER_WORDS;
    uint64_t sum = (uint64_t)data[7] << 32 | data[6];
    if (memcmp(data, "PSDX", 4) || data[1] != 2) why = "is not a ps_dex.bin of version 2";
    else if (data[2] != PS_DEX_HASH_LO || data[3] != PS_DEX_HASH_HI) why = "was exported from other data than ps_ids.h";
    else if (data[5] != body || sum != checksum((const unsigned char *)(data + HEADER_WORDS), body)) why = "is damaged: its size or its checksum is wrong";
    else why = build(dx, data, words);
    dx->words = words;
  }
  if (f) fclose(f);
  if (!why) {
    dx->data = data;
    dx->hash = (uint64_t)data[3] << 32 | data[2];
    return dx;
  }
  if (error) snprintf(error, error_size, "%s %s", path, why);
  free(data);
  ps_dex_free(dx);
  return NULL;
}
void ps_dex_free(ps_dex *dx) {
  if (!dx) return;
  free(dx->species);
  free(dx->moves);
  free(dx->effects);
  free(dx->handlers);
  free(dx->conds);
  free(dx->moveeffects);
  free(dx->natures);
  free(dx->plate_type);
  free(dx->metronome);
  free(dx->sym_move);
  free(dx->data);
  free(dx);
}

uint64_t ps_dex_hash(const ps_dex *dx) { return dx->hash; }

/* The name of an entry of one of the name tables ("n_moves", "n_natives", ...), for messages; "?" when there is none. */
const char *ps_dex_name(const ps_dex *dx, const char *which, int i) {
  table t;
  if (!find(dx->data, dx->words, which, NAME_BYTES / 4, &t) || i < 0 || i >= t.rows) return "?";
  return (const char *)(t.at + (size_t)t.cols * i); /* ends in its row: 'directory_ok' */
}
