/* Reads ps_dex.bin, written by c-backend/oracle/Export.hs: a header, then tables of 32-bit integers. */
#include <stdio.h>
#include <stdlib.h>

#include "ps_internal.h"

extern const ps_native ps_natives[N_COUNT];

typedef struct { const int32_t *at; int rows, cols; } table;

static bool find(const uint32_t *data, size_t words, const char *name, int cols, table *t) {
  size_t at = 6;
  for (uint32_t i = 0; i < data[4]; i++) {
    if (at + 6 > words) return false;
    char n[17] = {0};
    memcpy(n, &data[at], 16);
    int rows = (int)data[at + 4], c = (int)data[at + 5];
    size_t size = (size_t)rows * (size_t)c;
    if (rows < 0 || c < 0 || at + 6 + size > words) return false;
    if (!strcmp(n, name)) {
      *t = (table){(const int32_t *)&data[at + 6], rows, c};
      return cols < 0 || c == cols;
    }
    at += 6 + size;
  }
  return false;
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
  for (int i = 0; i < e->n_boosts && i < 5; i++) {
    e->boosts[i].stat = (int8_t)r[ECOL_boosts + 2 * i];
    e->boosts[i].by = (int8_t)r[ECOL_boosts + 2 * i + 1];
  }
  for (int i = 0; i < e->n_handlers; i++) {
    const ps_handler *h = &handlers[e->handlers + i];
    e->events[h->event >> 6] |= 1ULL << (h->event & 63);
    e->by[h->prefix][h->event >> 6] |= 1ULL << (h->event & 63);
  }
}

static const char *build(ps_dex *dx, const uint32_t *data, size_t words) {
  table sp, mv, nat, chart, imm, tsym, eff, hnd, cnd, mef, sec, plate, metro, nsym, nmov, nab, nit, nfc;
  if (!find(data, words, "species", SCOL_COUNT, &sp) || !find(data, words, "moves", MCOL_COUNT, &mv) || !find(data, words, "natures", 2, &nat) ||
      !find(data, words, "typechart", TY_COUNT, &chart) || !find(data, words, "typeimmune", 9, &imm) || !find(data, words, "typesyms", 1, &tsym) ||
      !find(data, words, "effects", 28, &eff) || !find(data, words, "handlers", 11, &hnd) || !find(data, words, "ruleconds", 6, &cnd) ||
      !find(data, words, "moveeffects", 18, &mef) || !find(data, words, "secondaries", 5, &sec) || !find(data, words, "platetype", 1, &plate) ||
      !find(data, words, "metronome", 1, &metro) || !find(data, words, "n_syms", 12, &nsym) || !find(data, words, "n_moves", 12, &nmov) ||
      !find(data, words, "n_abilities", 12, &nab) || !find(data, words, "n_items", 12, &nit) || !find(data, words, "n_fields", 12, &nfc))
    return "a table is missing or has another shape";
  if (nsym.rows != SYM_COUNT || mv.rows != MV_COUNT + 1 || sp.rows != SP_COUNT || eff.rows != C_COUNT + AB_COUNT + IT_COUNT + FC_COUNT + MV_COUNT + 1)
    return "a table has another length than ps_ids.h says";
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
    if (r[0] > 8) return "a type is immune to more than eight things";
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
    for (int k = 0; k < r[3] && k < 7; k++) {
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
    if (m->secondaries_n > PS_MAX_SECONDARIES) return "a move has more secondaries than PS_MAX_SECONDARIES";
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

ps_dex *ps_dex_load(const char *path, char *error, size_t error_size) {
  const char *why = "cannot be read";
  ps_dex *dx = calloc(1, sizeof *dx);
  uint32_t *data = NULL;
  FILE *f = fopen(path, "rb");
  long size = -1;
  if (f && !fseek(f, 0, SEEK_END)) size = ftell(f);
  if (dx && size >= 24 && size % 4 == 0 && !fseek(f, 0, SEEK_SET) && (data = malloc((size_t)size)) && fread(data, 1, (size_t)size, f) == (size_t)size) {
    if (memcmp(data, "PSDX", 4) || data[1] != 1) why = "is not a ps_dex.bin of version 1";
    else if (data[2] != PS_DEX_HASH_LO || data[3] != PS_DEX_HASH_HI) why = "was exported from other data than ps_ids.h";
    else why = build(dx, data, (size_t)size / 4);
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
  uint32_t n = dx->data[4];
  size_t words = 6;
  for (uint32_t k = 0; k < n; k++) words += 6 + (size_t)dx->data[words + 4] * dx->data[words + 5];
  if (!find(dx->data, words, which, 12, &t) || i < 0 || i >= t.rows) return "?";
  return (const char *)(t.at + 12 * i);
}
