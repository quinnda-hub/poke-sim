/* The loader against files that the exporter did not write: cut short, with a header word changed, with a number of the body changed and the size and the
 * checksum made right again, and with each kind of id out of its range. A file is refused, or it gives a dex that battles and questions can be run on without a
 * report of the sanitizers, which this is meant to be built with. A battle may end in an error code.
 *
 *   ps_dex_test DEX TEAMS SCRATCH [CASES [SEED]]    TEAMS: a PSCO stream; SCRATCH: a file to write the changed copies to; CASES random changes */
#define _POSIX_C_SOURCE 200809L
#include "psco.h"

const char *ps_dex_name(const ps_dex *dx, const char *which, int i);

enum { HEADER = 8, PAIRS = 64 };
static const uint64_t native_events[N_COUNT][2] = PS_NATIVE_EVENTS;
static uint32_t *original, *copy;
static size_t bytes, words;
static const char *scratch;
static ps_team teams[PAIRS][2];
static int n_pairs, failed;
static long refused, loaded, steps;
#define CHECK(ok) do { if (!(ok)) { printf("%s:%d: %s\n", __FILE__, __LINE__, #ok); failed++; } } while (0)

/* The size and the checksum that the header of a file of n bytes must have. */
static void seal(uint32_t *d, size_t n) {
  uint64_t h = 14695981039346656037ULL;
  for (size_t i = 4 * HEADER; i < n; i++) h = (h ^ ((const unsigned char *)d)[i]) * 1099511628211ULL;
  d[5] = (uint32_t)(n - 4 * HEADER);
  d[6] = (uint32_t)h;
  d[7] = (uint32_t)(h >> 32);
}
static ps_dex *load(const uint32_t *d, size_t n) {
  char error[256];
  FILE *f = fopen(scratch, "wb");
  if (!f || fwrite(d, 1, n, f) != n || fclose(f)) die("cannot write the scratch file");
  ps_dex *dx = ps_dex_load(scratch, error, sizeof error);
  if (dx) loaded++;
  else refused++;
  return dx;
}
static bool refuses(const uint32_t *d, size_t n) {
  ps_dex *dx = load(d, n);
  bool refused = !dx;
  ps_dex_free(dx);
  return refused;
}

static void use(const ps_dex *dx, ps_rng *r) {
  static ps_battle b;
  static int64_t v[PS_SECTION_WORDS];
  static const char *const kinds[] = {"n_species", "n_moves", "n_abilities", "n_items", "n_natives", "n_syms", "species", "nothing"};
  for (size_t k = 0; k < sizeof kinds / sizeof kinds[0]; k++)
    for (int i = -1; i < 2000; i += 97) CHECK(strlen(ps_dex_name(dx, kinds[k], i)) < 48);
  for (int game = 0; game < 3; game++) {
    const ps_team *t = teams[ps_rng_roll(r, 0, n_pairs)];
    if (ps_battle_init(&b, dx, &t[0], &t[1], r) != PS_OK) continue;
    for (int n = 0, a1, a2; n < 150 && ps_request(&b, &a1, &a2) >= PS_REQ_TEAM; n++) {
      ps_choice c[2] = {PS_CHOICE_NONE, PS_CHOICE_NONE}, legal[PS_MAX_CHOICES];
      for (int p = 0; p < 2; p++) {
        int m = (p ? a2 : a1) ? ps_legal_choices(&b, p, legal) : 0;
        if (m) c[p] = legal[ps_rng_roll(r, 0, m)];
      }
      if (n % 16 == 3) { /* the damage query and the canonical state too */
        ps_damage_out out;
        ps_damage_cell cells[72];
        ps_damage_cell_out rows[72];
        for (int q = 0; q < 16; q++) ps_damage_query(&b, dx, q >> 3, q >> 1 & 3, q & 1, &out);
        for (int q = 0; q < 72; q++) cells[q] = (ps_damage_cell){.player = (int8_t)(q / 36), .attacker = (int8_t)(q / 6 % 6), .move_slot = (int8_t)(q % 4), .defender = (int8_t)(q % 6)};
        ps_damage_batch(&b, dx, &t[0], &t[1], cells, 72, rows);
        for (int s = 0; s < PS_SECTIONS; s++) ps_canon(&b, s, v, NULL);
      }
      steps++;
      if (ps_step(&b, dx, c[0], c[1], r) != PS_OK) break;
    }
  }
}

/* The rows of a table of the copy, by its name; rows and cols may be NULL. */
static int32_t *cells_of(uint32_t *d, const char *name, int *rows, int *cols) {
  size_t at = HEADER;
  for (uint32_t i = 0; i < d[4]; i++) {
    char n[17] = {0};
    memcpy(n, &d[at], 16);
    if (!strcmp(n, name)) {
      if (rows) *rows = (int)d[at + 4];
      if (cols) *cols = (int)d[at + 5];
      return (int32_t *)&d[at + 6];
    }
    at += 6 + (size_t)d[at + 4] * d[at + 5];
  }
  die("no such table");
}
static void out_of_range(int line, const char *table, int row, int col, int64_t value) {
  int rows, cols;
  memcpy(copy, original, bytes);
  int32_t *t = cells_of(copy, table, &rows, &cols);
  if (row < 0 || row >= rows || col >= cols) { printf("ps_dex_test.c:%d: no cell %d, %d of %s\n", line, row, col, table); failed++; return; }
  t[(size_t)row * cols + col] = (int32_t)value;
  seal(copy, bytes);
  if (!refuses(copy, bytes)) { printf("ps_dex_test.c:%d: accepted %s[%d][%d] = %lld\n", line, table, row, col, (long long)value); failed++; }
}
#define BAD(table, row, col, value) out_of_range(__LINE__, table, row, col, value)
/* The first row whose column col holds value (any value but 0 for -1). */
static int row_with(const char *table, int col, int value) {
  int rows, cols;
  const int32_t *t = cells_of(original, table, &rows, &cols);
  for (int r = 0; r < rows; r++) if (value < 0 ? t[(size_t)r * cols + col] != 0 : t[(size_t)r * cols + col] == value) return r;
  return -1;
}
static int rows_of(const char *table) {
  int rows;
  cells_of(original, table, &rows, NULL);
  return rows;
}

static void targeted(void) {
  BAD("species", 1, SCOL_type1, TY_COUNT);
  BAD("species", 1, SCOL_type1, -1);
  BAD("species", 1, SCOL_type2, -2);
  BAD("species", 1, SCOL_hp, -1);
  BAD("species", 1, SCOL_spe, 100000);
  BAD("species", 1, SCOL_base_species, SP_COUNT);
  BAD("species", 1, SCOL_ability0, AB_COUNT);
  BAD("species", 1, SCOL_battle_only, SP_COUNT);
  BAD("species", 1, SCOL_trap0, AB_COUNT);
  BAD("species", 1, SCOL_trap_n, 4);
  BAD("moves", 1, MCOL_ix, 2);
  BAD("moves", 1, MCOL_sym, SYM_COUNT);
  BAD("moves", 1, MCOL_sym, -1);
  BAD("moves", 1, MCOL_type, TY_COUNT);
  BAD("moves", 1, MCOL_type, 127 + 256);
  BAD("moves", 1, MCOL_target, T_NONE + 1);
  BAD("moves", 1, MCOL_flung_item, IT_COUNT);
  BAD("moves", 1, MCOL_side_condition, FC_COUNT);
  BAD("moves", 1, MCOL_weather, FC_COUNT);
  BAD("moves", 1, MCOL_terrain, -2);
  BAD("moves", 1, MCOL_own_volatile, C_COUNT);
  BAD("moves", 1, MCOL_override_def_stat, 5);
  BAD("moves", 1, MCOL_on_hit, rows_of("moveeffects") + 1);
  BAD("moves", 1, MCOL_self_boost, rows_of("moveeffects"));
  BAD("moves", 1, MCOL_secondaries, rows_of("secondaries") + 1);
  BAD("moves", 1, MCOL_secondaries, -1);
  BAD("moves", 1, MCOL_secondaries_n, PS_MAX_SECONDARIES + 1);
  BAD("moves", row_with("moves", MCOL_drain_d, 0), MCOL_drain_n, 1);
  BAD("moves", row_with("moves", MCOL_recoil_d, 0), MCOL_recoil_n, 1);
  BAD("moves", 1, MCOL_ruined_atk, 7);
  BAD("natures", 0, 0, 5);
  BAD("natures", 0, 1, -2);
  BAD("typechart", 0, 0, 4);
  BAD("typeimmune", 0, 0, 9);
  BAD("typeimmune", 0, 1, SYM_COUNT);
  BAD("typesyms", 0, 0, SYM_COUNT);
  int with = row_with("effects", ECOL_handlers_n, -1);
  BAD("effects", with, ECOL_handlers, rows_of("handlers"));
  BAD("effects", with, ECOL_handlers, -1);
  BAD("effects", with, ECOL_handlers_n, 256);
  BAD("effects", 0, ECOL_sym, SYM_COUNT);
  BAD("effects", 0, ECOL_fling_status, SYM_COUNT);
  BAD("effects", 0, ECOL_fling_volatile, -1);
  BAD("effects", 0, ECOL_boosts_n, 6);
  BAD("effects", 0, ECOL_boosts, S_EVA + 1);
  BAD("handlers", 0, 0, PFX_COUNT);
  BAD("handlers", 0, 1, EV_COUNT);
  BAD("handlers", 0, 1, -1);
  BAD("handlers", 0, 6, BODY_CONST + 1);
  BAD("handlers", 0, 9, rows_of("ruleconds") + 1);
  int native = row_with("handlers", 6, BODY_NATIVE), chain = row_with("handlers", 6, BODY_CHAIN), constant = row_with("handlers", 6, BODY_CONST);
  BAD("handlers", native, 7, N_COUNT);
  BAD("handlers", native, 7, -1);
  int event = cells_of(original, "handlers", NULL, NULL)[11 * native + 1], other = 0;
  while (other < N_COUNT && ev_in(native_events[other], event)) other++;
  BAD("handlers", native, 7, other); /* a handler that the data binds to other events */
  BAD("handlers", chain, 8, 0);
  BAD("handlers", constant, 7, R_BOOSTS);
  BAD("handlers", constant, 7, R_KEEP);
  BAD("ruleconds", 0, 0, RC_TERRAIN + 1);
  BAD("ruleconds", row_with("ruleconds", 0, RC_MOVETYPE), 1, TY_COUNT);
  BAD("ruleconds", row_with("ruleconds", 0, RC_WEATHER), 1, 5);
  BAD("ruleconds", row_with("ruleconds", 0, RC_WEATHER), 2, FC_COUNT);
  BAD("moveeffects", 0, 0, FX_OWNHITSIDE + 1);
  BAD("moveeffects", 0, 3, 8);
  BAD("moveeffects", 0, 4, S_EVA + 1);
  BAD("moveeffects", row_with("moveeffects", 0, FX_STATUS), 1, SID_SLP + 1);
  BAD("secondaries", 0, 1, rows_of("moveeffects") + 1);
  BAD("secondaries", 0, 3, -1);
  BAD("platetype", 0, 0, TY_COUNT);
  BAD("metronome", 0, 0, MV_COUNT);
  /* a name without its end, and a directory that points outside the file */
  int cols;
  memcpy(copy, original, bytes);
  memset(cells_of(copy, "n_moves", NULL, &cols), 'a', 48);
  seal(copy, bytes);
  CHECK(refuses(copy, bytes));
  static const uint32_t sizes[] = {0x7fffffffu, 0x80000000u, 0xffffffffu, 0x40000000u, 1u << 20};
  for (size_t k = 0; k < sizeof sizes / sizeof sizes[0]; k++)
    for (int field = 4; field <= 5; field++) {
      memcpy(copy, original, bytes);
      copy[HEADER + field] = sizes[k];
      seal(copy, bytes);
      CHECK(refuses(copy, bytes));
    }
}

/* More rows than a 16-bit index reaches: the column that is one may still name only the first of them. */
static void wide_table(void) {
  enum { ROWS = INT16_MAX + 11 };
  int rows, cols, width;
  int32_t *t = cells_of(original, "moveeffects", &rows, &cols);
  size_t at = (size_t)((uint32_t *)t - original), end = at + (size_t)rows * cols, more = (size_t)(ROWS - rows) * cols, size = bytes + 4 * more;
  uint32_t *wide = malloc(size);
  if (!wide) die("out of memory");
  memcpy(wide, original, 4 * end);
  for (size_t i = 0; i < more; i++) wide[end + i] = original[at + i % cols]; /* the first row again */
  memcpy(wide + end + more, original + end, bytes - 4 * end);
  wide[at - 2] = ROWS;
  const int32_t values[] = {INT16_MAX, INT16_MAX + 1, ROWS - 1};
  for (int k = 0; k < 3; k++) {
    int32_t *moves = cells_of(wide, "moves", NULL, &width);
    moves[width + MCOL_self_boost] = values[k];
    seal(wide, size);
    CHECK(refuses(wide, size) == (values[k] > INT16_MAX));
  }
  free(wide);
}

static void truncations(void) {
  for (size_t n = 0; n < bytes; n += n < 128 || n + 128 > bytes ? 1 : bytes / 300 + 1) {
    CHECK(refuses(original, n));
    if (n < 4 * HEADER || n % 4) continue;
    memcpy(copy, original, n); /* cut, with a header that says so: the directory has to notice */
    seal(copy, n);
    CHECK(refuses(copy, n));
  }
  memcpy(copy, original, bytes); /* and something behind the last table */
  memset(copy + words, 0, 8);
  seal(copy, bytes + 8);
  CHECK(refuses(copy, bytes + 8));
  for (int w = 0; w < HEADER; w++) {
    const uint32_t values[] = {original[w] + 1, original[w] ^ 0x80000000u, 0, 0xffffffffu};
    for (int k = 0; k < 4; k++) {
      if (values[k] == original[w]) continue;
      memcpy(copy, original, bytes);
      copy[w] = values[k];
      CHECK(refuses(copy, bytes));
    }
  }
}

/* One word of the body changed: anywhere in it, or anywhere in one of its tables, so that the small ones are met as often as the large. */
static void random_changes(long cases, uint64_t seed) {
  static const char *const tables[] = {"species", "moves", "natures", "typechart", "typeimmune", "typesyms", "effects", "handlers", "ruleconds", "moveeffects", "secondaries", "platetype", "metronome"};
  enum { N_TABLES = sizeof tables / sizeof tables[0] };
  ps_rng r;
  ps_rng_seed(&r, seed);
  long before = loaded;
  for (long i = 0; i < cases; i++) {
    size_t w;
    memcpy(copy, original, bytes);
    if (ps_rng_roll(&r, 0, 8) == 0) w = (size_t)ps_rng_roll(&r, HEADER, (int)words);
    else {
      int rows, cols, t = ps_rng_roll(&r, 0, N_TABLES);
      int32_t *cells = cells_of(copy, tables[t], &rows, &cols);
      /* from the six words of the table's entry on */
      w = (size_t)((uint32_t *)cells - copy) - 6 + (size_t)ps_rng_roll(&r, 0, rows * cols + 6);
    }
    uint32_t old = copy[w], new;
    switch (ps_rng_roll(&r, 0, 6)) {
      case 0: new = (uint32_t)ps_rng_roll(&r, INT32_MIN, INT32_MAX); break;
      case 1: new = old ^ (1u << ps_rng_roll(&r, 0, 32)); break;
      case 2: new = old + 1; break;
      case 3: new = old - 1; break;
      case 4: new = (uint32_t)ps_rng_roll(&r, -1, 16); break;
      default: new = (uint32_t)ps_rng_roll(&r, 0, 2048); break;
    }
    copy[w] = new;
    seal(copy, bytes);
    ps_dex *dx = load(copy, bytes);
    if (!dx) continue;
    if (getenv("PS_DEX_TEST_TRACE")) { printf("case %ld: word %zu %d -> %d\n", i, w, (int)old, (int)new); fflush(stdout); }
    use(dx, &r);
    ps_dex_free(dx);
  }
  printf("%ld random changes: %ld accepted and played, %ld refused\n", cases, loaded - before, cases - (loaded - before));
}

int main(int argc, char **argv) {
  psco_program = "ps_dex_test";
  if (argc < 4) die("usage: ps_dex_test DEX TEAMS SCRATCH [CASES [SEED]]");
  scratch = argv[3];
  FILE *f = fopen(argv[1], "rb");
  long size;
  if (!f || fseek(f, 0, SEEK_END) || (size = ftell(f)) <= 4 * HEADER || fseek(f, 0, SEEK_SET)) die("cannot read the dex");
  bytes = (size_t)size;
  words = bytes / 4;
  original = malloc(bytes);
  copy = malloc(bytes + 8);
  if (!original || !copy || fread(original, 1, bytes, f) != bytes) die("cannot read the dex");
  fclose(f);
  ps_dex *dx = load(original, bytes);
  CHECK(dx);
  if (!dx) return 1;
  n_pairs = read_pairs(dx, argv[2], teams, PAIRS);
  if (!n_pairs) die("no team pairs");
  memcpy(copy, original, bytes);
  seal(copy, bytes);
  CHECK(!memcmp(copy, original, bytes)); /* the checksum here is the exporter's */
  ps_dex_free(dx);
  truncations();
  targeted();
  wide_table();
  random_changes(argc > 4 ? atol(argv[4]) : 4000, argc > 5 ? strtoull(argv[5], NULL, 10) : 1);
  printf("%ld files refused, %ld loaded, %ld steps, %d checks failed\n", refused, loaded, steps, failed);
  remove(scratch);
  free(original);
  free(copy);
  return failed != 0;
}
