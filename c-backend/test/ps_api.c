/* What the differential check does not reach: the refusals of the public calls, clones, the draws of ps_rng_replay running out, and damage queries from several
 * threads at once. Every thread that calls the library here has the stack that pokesim_c.h asks of a caller (larger under a sanitizer, whose frames are).
 *
 *   ps_api DEX TEAMS        TEAMS: a PSCO stream (c-oracle traces or fuzz), of which the first battles' teams are used */
#define _POSIX_C_SOURCE 200809L
#include <pthread.h>

#include "psco.h"

static int failed;
#define CHECK(ok) do { if (!(ok)) { printf("%s:%d: %s\n", __FILE__, __LINE__, #ok); failed++; } } while (0)

#if defined(__has_feature)
#if __has_feature(address_sanitizer) || __has_feature(thread_sanitizer) || __has_feature(undefined_behavior_sanitizer)
#define SANITIZED 1
#endif
#elif defined(__SANITIZE_ADDRESS__) || defined(__SANITIZE_THREAD__)
#define SANITIZED 1
#endif
#ifdef SANITIZED
enum { TEST_STACK = 8 * PS_STACK_BYTES };
#else
enum { TEST_STACK = PS_STACK_BYTES };
#endif
static void on_small_stack(pthread_t *thread, void *(*run)(void *), void *arg) {
  pthread_attr_t attr;
  if (pthread_attr_init(&attr) || pthread_attr_setstacksize(&attr, TEST_STACK) || pthread_create(thread, &attr, run, arg)) die("no thread");
  pthread_attr_destroy(&attr);
}

/* Two battles that were run apart: their bytes may differ in the padding. The canonical state, and the masks from what they are made of. */
static bool same(const ps_dex *dx, const ps_battle *a, const ps_battle *b) {
  static int64_t x[PS_SECTION_WORDS], y[PS_SECTION_WORDS];
  for (int s = 0; s < PS_SECTIONS; s++) {
    int n = ps_canon(a, s, x, NULL);
    if (n < 0 || n != ps_canon(b, s, y, NULL) || memcmp(x, y, sizeof x[0] * (size_t)n)) return false;
  }
  return masks_follow(dx, a) && masks_follow(dx, b);
}
static ps_choice pick(const ps_battle *b, int p, int asked, ps_rng *r) {
  ps_choice legal[PS_MAX_CHOICES];
  return asked ? legal[ps_rng_roll(r, 0, ps_legal_choices(b, p, legal))] : PS_CHOICE_NONE;
}

static void refusals(const ps_dex *dx, const ps_team t[2]) {
  static ps_battle b, was;
  ps_rng r;
  ps_rng_seed(&r, 7);
  ps_team bad = t[1];
  ps_team first = t[0];
  for (int i = 0; i < first.n; i++) first.sets[i].gender = -1; /* a draw decides, so a team that is looked at too late moves the generator */
  uint64_t seed = r.seed;
#define BAD(edit) do { bad = t[1]; edit; CHECK(ps_battle_init(&b, dx, &first, &bad, &r) == PS_ERR_TEAM && r.seed == seed); } while (0)
  BAD(bad.n = 0);
  BAD(bad.n = 7);
  CHECK(ps_error_detail() == 16);
  BAD(bad.sets[0].species = -1);
  BAD(bad.sets[0].species = 32000);
  BAD(bad.sets[0].ability = AB_COUNT);
  BAD(bad.sets[0].item = IT_COUNT);
  BAD(bad.sets[0].n_moves = 5);
  BAD(bad.sets[0].n_moves = 0);
  BAD(bad.sets[0].moves[0] = -1);
  BAD(bad.sets[0].level = 0);
  BAD(bad.sets[0].nature = 200);
  BAD(bad.sets[0].ivs[3] = 32);
  BAD(bad.sets[0].tera_type = TY_COUNT);
  BAD(bad.sets[bad.n - 1].species = 32000);
  CHECK(ps_error_detail() == 10 + bad.n - 1);
  CHECK(ps_battle_init(&b, dx, &t[0], &t[1], &r) == PS_OK);
  ps_battle_clone(&was, &b);
  CHECK(ps_step(&b, dx, PS_CHOICE_NONE, PS_CHOICE_NONE, &r) == PS_ERR_MISSING);
  CHECK(ps_step(&b, dx, PS_CHOICE(PS_CHOICE_MOVE, 1), PS_CHOICE(PS_CHOICE_MOVE, 1), &r) == PS_ERR_ILLEGAL);
  CHECK(!memcmp(&b, &was, sizeof b)); /* a refused choice changes nothing */
}

/* At every decision point: each code of a small range is accepted exactly when the list has it, and a refusal changes nothing. testfight is the one choice
 * outside the list (Engine.Turn, 'validate'): Struggle takes it, a locked move takes it, nothing else does, a lone move 1 included; each of the three is met
 * (`probed`). Which Pokemon are locked or must Struggle is the differential check's. A player who is not asked can choose nothing. Accepted choices are played on a clone, which leaves the battle alone. */
static long probed[3]; /* testfight taken for a lock, taken for Struggle, refused where move 1 is the one choice */
static long playout(const ps_dex *dx, const ps_team t[2], ps_rng *r, bool every) {
  static ps_battle b, c, was;
  long n = 0;
  CHECK(ps_battle_init(&b, dx, &t[0], &t[1], r) == PS_OK);
  for (int a1, a2; ps_request(&b, &a1, &a2) >= PS_REQ_TEAM && n < 3000; n++) {
    ps_choice c1 = pick(&b, 0, a1, r), c2 = pick(&b, 1, a2, r);
    if (every && a1 != a2) {
      ps_choice x[2] = {c1, c2};
      x[a1 != 0] = PS_CHOICE_TESTFIGHT;
      ps_rng q = *r;
      ps_battle_clone(&c, &b);
      CHECK(ps_step(&c, dx, x[0], x[1], &q) == PS_ERR_UNEXPECTED && !memcmp(&c, &b, sizeof b) && q.seed == r->seed);
    }
    if (every && a1 && b.turn) {
      ps_choice legal[PS_MAX_CHOICES];
      int m = ps_legal_choices(&b, 0, legal), asks = ps_request(&b, &a1, &a2);
      ps_battle_clone(&was, &b);
      for (int kind = 1; kind < 8; kind++)
        for (int arg = -1; arg < 9; arg++) {
          ps_choice x = PS_CHOICE(kind, arg);
          bool probe = x == PS_CHOICE_TESTFIGHT, at_move = probe && asks == PS_REQ_MOVE, locked = at_move && hard_locked(&b, 0), listed = locked || (at_move && ps_must_struggle(&b, 0));
          if (at_move && (listed || (m == 1 && legal[0] == PS_CHOICE(PS_CHOICE_MOVE, 1)))) probed[locked ? 0 : listed ? 1 : 2]++;
          for (int i = 0; i < m; i++) listed |= legal[i] == x;
          ps_rng q = *r;
          ps_battle_clone(&c, &b);
          int code = ps_step(&c, dx, x, c2, &q);
          CHECK(code == (listed ? PS_OK : PS_ERR_ILLEGAL));
          if (code == PS_ERR_ILLEGAL) CHECK(!memcmp(&c, &b, sizeof b) && q.seed == r->seed);
        }
      CHECK(!memcmp(&b, &was, sizeof b));
    }
    ps_battle_clone(&c, &b);
    ps_rng q = *r;
    int code = ps_step(&b, dx, c1, c2, r);
    CHECK(code == PS_OK);
    CHECK(ps_step(&c, dx, c1, c2, &q) == PS_OK && same(dx, &b, &c) && q.seed == r->seed); /* a clone plays the same */
    if (code) break;
  }
  if (b.result) {
    CHECK(ps_is_terminal(&b) && ps_winner(&b) == (b.result == 1 ? 0 : b.result == 2 ? 1 : -1));
    CHECK(ps_step(&b, dx, PS_CHOICE(PS_CHOICE_MOVE, 1), PS_CHOICE(PS_CHOICE_MOVE, 1), r) == PS_ERR_FINISHED);
  }
  return n;
}

static int random_step(const ps_dex *dx, ps_battle *b, ps_rng *r) {
  int a1, a2;
  ps_request(b, &a1, &a2);
  ps_choice c1 = pick(b, 0, a1, r), c2 = pick(b, 1, a2, r); /* in this order with every compiler */
  return ps_step(b, dx, c1, c2, r);
}
/* Every question about a battle: the 16 queries, the ranges, and a batch of all pairs with both sides' sets replaced by their own. */
enum { CELLS = 2 * PS_TEAM * PS_MOVES * PS_TEAM };
typedef struct { ps_damage_out query[16]; int range[16][3]; ps_damage_cell_out cells[CELLS]; } answers;
static void ask_all(const ps_dex *dx, const ps_battle *b, const ps_team t[2], answers *a) {
  ps_damage_cell cells[CELLS];
  int n = 0;
  memset(a, 0, sizeof *a);
  for (int i = 0; i < 16; i++) {
    ps_damage_query(b, dx, i >> 3, i >> 1 & 3, i & 1, &a->query[i]);
    a->range[i][0] = ps_damage_range(b, dx, i >> 3, i >> 1 & 3, i & 1, &a->range[i][1], &a->range[i][2]);
  }
  for (int i = 0; i < CELLS; i++) cells[n++] = (ps_damage_cell){.player = (int8_t)(i / (CELLS / 2)), .attacker = (int8_t)(i / 24 % 6), .move_slot = (int8_t)(i / 6 % 4), .defender = (int8_t)(i % 6)};
  ps_damage_batch(b, dx, t ? &t[0] : NULL, t ? &t[1] : NULL, cells, n, a->cells);
}
typedef struct { const ps_dex *dx; const ps_battle *b; const ps_team *t; const answers *want; int wrong; } asker;
static void *ask_again(void *arg) {
  asker *x = arg;
  answers got;
  for (int i = 0; i < 40; i++) {
    ask_all(x->dx, x->b, x->t, &got);
    x->wrong += memcmp(&got, x->want, sizeof got) != 0;
  }
  return NULL;
}
static void damage(const ps_dex *dx, const ps_team t[2], ps_rng *r) {
  static ps_battle b, was;
  ps_damage_out o;
  ps_damage_cell cell = {.player = 0};
  ps_damage_cell_out row;
  int a1, a2, high, low;
  CHECK(ps_battle_init(&b, dx, &t[0], &t[1], r) == PS_OK);
  CHECK(ps_damage_query(&b, dx, 0, 0, 0, &o) == PS_DAMAGE_INVALID && o.status == PS_DAMAGE_INVALID && o.reason == PS_INVALID_REQUEST); /* team preview */
  static answers plain, own;
  ask_all(dx, &b, NULL, &plain);
  ask_all(dx, &b, t, &own);
  CHECK(!memcmp(&plain, &own, sizeof own)); /* a side's own sets in place of themselves */
  CHECK(random_step(dx, &b, r) == PS_OK);
  if (ps_request(&b, &a1, &a2) != PS_REQ_MOVE || !a1 || !a2) return;
  ps_battle_clone(&was, &b);
  static const int bad[][2] = {{-1, 0}, {2, 0}, {0, -1}, {1, 4}, {0, 1000}, {INT32_MIN, INT32_MAX}};
  for (size_t i = 0; i < sizeof bad / sizeof bad[0]; i++) {
    CHECK(ps_damage_query(&b, dx, bad[i][0], bad[i][1], 0, &o) == PS_DAMAGE_INVALID && o.reason == PS_INVALID_SLOT && !o.rolls[0]);
    CHECK(ps_damage_range(&b, dx, bad[i][0], bad[i][1], 1, &high, &low) == PS_DAMAGE_INVALID && !high && !low);
    cell = (ps_damage_cell){.player = (int8_t)bad[i][0], .move_slot = (int8_t)bad[i][1]};
    if (i < 4) CHECK(ps_damage_batch(&b, dx, NULL, NULL, &cell, 1, &row) == PS_OK && row.status == PS_DAMAGE_INVALID && !row.high && !row.low);
  }
  CHECK(ps_damage_batch(&b, dx, NULL, NULL, NULL, 0, NULL) == PS_OK);
  ps_team other = t[1];
  cell = (ps_damage_cell){.player = 0};
  other.n = t[1].n - 1;
  CHECK(ps_damage_batch(&b, dx, NULL, &other, &cell, 1, &row) == PS_ERR_TEAM && ps_error_detail() == 16 && row.status == PS_DAMAGE_INVALID);
  other = t[1];
  other.sets[t[1].n - 1].level = 0;
  CHECK(ps_damage_batch(&b, dx, &t[0], &other, &cell, 1, &row) == PS_ERR_TEAM && ps_error_detail() == 10 + t[1].n - 1 && row.status == PS_DAMAGE_INVALID);
  /* four threads, one battle, one dex */
  ask_all(dx, &b, t, &own);
  pthread_t thread[4];
  asker each[4];
  for (int i = 0; i < 4; i++) {
    each[i] = (asker){dx, &b, t, &own, 0};
    on_small_stack(&thread[i], ask_again, &each[i]);
  }
  for (int i = 0; i < 4; i++) { pthread_join(thread[i], NULL); CHECK(!each[i].wrong); }
  CHECK(!memcmp(&b, &was, sizeof b)); /* nothing asked changes the battle */
  while (ps_request(&b, &a1, &a2) >= PS_REQ_TEAM) if (random_step(dx, &b, r) != PS_OK) break;
  CHECK(ps_damage_query(&b, dx, 0, 0, 0, &o) == PS_DAMAGE_INVALID && o.reason == PS_INVALID_REQUEST); /* the end */
  CHECK(ps_damage_batch(&b, dx, NULL, NULL, &cell, 1, &row) == PS_OK && row.status == PS_DAMAGE_INVALID);
}

/* The draws of one step from a clone of b, as a tape: the step is tried with the draws found so far, and says which it wants next. The values are gen's.
 * Returns how many, or -1 for a step that fails otherwise or has more than most. */
static int record(const ps_dex *dx, const ps_battle *b, const ps_choice c[2], ps_rng gen, ps_draw *tape, int most) {
  static ps_battle on;
  for (int n = 0; n <= most; n++) {
    ps_rng r;
    ps_rng_replay(&r, tape, (uint32_t)n);
    ps_battle_clone(&on, b);
    int code = ps_step(&on, dx, c[0], c[1], &r);
    if (code == PS_OK) return n;
    if (code != PS_ERR_TAPE || n == most) break;
    int lo = ps_error_detail() >> 16, hi = ps_error_detail() & 0xffff;
    tape[n] = (ps_draw){lo, hi, ps_rng_roll(&gen, lo, hi)};
  }
  return -1;
}
/* Every draw of the step with a value outside its range: the step ends there, before anything uses the value. */
static void bad_values(const ps_dex *dx, const ps_battle *b, const ps_choice c[2], ps_draw *tape, int n) {
  static ps_battle on;
  for (int i = 0; i < n; i++) {
    const ps_draw good = tape[i];
    const int32_t bad[] = {-1, good.lo - 1, good.hi, 100000, INT32_MAX, INT32_MIN};
    for (size_t k = 0; k < sizeof bad / sizeof bad[0]; k++) {
      ps_rng r;
      tape[i].value = bad[k];
      ps_rng_replay(&r, tape, (uint32_t)n);
      ps_battle_clone(&on, b);
      CHECK(ps_step(&on, dx, c[0], c[1], &r) == PS_ERR_TAPE && ps_error_detail() == (good.lo << 16 | good.hi) && r.count == (uint32_t)i);
    }
    tape[i] = good;
  }
}
static void tapes(const ps_dex *dx, const ps_team t[2]) {
  enum { MOST = 256 };
  static ps_draw tape[MOST];
  static ps_battle b;
  ps_rng r;
  ps_choice legal[PS_MAX_CHOICES], c[2];
  /* a team against itself: equal speeds, so the order of the leads is shuffled */
  ps_rng_seed(&r, 11);
  CHECK(ps_battle_init(&b, dx, &t[0], &t[0], &r) == PS_OK);
  for (int p = 0; p < 2; p++) c[p] = ps_legal_choices(&b, p, legal) ? legal[0] : PS_CHOICE_NONE;
  int n = record(dx, &b, c, r, tape, MOST), shuffles = 0;
  for (int i = 0; i < n; i++) shuffles += tape[i].hi - tape[i].lo == 2; /* one of the two of a tie goes first */
  CHECK(n > 0 && shuffles > 0);
  bad_values(dx, &b, c, tape, n);
  /* Roar: the Pokemon that is dragged in is drawn */
  ps_set one = {.species = SP_blissey, .ability = AB_noability, .item = -1, .gender = -1, .tera_type = -1, .level = 100, .n_moves = 1, .moves = {MV_roar}, .ivs = {31, 31, 31, 31, 31, 31}};
  ps_team roarer = {.n = 1, .sets = {one}}, six = {.n = PS_TEAM};
  one.moves[0] = MV_calmmind;
  for (int i = 0; i < PS_TEAM; i++) six.sets[i] = one;
  CHECK(ps_battle_init(&b, dx, &roarer, &six, &r) == PS_OK);
  for (int p = 0; p < 2; p++) c[p] = ps_legal_choices(&b, p, legal) ? legal[0] : PS_CHOICE_NONE;
  CHECK(ps_step(&b, dx, c[0], c[1], &r) == PS_OK);
  c[0] = c[1] = PS_CHOICE(PS_CHOICE_MOVE, 1);
  n = record(dx, &b, c, r, tape, MOST);
  int drags = 0;
  for (int i = 0; i < n; i++) drags += tape[i].lo == 0 && tape[i].hi == PS_TEAM - 1;
  CHECK(n > 0 && drags == 1);
  bad_values(dx, &b, c, tape, n);
}

/* Integer arguments at their ends. */
static void integers(const ps_dex *dx, const ps_team t[2]) {
  static ps_battle b;
  static int64_t words[PS_SECTION_WORDS];
  ps_rng r;
  ps_rng_seed(&r, 5);
  int below = 0, above = 0;
  for (int i = 0; i < 1000; i++) {
    int x = ps_rng_roll(&r, INT32_MIN, INT32_MAX);
    below += x < 0;
    above += x > 0;
    CHECK(x < INT32_MAX);
    CHECK(ps_rng_roll(&r, INT32_MAX - 1, INT32_MAX) == INT32_MAX - 1);
    CHECK(ps_rng_roll(&r, INT32_MIN, INT32_MIN + 1) == INT32_MIN);
  }
  CHECK(below > 400 && above > 400);
  CHECK(ps_battle_init(&b, dx, &t[0], &t[1], &r) == PS_OK);
  static const int sections[] = {INT32_MIN, INT32_MIN + 1, -1, PS_SECTIONS, INT32_MAX};
  for (size_t i = 0; i < sizeof sections / sizeof sections[0]; i++) CHECK(ps_canon(&b, sections[i], words, NULL) == -1);
  for (int s = 0; s < PS_SECTIONS; s++) CHECK(ps_canon(&b, s, words, NULL) >= 0);
  static const int players[] = {INT32_MIN, -1, 2, INT32_MAX};
  for (size_t i = 0; i < sizeof players / sizeof players[0]; i++) {
    ps_choice legal[PS_MAX_CHOICES];
    CHECK(ps_legal_choices(&b, players[i], legal) == 0 && !ps_must_struggle(&b, players[i]));
  }
  ps_damage_cell cell = {.player = 0};
  ps_damage_cell_out row = {.status = 77};
  static const int counts[] = {INT32_MIN, -1};
  for (int i = 0; i < 2; i++) CHECK(ps_damage_batch(&b, dx, NULL, NULL, &cell, counts[i], &row) == PS_ERR_ARGUMENT && ps_error_detail() == 0 && row.status == 77);
}

/* Every call of the library, on the thread that it is run on. */
static void *calls(void *arg) {
  char **argv = arg;
  char error[256];
  CHECK(!ps_dex_load("/nonexistent", error, sizeof error));
  CHECK(!ps_dex_load(argv[2], error, sizeof error)); /* not a dex */
  ps_dex *dx = ps_dex_load(argv[1], error, sizeof error);
  if (!dx) die(error);
  static ps_team t[64][2];
  int n = read_pairs(dx, argv[2], t, 64);
  CHECK(n == 64); /* every battle that check-api asks the oracle for */
  if (!n) die("no team pairs");
  for (int i = 0; i < n; i++) refusals(dx, t[i]);
  for (int i = 0; i < n; i++) { tapes(dx, t[i]); integers(dx, t[i]); }
  ps_rng r;
  ps_rng_seed(&r, 99);
  for (int i = 0; i < n; i++) damage(dx, t[i], &r);
  long steps = 0;
  for (int i = 0; i < 20 * n; i++) steps += playout(dx, t[i % n], &r, i < 2 * n);
  CHECK(probed[0] && probed[1] && probed[2]);
  static ps_battle b;
  ps_draw none = {0};
  ps_rng_replay(&r, &none, 0); /* an empty tape: the first draw fails, and says which one it wanted */
  int code = ps_battle_init(&b, dx, &t[0][0], &t[0][1], &r);
  for (int a1, a2; code == PS_OK && ps_request(&b, &a1, &a2) >= PS_REQ_TEAM;) {
    ps_choice legal[PS_MAX_CHOICES], c[2] = {PS_CHOICE_NONE, PS_CHOICE_NONE};
    for (int p = 0; p < 2; p++) if (p ? a2 : a1) { ps_legal_choices(&b, p, legal); c[p] = legal[0]; }
    code = ps_step(&b, dx, c[0], c[1], &r);
  }
  CHECK(code == PS_ERR_TAPE && (ps_error_detail() & 0xffff) > 0);
  ps_dex_free(dx);
  printf("%d team pairs, %ld steps, %d checks failed\n", n, steps, failed);
  return NULL;
}
int main(int argc, char **argv) {
  psco_program = "ps_api";
  if (argc != 3) die("usage: ps_api DEX TEAMS");
  pthread_t thread;
  on_small_stack(&thread, calls, argv);
  pthread_join(thread, NULL);
  return failed != 0;
}
