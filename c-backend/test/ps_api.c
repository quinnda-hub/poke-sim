/* What the differential check does not reach: the refusals of the public calls, clones, and the draws of ps_rng_replay running out.
 *
 *   ps_api DEX TEAMS        TEAMS: a PSCO stream (c-oracle traces or fuzz), of which the first battles' teams are used */
#define _POSIX_C_SOURCE 200809L
#include "psco.h"

#ifdef PS_COVERAGE
long ps_covered[N_COUNT];
#endif
static int failed;
#define CHECK(ok) do { if (!(ok)) { printf("%s:%d: %s\n", __FILE__, __LINE__, #ok); failed++; } } while (0)

static bool same(const ps_battle *a, const ps_battle *b) {
  static int64_t x[PS_SECTION_WORDS], y[PS_SECTION_WORDS];
  for (int s = 0; s < PS_SECTIONS; s++) {
    int n = ps_canon(a, s, x, NULL);
    if (n != ps_canon(b, s, y, NULL) || memcmp(x, y, sizeof x[0] * (size_t)n)) return false;
  }
  return true;
}
static ps_choice pick(const ps_battle *b, int p, int asked, ps_rng *r) {
  ps_choice legal[PS_MAX_CHOICES];
  return asked ? legal[ps_rng_roll(r, 0, ps_legal_choices(b, p, legal))] : PS_CHOICE_NONE;
}

static void refusals(const ps_dex *dx, const ps_team t[2]) {
  ps_battle b, was;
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
  BAD(bad.sets[0].tera_type = TY_COUNT);
  BAD(bad.sets[bad.n - 1].species = 32000);
  CHECK(ps_error_detail() == 10 + bad.n - 1);
  CHECK(ps_battle_init(&b, dx, &t[0], &t[1], &r) == PS_OK);
  was = b;
  CHECK(ps_step(&b, dx, PS_CHOICE_NONE, PS_CHOICE_NONE, &r) == PS_ERR_MISSING);
  CHECK(ps_step(&b, dx, PS_CHOICE(PS_CHOICE_MOVE, 1), PS_CHOICE(PS_CHOICE_MOVE, 1), &r) == PS_ERR_ILLEGAL);
  CHECK(!memcmp(&b, &was, sizeof b)); /* a refused choice changes nothing */
}

/* At every decision point: each code of a small range is accepted exactly when the list has it, and a refusal changes nothing. testfight is the one choice
 * outside the list (Engine.Turn, 'validate'): Struggle takes it, a locked move takes it, nothing else does. A lock is not visible from outside, only that it
 * leaves one choice, move 1; the differential check covers which of those are locks. Accepted choices are played on a clone, which leaves the battle alone. */
static long playout(const ps_dex *dx, const ps_team t[2], ps_rng *r, bool every) {
  ps_battle b, c, was;
  long n = 0;
  CHECK(ps_battle_init(&b, dx, &t[0], &t[1], r) == PS_OK);
  for (int a1, a2; ps_request(&b, &a1, &a2) >= PS_REQ_TEAM && n < 3000; n++) {
    ps_choice c1 = pick(&b, 0, a1, r), c2 = pick(&b, 1, a2, r);
    if (every && a1 && b.turn) {
      ps_choice legal[PS_MAX_CHOICES];
      int m = ps_legal_choices(&b, 0, legal), asks = ps_request(&b, &a1, &a2);
      was = b;
      for (int kind = 1; kind < 8; kind++)
        for (int arg = -1; arg < 9; arg++) {
          ps_choice x = PS_CHOICE(kind, arg);
          bool probe = x == PS_CHOICE_TESTFIGHT, lone = m == 1 && legal[0] == PS_CHOICE(PS_CHOICE_MOVE, 1), listed = probe && asks == PS_REQ_MOVE && ps_must_struggle(&b, 0);
          for (int i = 0; i < m; i++) listed |= legal[i] == x;
          ps_rng q = *r;
          ps_battle_clone(&c, &b);
          int code = ps_step(&c, dx, x, c2, &q);
          CHECK(listed ? code == PS_OK : code == PS_ERR_ILLEGAL || (probe && lone && code == PS_OK));
          if (code == PS_ERR_ILLEGAL) CHECK(!memcmp(&c, &b, sizeof b) && q.seed == r->seed);
        }
      CHECK(!memcmp(&b, &was, sizeof b));
    }
    ps_battle_clone(&c, &b);
    ps_rng q = *r;
    int code = ps_step(&b, dx, c1, c2, r);
    CHECK(code == PS_OK);
    CHECK(ps_step(&c, dx, c1, c2, &q) == PS_OK && same(&b, &c) && q.seed == r->seed); /* a clone plays the same */
    if (code) break;
  }
  if (b.result) {
    CHECK(ps_is_terminal(&b) && ps_winner(&b) == (b.result == 1 ? 0 : b.result == 2 ? 1 : -1));
    CHECK(ps_step(&b, dx, PS_CHOICE(PS_CHOICE_MOVE, 1), PS_CHOICE(PS_CHOICE_MOVE, 1), r) == PS_ERR_FINISHED);
  }
  return n;
}

int main(int argc, char **argv) {
  psco_program = "ps_api";
  if (argc != 3) die("usage: ps_api DEX TEAMS");
  char error[256];
  CHECK(!ps_dex_load("/nonexistent", error, sizeof error));
  CHECK(!ps_dex_load(argv[2], error, sizeof error)); /* not a dex */
  ps_dex *dx = ps_dex_load(argv[1], error, sizeof error);
  if (!dx) die(error);
  static ps_team t[64][2];
  int n = read_pairs(dx, argv[2], t, 64);
  if (!n) die("no team pairs");
  for (int i = 0; i < n; i++) refusals(dx, t[i]);
  ps_rng r;
  ps_rng_seed(&r, 99);
  long steps = 0;
  for (int i = 0; i < 20 * n; i++) steps += playout(dx, t[i % n], &r, i < 2 * n);
  ps_battle b;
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
  return failed != 0;
}
