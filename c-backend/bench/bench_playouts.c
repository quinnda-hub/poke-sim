/* Random playouts on one core: bench/Main.hs of the reference, with the same teams, generator, seed and way of choosing. The same number of battles gives the same
 * number of steps in both, which the run prints ("exact:").
 *
 *   c-oracle traces --limit 100 local/traces/campaign > TEAMS      the team pairs, once
 *   bench_playouts build/ps_dex.bin TEAMS
 *
 * POKESIM_BENCH_SECONDS (default 5), POKESIM_BENCH_BATTLES (exactly that many instead), POKESIM_BENCH_TEAMS (default all of the file). */
#define _POSIX_C_SOURCE 200809L
#include <time.h>

#include "../test/psco.h"

enum { MAX_PAIRS = 4096 };
static ps_team pairs[MAX_PAIRS][2];

static void skip_ints(int64_t n) { while (n-- > 0) varint(); }
static int read_pairs(const ps_dex *dx, const char *file, int most) {
  int n = 0;
  open_stream(file, dx);
  for (int c; n < most && (c = getc_unlocked(in)) != EOF; n++) {
    if (c != 1) die("a battle was expected");
    for (int64_t len = varint(); len > 0; len--) byte();
    if (byte()) { word(8); word(8); }
    read_team(&pairs[n][0]);
    read_team(&pairs[n][1]);
    skip_ints(3 * varint());
    for (;;) {
      int kind = byte();
      for (int s = 0; s < PS_SECTIONS; s++) if (byte()) skip_ints(varint());
      skip_ints(3);
      if (kind == 3) break;
      skip_ints(varint());
      skip_ints(varint());
      skip_ints(3);
      skip_ints(3 * varint());
    }
  }
  fclose(in);
  return n;
}

static double cpu_seconds(void) { struct timespec t; clock_gettime(CLOCK_PROCESS_CPUTIME_ID, &t); return (double)t.tv_sec + (double)t.tv_nsec * 1e-9; }
static long env_int(const char *name, long dflt) { const char *v = getenv(name); return v ? atol(v) : dflt; }

static ps_choice pick(const ps_battle *b, int p, int asked, ps_rng *rng) {
  ps_choice legal[PS_MAX_CHOICES];
  if (!asked) return PS_CHOICE_NONE;
  return legal[ps_rng_roll(rng, 0, ps_legal_choices(b, p, legal))];
}
static long playout(const ps_dex *dx, const ps_team *t, ps_rng *rng) {
  ps_battle b;
  int code = ps_battle_init(&b, dx, &t[0], &t[1], rng);
  for (long n = 0;; n++) {
    int a1, a2;
    if (code) { fprintf(stderr, "bench_playouts: error %d (detail %d) at step %ld\n", code, ps_error_detail(), n); exit(1); }
    if (ps_request(&b, &a1, &a2) < PS_REQ_TEAM) return n;
    ps_choice c1 = pick(&b, 0, a1, rng), c2 = pick(&b, 1, a2, rng);
    code = ps_step(&b, dx, c1, c2, rng);
  }
}

int main(int argc, char **argv) {
  psco_program = "bench_playouts";
  if (argc != 3) die("usage: bench_playouts DEX TEAMS");
  char error[256];
  ps_dex *dx = ps_dex_load(argv[1], error, sizeof error);
  if (!dx) die(error);
  long most = env_int("POKESIM_BENCH_TEAMS", MAX_PAIRS), fixed = env_int("POKESIM_BENCH_BATTLES", -1), battles = 0, steps = 0;
  int n = read_pairs(dx, argv[2], most < MAX_PAIRS ? (int)most : MAX_PAIRS);
  if (!n) die("no team pairs");
  double budget = (double)env_int("POKESIM_BENCH_SECONDS", 5), start = cpu_seconds(), cpu;
  ps_rng rng;
  ps_rng_seed(&rng, 20240601);
  for (; fixed >= 0 ? battles < fixed : cpu_seconds() - start < budget; battles++) steps += playout(dx, pairs[battles % n], &rng);
  cpu = cpu_seconds() - start;
  printf("random playouts, 1 core, %d trace team pairs, sizeof(ps_battle) %zu\n", n, sizeof(ps_battle));
  printf("battles: %ld, decision steps: %ld, cpu: %.2fs\n", battles, steps, cpu);
  if (cpu > 0) printf("battles/s: %.1f   decision-steps/s: %.0f\n", (double)battles / cpu, (double)steps / cpu);
  printf("exact: battles %ld, steps %ld, generator %016llx\n", battles, steps, (unsigned long long)rng.seed);
  ps_dex_free(dx);
  return 0;
}
