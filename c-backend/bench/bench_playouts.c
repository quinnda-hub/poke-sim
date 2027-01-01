/* Random playouts on one core: bench/Main.hs of the reference, with the same teams, generator, seed and way of choosing. The same number of battles gives the same
 * number of steps in both, which the run prints ("exact:").
 *
 *   c-oracle traces --limit 100 local/traces/campaign > TEAMS      the team pairs, once
 *   bench_playouts build/ps_dex.bin TEAMS
 *
 * POKESIM_BENCH_SECONDS (default 5), POKESIM_BENCH_BATTLES (exactly that many instead), POKESIM_BENCH_TEAMS (default all of the file). */
#define _POSIX_C_SOURCE 200809L
#include <errno.h>
#include <time.h>

#include "../test/psco.h"

enum { MAX_PAIRS = 4096 };
static ps_team pairs[MAX_PAIRS][2];

static double cpu_seconds(void) { struct timespec t; clock_gettime(CLOCK_PROCESS_CPUTIME_ID, &t); return (double)t.tv_sec + (double)t.tv_nsec * 1e-9; }
// a whole number of the environment, from `least` on
static long env_int(const char *name, long dflt, long least) {
  const char *v = getenv(name);
  if (!v) return dflt;
  char *end;
  errno = 0;
  long n = strtol(v, &end, 10);
  if (end == v || *end || errno || n < least) { fprintf(stderr, "bench_playouts: %s=%s is no whole number from %ld on\n", name, v, least); exit(2); }
  return n;
}

static ps_choice pick(const ps_battle *b, int p, int asked, ps_rng *rng) {
  ps_choice legal[PS_MAX_CHOICES];
  if (!asked) return PS_CHOICE_NONE;
  int n = ps_legal_choices(b, p, legal);
  if (!n) die("no legal choice");
  return legal[ps_rng_roll(rng, 0, n)];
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
  long most = env_int("POKESIM_BENCH_TEAMS", MAX_PAIRS, 1), fixed = env_int("POKESIM_BENCH_BATTLES", -1, 1), battles = 0, steps = 0;
  int n = read_pairs(dx, argv[2], pairs, most < MAX_PAIRS ? (int)most : MAX_PAIRS);
  if (!n) die("no team pairs");
  double budget = (double)env_int("POKESIM_BENCH_SECONDS", 5, 1), start = cpu_seconds(), cpu;
  ps_rng rng;
  ps_rng_seed(&rng, 20240601);
  for (; fixed >= 0 ? battles < fixed : cpu_seconds() - start < budget; battles++) steps += playout(dx, pairs[battles % n], &rng);
  cpu = cpu_seconds() - start;
  printf("random playouts, 1 core, %d trace team pairs, sizeof(ps_battle) %zu\n", n, sizeof(ps_battle));
  printf("battles: %ld, decision steps: %ld, cpu: %.2fs\n", battles, steps, cpu);
  static ps_battle many[64];
  ps_battle_init(&many[0], dx, &pairs[0][0], &pairs[0][1], &(ps_rng){.seed = 1, .gamma = 1});
  double clone = cpu_seconds();
  for (int i = 0; i < 1 << 20; i++) { ps_battle_clone(&many[(i + 1) & 63], &many[i & 63]); __asm__ volatile("" ::: "memory"); }
  clone = (cpu_seconds() - clone) / (1 << 20);
  if (cpu > 0) printf("battles/s: %.1f   decision-steps/s: %.0f\n", (double)battles / cpu, (double)steps / cpu);
  printf("clone: %.0f ns\n", clone * 1e9);
  printf("exact: battles %ld, steps %ld, generator %016llx\n", battles, steps, (unsigned long long)rng.seed);
  ps_dex_free(dx);
  return 0;
}
