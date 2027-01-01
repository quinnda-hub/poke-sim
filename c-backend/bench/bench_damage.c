/* The damage query's speed on one core, beside the reference's: `c-oracle damage-bench MODE BATTLES PATH` plays the same battles, asks the same questions and
 * prints the same checksum ("exact:").
 *
 *   c-oracle traces --limit 100 local/traces/campaign > TEAMS      the team pairs, once
 *   bench_damage build/ps_dex.bin TEAMS MODE BATTLES [PASSES]
 *
 * The positions are every decision point at which both players choose a move, in battles of uniformly random choices. MODE:
 *   active   ps_damage_query for the two active Pokemon: every move slot, without and with Terastallization, 16 queries for each position
 *   range    the same questions to ps_damage_range
 *   batch    ps_damage_batch: every move of every Pokemon against every Pokemon of the other side (288 cells) and the active pair's 8 with Terastallization
 *   off      nothing: the battles alone, whose instructions are to be subtracted
 * PASSES (default 1) repeats the questions over all positions. */
#define _POSIX_C_SOURCE 200809L
#include <time.h>

#include "../test/psco.h"

enum { MAX_PAIRS = 100 };
static ps_team pairs[MAX_PAIRS][2];
static double cpu_seconds(void) { struct timespec t; clock_gettime(CLOCK_PROCESS_CPUTIME_ID, &t); return (double)t.tv_sec + (double)t.tv_nsec * 1e-9; }

static ps_battle *points;
static size_t n_points, room;
static ps_choice pick(const ps_battle *b, int p, int asked, ps_rng *rng) {
  ps_choice legal[PS_MAX_CHOICES];
  return asked ? legal[ps_rng_roll(rng, 0, ps_legal_choices(b, p, legal))] : PS_CHOICE_NONE;
}
static void play(const ps_dex *dx, const ps_team *t, ps_rng *rng) {
  ps_battle b;
  int a1, a2, kind, code = ps_battle_init(&b, dx, &t[0], &t[1], rng);
  while (!code && (kind = ps_request(&b, &a1, &a2)) >= PS_REQ_TEAM) {
    if (kind == PS_REQ_MOVE && a1 && a2) {
      if (n_points == room && !(points = realloc(points, sizeof *points * (room = room ? 2 * room : 1024)))) die("out of memory");
      points[n_points++] = b;
    }
    ps_choice c1 = pick(&b, 0, a1, rng), c2 = pick(&b, 1, a2, rng);
    code = ps_step(&b, dx, c1, c2, rng);
  }
  if (code) die("a battle failed");
}

static inline uint64_t add(uint64_t h, int64_t x) { return h * 31 + (uint64_t)x; }
static uint64_t active(const ps_dex *dx, const ps_battle *b, uint64_t h) {
  ps_damage_out o;
  for (int p = 0; p < 2; p++)
    for (int s = 0; s < 4; s++)
      for (int t = 0; t < 2; t++) {
        h = add(h, ps_damage_query(b, dx, p, s, t, &o));
        if (o.status != PS_DAMAGE_OK) continue;
        h = add(add(h, o.crit_num), o.crit_den);
        for (int i = 0; i < 16; i++) h = add(h, o.rolls[i]);
        for (int i = 0; i < 16 && o.crit_num; i++) h = add(h, o.crit_rolls[i]);
      }
  return h;
}
static uint64_t range(const ps_dex *dx, const ps_battle *b, uint64_t h) {
  for (int p = 0; p < 2; p++)
    for (int s = 0; s < 4; s++)
      for (int t = 0; t < 2; t++) {
        int high, low, status = ps_damage_range(b, dx, p, s, t, &high, &low);
        h = add(h, status);
        if (status == PS_DAMAGE_OK) h = add(add(h, high), low);
      }
  return h;
}
static uint64_t batch(const ps_dex *dx, const ps_battle *b, uint64_t h) {
  ps_damage_cell cells[296];
  ps_damage_cell_out out[296];
  int n = 0;
  for (int p = 0; p < 2; p++)
    for (int a = 0; a < b->sides[p].n_mons; a++)
      for (int s = 0; s < 4; s++)
        for (int d = 0; d < b->sides[!p].n_mons; d++) cells[n++] = (ps_damage_cell){.player = (int8_t)p, .attacker = (int8_t)a, .move_slot = (int8_t)s, .defender = (int8_t)d};
  for (int p = 0; p < 2; p++)
    for (int s = 0; s < 4; s++) cells[n++] = (ps_damage_cell){.player = (int8_t)p, .attacker = b->sides[p].slots[0], .move_slot = (int8_t)s, .defender = b->sides[!p].slots[0], .tera = 1};
  ps_damage_batch(b, dx, NULL, NULL, cells, n, out);
  for (int i = 0; i < n; i++) h = add(add(add(h, out[i].status), out[i].high), out[i].low);
  return h;
}
static uint64_t off(const ps_dex *dx, const ps_battle *b, uint64_t h) { (void)dx; (void)b; return h; }

int main(int argc, char **argv) {
  psco_program = "bench_damage";
  if (argc < 5) die("usage: bench_damage DEX TEAMS active|range|batch|off BATTLES [PASSES]");
  static const struct { const char *name; uint64_t (*ask)(const ps_dex *, const ps_battle *, uint64_t); } modes[] = {{"active", active}, {"range", range}, {"batch", batch}, {"off", off}};
  size_t m = 0;
  while (m < 4 && strcmp(modes[m].name, argv[3])) m++;
  if (m == 4) die("the mode is active, range, batch or off");
  char error[256];
  ps_dex *dx = ps_dex_load(argv[1], error, sizeof error);
  if (!dx) die(error);
  int n = read_pairs(dx, argv[2], pairs, MAX_PAIRS), battles = atoi(argv[4]), passes = argc > 5 ? atoi(argv[5]) : 1;
  if (!n) die("no team pairs");
  ps_rng rng;
  ps_rng_seed(&rng, 20240601);
  for (int i = 0; i < battles; i++) play(dx, pairs[i % n], &rng);
  uint64_t h = 0;
  double start = cpu_seconds();
  for (int k = 0; k < passes; k++) {
    h = 0;
    for (size_t i = 0; i < n_points; i++) h = modes[m].ask(dx, &points[i], h);
  }
  double us = (cpu_seconds() - start) * 1e6 / (double)(n_points ? n_points * (size_t)passes : 1);
  printf("c %s: %.3f us per position\n", argv[3], us);
  printf("exact: battles %d, positions %zu, checksum %llu\n", battles, n_points, (unsigned long long)h);
  free(points);
  ps_dex_free(dx);
  return 0;
}
