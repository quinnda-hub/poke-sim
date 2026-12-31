/* The differential check: plays the battles of a PSCO stream (c-backend/oracle, commands traces and fuzz) on the C engine and compares, at every decision
 * point, the canonical state, the request and the legal choices with the Haskell engine's, and every draw's range and place on the way. Where the stream has the
 * answers of the damage query (--asks of the oracle), it asks the same and compares those (asks.h).
 *
 *   ps_replay DEX [-v] [-k N] [--part I/N] [--only NAME] [FILE...]      "-" or no file: standard input
 *
 * Built with COVERAGE=1, `--covered FILE` appends each native handler that ran and how often (add up several runs with tools/coverage.py).
 *
 * Exit status 0: every battle agrees. A battle that needs a handler not ported yet is counted apart and fails the run too. */
#define _POSIX_C_SOURCE 200809L
#include "psco.h"

const char *ps_dex_name(const ps_dex *dx, const char *which, int i);
#include "asks.h"

#ifdef PS_COVERAGE
long ps_covered[N_COUNT];
#endif

enum { MAX_DRAWS = 4096 };
static ps_draw draws[MAX_DRAWS];
static uint32_t n_draws;
static void read_draws(void) {
  int64_t n = varint();
  if (n > MAX_DRAWS) die("more draws in a step than MAX_DRAWS");
  n_draws = (uint32_t)n;
  for (uint32_t i = 0; i < n_draws; i++) { draws[i].lo = (int32_t)varint(); draws[i].hi = (int32_t)varint(); draws[i].value = (int32_t)varint(); }
}
/* The seeded generator gives the draws of the tape. */
static bool same_generator(ps_rng *gen) {
  for (uint32_t i = 0; i < n_draws; i++) if (ps_rng_roll(gen, draws[i].lo, draws[i].hi) != draws[i].value) return false;
  return true;
}
static int64_t want[PS_SECTIONS][PS_SECTION_WORDS];
static int n_want[PS_SECTIONS];
static void read_state(void) {
  for (int s = 0; s < PS_SECTIONS; s++) {
    if (!byte()) continue;
    n_want[s] = (int)varint();
    if (n_want[s] > PS_SECTION_WORDS) die("a section longer than PS_SECTION_WORDS");
    for (int i = 0; i < n_want[s]; i++) want[s][i] = varint();
  }
}

static const char *const section_names[4] = {"battle", "field", "side 1", "side 2"};
static const char *dex_kind(const char *label) {
  if (strstr(label, "item") && !strchr(label, '.') && !strstr(label, "used")) return "n_items";
  if (!strcmp(label, "species") || !strcmp(label, "base_species")) return "n_species";
  if (!strcmp(label, "ability") || !strcmp(label, "base_ability") || !strcmp(label, "set_ability")) return "n_abilities";
  if (!strcmp(label, "last_move") || !strcmp(label, "last_move_used") || !strcmp(label, "last_successful") || !strcmp(label, "  .move")) return "n_moves";
  return NULL;
}
/* What the C engine keeps beside the reference's state, against what it is made from: the event masks and the volatiles' bits. */
static bool derived_state(const ps_dex *dx, const ps_battle *b) {
  for (int p = 0; p < 2; p++) {
    const ps_side *s = &b->sides[p];
    uint64_t ids[2] = {0, 0};
    for (int i = 0; i < s->n_volatiles; i++) {
      int c = s->volatiles[i].id;
      if (ids[c >> 6] >> (c & 63) & 1) return false; /* twice in the list */
      ids[c >> 6] |= 1ull << (c & 63);
    }
    if (memcmp(ids, s->volatile_ids, sizeof ids)) return false;
  }
  return masks_follow(dx, b);
}
/* Whether the state agrees; the first difference of each section to stdout. */
static bool same_state(const ps_dex *dx, const ps_battle *b, bool print) {
  static int64_t got[PS_SECTION_WORDS];
  static const char *labels[PS_SECTION_WORDS];
  bool same = true;
  for (int s = 0; s < PS_SECTIONS; s++) {
    int n = ps_canon(b, s, got, NULL);
    if (n == n_want[s] && !memcmp(got, want[s], sizeof got[0] * (size_t)n)) continue;
    same = false;
    if (!print) return false;
    ps_canon(b, s, got, labels);
    char name[64];
    if (s < 4) snprintf(name, sizeof name, "%s", section_names[s]);
    else if (s == 16) snprintf(name, sizeof name, "masks");
    else {
      const ps_side *side = &b->sides[(s - 4) / 6];
      int o = (s - 4) % 6;
      snprintf(name, sizeof name, "p%d mon %d (%s%s)", (s - 4) / 6 + 1, o, ps_dex_name(dx, "n_species", side->mons[o].species), side->has_active && side->slots[0] == o ? ", active" : "");
    }
    int i = 0, shown = 0;
    const char *head = "";
    for (; i < n || i < n_want[s]; i++) {
      if (i < n && labels[i][0] != ' ') head = labels[i];
      if (i < n && i < n_want[s] && got[i] == want[s][i]) continue;
      const char *label = i < n ? labels[i] : "(past the end)", *kind = dex_kind(label);
      bool sub = label[0] == ' ';
      printf("    %s: [%d] %s%s: haskell %lld, c %lld", name, i, sub ? head : "", sub ? label + 1 : label, i < n_want[s] ? (long long)want[s][i] : -999999LL, i < n ? (long long)got[i] : -999999LL);
      if (kind && i < n && i < n_want[s]) printf(" (%s, %s)", ps_dex_name(dx, kind, (int)want[s][i]), ps_dex_name(dx, kind, (int)got[i]));
      printf("\n");
      if (++shown == 6 || n != n_want[s]) break;
    }
  }
  return same;
}

static void print_choice(const ps_dex *dx, const ps_battle *b, int p, ps_choice c) {
  const ps_side *s = &b->sides[p];
  int arg = PS_CHOICE_ARG(c);
  const ps_mon *m = &s->mons[s->slots[0]];
  switch (PS_CHOICE_KIND(c)) {
    case PS_CHOICE_NONE: printf("-"); break;
    case PS_CHOICE_TEAM: printf("team %d..", arg & 7); break;
    case PS_CHOICE_MOVE: case PS_CHOICE_MOVE_TERA:
      printf("%s: move %d (%s)%s", ps_dex_name(dx, "n_species", m->species), arg, arg <= m->n_moves ? ps_dex_name(dx, "n_moves", m->moves[arg - 1].move) : "?", PS_CHOICE_KIND(c) == PS_CHOICE_MOVE_TERA ? " terastallize" : "");
      break;
    case PS_CHOICE_SWITCH: printf("%s: switch %d (%s)", ps_dex_name(dx, "n_species", m->species), arg, ps_dex_name(dx, "n_species", s->mons[s->slots[arg - 1]].species)); break;
    default: printf("testfight");
  }
}

int main(int argc, char **argv) {
  psco_program = "ps_replay";
  if (argc < 2) die("usage: ps_replay DEX [-v] [-k N] [--part I/N] [--only NAME] [FILE...]");
  char error[256];
  ps_dex *dx = ps_dex_load(argv[1], error, sizeof error);
  if (!dx) die(error);
  const char *files[64], *only = NULL, *covered = NULL;
  int n_files = 0, verbose = 0, show = 5, part = 0, parts = 1;
  for (int i = 2; i < argc; i++) {
    if (!strcmp(argv[i], "-v")) verbose = 1;
    else if (!strcmp(argv[i], "-k") && i + 1 < argc) show = atoi(argv[++i]);
    else if (!strcmp(argv[i], "--only") && i + 1 < argc) only = argv[++i];
    else if (!strcmp(argv[i], "--covered") && i + 1 < argc) covered = argv[++i];
    else if (!strcmp(argv[i], "--part") && i + 1 < argc) { if (sscanf(argv[++i], "%d/%d", &part, &parts) != 2) die("--part I/N"); }
    else if (n_files < 64) files[n_files++] = argv[i];
  }
  if (!n_files) files[n_files++] = "-";
  static int unported[N_COUNT];
  long battles = 0, agree = 0, differ = 0, gaps = 0, points = 0, total_draws = 0, index = 0;
  static ps_battle b, before;
  for (int f = 0; f < n_files; f++) {
    open_stream(files[f], dx);
    for (int c; (c = getc_unlocked(in)) != EOF;) {
      if (c != 1) die("a battle was expected");
      char name[256];
      int64_t len = varint();
      for (int64_t i = 0; i < len; i++) { int ch = byte(); if (i < 255) name[i] = (char)ch; }
      name[len < 255 ? len : 255] = 0;
      bool seeded = byte();
      ps_rng gen = {0}, rng;
      if (seeded) { gen.seed = word(8); gen.gamma = word(8); }
      static ps_team t1, t2;
      read_team(&t1);
      read_team(&t2);
      memset(n_want, 0, sizeof n_want);
      read_draws();
      bool mine = index++ % parts == part && (!only || strstr(name, only)), alive = mine;
      battles += mine;
      const char *what = NULL;
      int code = PS_OK, decision = 0;
      if (alive) {
        ps_rng_replay(&rng, draws, n_draws);
        code = ps_battle_init(&b, dx, &t1, &t2, &rng);
        if (code == PS_OK && rng.count != n_draws) what = "fewer draws than the reference";
        if (seeded && !same_generator(&gen)) what = "SplitMix64 gives another draw";
      }
      ps_choice c1 = 0, c2 = 0;
      for (;; decision++) {
        int kind = byte();
        bool asked = kind == 4;
        if (asked) { read_asks(); kind = byte(); }
        read_state();
        int req = (int)varint(), a1 = (int)varint(), a2 = (int)varint();
        ps_choice legal[2][PS_MAX_CHOICES];
        int n_legal[2] = {0, 0};
        if (kind == 2)
          for (int p = 0; p < 2; p++) {
            n_legal[p] = (int)varint();
            if (n_legal[p] > PS_MAX_CHOICES) die("more legal choices than PS_MAX_CHOICES");
            for (int i = 0; i < n_legal[p]; i++) legal[p][i] = (ps_choice)varint();
          }
        else if (kind != 3) die("a decision point was expected");
        if (alive) {
          points++;
          bool bad = code != PS_OK || what;
          int g1 = 0, g2 = 0, got = code == PS_OK ? ps_request(&b, &g1, &g2) : 0;
          if (!bad && !same_state(dx, &b, false)) { bad = true; what = "another state"; }
          if (!bad && !derived_state(dx, &b)) { bad = true; what = "a stale mask, or stale volatile bits (derived_state)"; }
          if (!bad && (got != req || g1 != a1 || g2 != a2)) { bad = true; what = "another request"; }
          for (int p = 0; p < 2 && !bad && kind == 2; p++) {
            ps_choice mine_[PS_MAX_CHOICES];
            int n = ps_legal_choices(&b, p, mine_);
            if (n != n_legal[p] || memcmp(mine_, legal[p], sizeof mine_[0] * (size_t)n)) { bad = true; what = p ? "other legal choices for player 2" : "other legal choices for player 1"; }
          }
          if (!bad && asked && !same_answers(dx, &b, differ < show)) { bad = true; what = "another answer of the damage query"; }
          if (bad) {
            alive = false;
            if (code == PS_ERR_UNPORTED) { gaps++; unported[ps_error_detail()]++; }
            else {
              differ++;
              if (differ <= show) {
                printf("%s: decision %d, turn %d: ", name, decision, b.turn);
                int d = ps_error_detail();
                if (code == PS_ERR_TAPE) {
                  printf("draw %u: c asks roll(%d, %d)", rng.count, d >> 16, d & 0xffff);
                  if (rng.count < n_draws) printf(", the reference drew roll(%d, %d) = %d\n", draws[rng.count].lo, draws[rng.count].hi, draws[rng.count].value);
                  else printf(", the reference drew no more (%u in the step)\n", n_draws);
                } else if (code != PS_OK) printf("error %d (detail %d)\n", code, d);
                else if (rng.count < n_draws) printf("%s: %u of %u, next roll(%d, %d)\n", what, rng.count, n_draws, draws[rng.count].lo, draws[rng.count].hi);
                else printf("%s\n", what);
                if (decision) {
                  printf("  after ");
                  print_choice(dx, &before, 0, c1);
                  printf(" | ");
                  print_choice(dx, &before, 1, c2);
                  printf("; %u draws:", n_draws);
                  for (uint32_t i = 0; i < n_draws && i < 40; i++) printf(" %d/%d", draws[i].value, draws[i].hi);
                  printf("\n");
                }
                if (code == PS_OK || code == PS_ERR_TAPE || verbose) same_state(dx, &b, true);
                if (got != req) printf("    request: haskell %d (%d %d), c %d (%d %d)\n", req, a1, a2, got, g1, g2);
              }
            }
          }
        }
        if (kind == 3) break;
        c1 = (ps_choice)varint();
        c2 = (ps_choice)varint();
        for (int64_t picks = varint(); picks > 0; picks--) ps_rng_roll(&gen, 0, 1); /* the chooser's own draws: one step of the generator each */
        read_draws();
        if (!alive) continue;
        if (seeded && !same_generator(&gen)) what = "SplitMix64 gives another draw";
        total_draws += n_draws;
        before = b;
        ps_rng_replay(&rng, draws, n_draws);
        code = ps_step(&b, dx, c1, c2, &rng);
        if (code == PS_OK && rng.count != n_draws) what = "fewer draws than the reference";
      }
      agree += alive;
    }
    if (in != stdin) fclose(in);
  }
  printf("%ld battles: %ld agree, %ld differ, %ld stop at a handler that is not ported; %ld decision points and %ld draws compared\n", battles, agree, differ, gaps, points, total_draws);
  if (asked_total.points) print_asked();
  if (gaps) {
    printf("not ported:");
    for (int left = 40; left--;) {
      int best = -1;
      for (int i = 0; i < N_COUNT; i++) if (unported[i] && (best < 0 || unported[i] > unported[best])) best = i;
      if (best < 0) break;
      printf(" %s %d", ps_dex_name(dx, "n_natives", best), unported[best]);
      unported[best] = 0;
    }
    printf("\n");
  }
  if (covered) {
#ifdef PS_COVERAGE
    FILE *out = fopen(covered, "a");
    if (!out) die(covered);
    for (int i = 0; i < N_COUNT; i++) if (ps_covered[i]) fprintf(out, "%s %ld\n", ps_dex_name(dx, "n_natives", i), ps_covered[i]);
    fclose(out);
#else
    die("--covered needs a build with COVERAGE=1");
#endif
  }
  ps_dex_free(dx);
  return differ || gaps ? 1 : 0;
}
