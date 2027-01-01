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

enum { MAX_DRAWS = 4096 };
static ps_draw draws[MAX_DRAWS];
static uint32_t n_draws;
static void read_draws(void) {
  n_draws = (uint32_t)number(0, MAX_DRAWS);
  for (uint32_t i = 0; i < n_draws; i++) {
    draws[i].lo = (int32_t)number(INT32_MIN, INT32_MAX);
    draws[i].hi = (int32_t)number(INT32_MIN, INT32_MAX);
    draws[i].value = (int32_t)number(INT32_MIN, INT32_MAX);
  }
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
    if (!flag()) continue;
    n_want[s] = (int)number(0, PS_SECTION_WORDS);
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
/* What the engine says to a 'testfight' of player p here, with a legal choice of the other where that one is asked. */
static int probe_code(const ps_dex *dx, const ps_battle *b, int p, bool other_asked, const ps_choice *others) {
  static ps_battle c;
  ps_choice x[2] = {PS_CHOICE_NONE, PS_CHOICE_NONE};
  ps_rng r;
  x[p] = PS_CHOICE_TESTFIGHT;
  if (other_asked) x[!p] = others[0];
  ps_rng_seed(&r, 1);
  ps_battle_clone(&c, b);
  return ps_step(&c, dx, x[0], x[1], &r);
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
    if (n < 0) { printf("    section %d: the canonical state is longer than PS_SECTION_WORDS\n", s); continue; }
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

/* The reference's whole list of 'attackedBy' after a step, put together from the C engine's kept and forgotten entries, against what it must be: the entries of
 * before the step whose source is still active, when the Pokemon stayed in, and then the reference's new ones. A step that ended no turn forgot nothing. */
static long turns_ended, forgotten_compared;
static bool same_attackers(const ps_battle *was, const ps_battle *b, bool ended, const psco_added added[2], bool print) {
  turns_ended += ended;
  for (int p = 0; p < 2; p++) {
    const ps_side *s = &b->sides[p], *s0 = &was->sides[p];
    int n = s->n_attackers, f = s->n_forgotten, before = s->forgotten_before;
    bool ok = n + f <= PS_MAX_ATTACKERS && before <= f && (f == 0 || (ended && n >= 1 && n <= 2));
    if (ok && ended) {
      ps_attacker all[PS_MAX_ATTACKERS], want_[2 * PS_MAX_ATTACKERS];
      const ps_attacker *gone = s->attackers + n;
      int m = 0, k = 0;
      for (int i = 0; i < before; i++) all[m++] = gone[i];
      if (n > 0) all[m++] = s->attackers[0];
      for (int i = before; i < f; i++) all[m++] = gone[i];
      for (int i = 1; i < n; i++) all[m++] = s->attackers[i];
      if (added[p].stayed && s0->att_owner == s->slots[0]) {
        for (int i = 0; i < s0->n_attackers; i++) {
          int a = s0->attackers[i].source;
          if (!b->sides[a >> 3 & 1].mons[a & 7].active) continue;
          want_[k] = s0->attackers[i];
          want_[k++].this_turn = 0;
        }
      }
      for (int i = 0; i < added[p].n; i++) want_[k++] = added[p].at[i];
      ok = m == k;
      for (int i = 0; i < m && ok; i++) {
        const ps_attacker *x = &all[i], *y = &want_[i];
        ok = x->source == y->source && x->damage == y->damage && x->move == y->move && x->numeric == y->numeric && x->this_turn == y->this_turn && x->physical == y->physical;
      }
      forgotten_compared += ok ? f : 0;
      if (!ok && print) printf("    player %d: %d entries of 'attackedBy' put together, %d expected\n", p + 1, m, k);
    }
    if (!ok) return false;
  }
  return true;
}

static void print_choice(const ps_dex *dx, const ps_battle *b, int p, ps_choice c) {
  const ps_side *s = &b->sides[p];
  int arg = PS_CHOICE_ARG(c);
  const ps_mon *m = &s->mons[s->slots[0]];
  switch (PS_CHOICE_KIND(c)) {
    case PS_CHOICE_NONE: printf("-"); break;
    case PS_CHOICE_TEAM: printf("team %d..", arg & 7); break;
    case PS_CHOICE_MOVE: case PS_CHOICE_MOVE_TERA:
      printf("%s: move %d (%s)%s", ps_dex_name(dx, "n_species", m->species), arg, arg >= 1 && arg <= m->n_moves ? ps_dex_name(dx, "n_moves", m->moves[arg - 1].move) : "?", PS_CHOICE_KIND(c) == PS_CHOICE_MOVE_TERA ? " terastallize" : "");
      break;
    case PS_CHOICE_SWITCH: printf("%s: switch %d (%s)", ps_dex_name(dx, "n_species", m->species), arg, arg >= 1 && arg <= s->n_mons ? ps_dex_name(dx, "n_species", s->mons[s->slots[arg - 1]].species) : "?"); break;
    default: printf("testfight");
  }
}

int main(int argc, char **argv) {
  psco_program = "ps_replay";
  if (argc < 2) die("usage: ps_replay DEX [-v] [-k N] [--part I/N] [--only NAME] [FILE...]");
  char error[256];
  ps_dex *dx = ps_dex_load(argv[1], error, sizeof error);
  if (!dx) die(error);
  enum { MAX_FILES = 64 };
  const char *files[MAX_FILES], *only = NULL, *covered = NULL;
  int n_files = 0, verbose = 0, show = 5, part = 0, parts = 1;
  for (int i = 2; i < argc; i++) {
    if (!strcmp(argv[i], "-v")) verbose = 1;
    else if (!strcmp(argv[i], "-k") && i + 1 < argc) show = atoi(argv[++i]);
    else if (!strcmp(argv[i], "--only") && i + 1 < argc) only = argv[++i];
    else if (!strcmp(argv[i], "--covered") && i + 1 < argc) covered = argv[++i];
    else if (!strcmp(argv[i], "--part") && i + 1 < argc) {
      int used = 0;
      const char *at = argv[++i];
      if (sscanf(at, "%d/%d%n", &part, &parts, &used) != 2 || at[used] || parts <= 0 || part < 0 || part >= parts) die("--part I/N, with 0 <= I < N");
    }
    else if (n_files < MAX_FILES) files[n_files++] = argv[i];
    else die("more than 64 files");
  }
  if (!n_files) files[n_files++] = "-";
#ifndef PS_COVERAGE
  if (covered) die("--covered needs a build with COVERAGE=1");
#endif
  static int unported[N_COUNT];
  long battles = 0, named = 0, agree = 0, differ = 0, gaps = 0, points = 0, total_draws = 0, index = 0;
  static ps_battle b, before, own; /* own: a seeded battle once more, on the generator itself and not on the tape */
  for (int f = 0; f < n_files; f++) {
    open_stream(files[f], dx);
    for (int64_t n = 0; another_battle(n); n++) {
      static char name[MOST_NAME + 1];
      int64_t len = number(0, MOST_NAME);
      for (int64_t i = 0; i < len; i++) name[i] = (char)byte();
      name[len] = 0;
      bool seeded = flag();
      ps_rng gen = {0}, rng, live = {0};
      uint64_t drawn = 0; /* how often the generator has been asked */
      bool seeds = true;
      if (seeded) { /* the seed, and the two words that 'mkSMGen' makes of it */
        ps_rng_seed(&gen, word(8));
        uint64_t seed = word(8), gamma = word(8);
        seeds = gen.seed == seed && gen.gamma == gamma;
        live = gen;
        gen.seed = seed, gen.gamma = gamma; /* (the draws after it are judged for themselves) */
      }
      static ps_team t1, t2;
      read_team(&t1);
      read_team(&t2);
      memset(n_want, 0, sizeof n_want);
      read_draws();
      bool meant = !only || strstr(name, only), mine = index++ % parts == part && meant, alive = mine;
      named += meant;
      battles += mine;
      total_draws += mine ? n_draws : 0;
      const char *what = NULL;
      int code = PS_OK, decision = 0;
      if (alive) {
        ps_rng_replay(&rng, draws, n_draws);
        code = ps_battle_init(&b, dx, &t1, &t2, &rng);
        if (code == PS_OK && rng.count != n_draws) what = "fewer draws than the reference";
        if (seeded && !same_generator(&gen)) what = "SplitMix64 gives another draw";
        if (seeded && code == PS_OK && !what && (ps_battle_init(&own, dx, &t1, &t2, &live) != PS_OK || live.seed != gen.seed || live.count != (drawn += n_draws))) what = "the battle made from the seed draws otherwise";
        if (!seeds) what = "ps_rng_seed makes another generator of the seed";
      }
      ps_choice c1 = 0, c2 = 0;
      for (;; decision++) {
        int kind = byte();
        bool asked = kind == 4;
        if (asked) { read_asks(); kind = byte(); }
        if (kind != 2 && kind != 3) die("a decision point was expected");
        read_state();
        int req = (int)number(0, 15), a1 = (int)number(0, 1), a2 = (int)number(0, 1);
        static psco_added added[2];
        bool ended = read_added(added);
        ps_choice legal[2][PS_MAX_CHOICES];
        int n_legal[2] = {0, 0};
        for (int p = 0; p < 2; p++) {
          n_legal[p] = (int)number(0, PS_MAX_CHOICES);
          for (int i = 0; i < n_legal[p]; i++) legal[p][i] = (ps_choice)number(0, INT32_MAX);
        }
        int bits = player_bits();
        int64_t left_draws = 0, left_choices = 0; /* of the recording, at the battle's end */
        if (kind == 3) { left_draws = number(0, MOST_COUNT); left_choices = number(0, MOST_COUNT); }
        if (alive) {
          points++;
          bool bad = code != PS_OK || what;
          int g1 = 0, g2 = 0, got = code == PS_OK ? ps_request(&b, &g1, &g2) : 0;
          if (!bad && !same_state(dx, &b, false)) { bad = true; what = "another state"; }
          if (!bad && seeded && (!same_state(dx, &own, false) || memcmp(&own, &b, sizeof b))) { bad = true; what = "another state of the battle played from the seed"; }
          if (!bad && !derived_state(dx, &b)) { bad = true; what = "a stale mask, or stale volatile bits (derived_state)"; }
          if (!bad && (got != req || g1 != a1 || g2 != a2)) { bad = true; what = "another request"; }
          if (!bad && (ps_is_terminal(&b) != (req < PS_REQ_TEAM) || ps_winner(&b) != (req == PS_REQ_P1_WON ? 0 : req == PS_REQ_P2_WON ? 1 : -1))) { bad = true; what = "another end"; }
          for (int p = 0; p < 2 && !bad; p++) if (!ps_must_struggle(&b, p) != !(bits >> (2 + p) & 1)) { bad = true; what = p ? "another answer of ps_must_struggle for player 2" : "another answer of ps_must_struggle for player 1"; }
          for (int p = 0; p < 2 && !bad; p++) {
            ps_choice mine_[PS_MAX_CHOICES];
            int n = ps_legal_choices(&b, p, mine_);
            if (n != n_legal[p] || memcmp(mine_, legal[p], sizeof mine_[0] * (size_t)n)) { bad = true; what = p ? "other legal choices for player 2" : "other legal choices for player 1"; }
          }
          for (int p = 0; p < 2 && !bad; p++) {
            int say = bits >> p & 1 ? PS_OK : !a1 && !a2 ? PS_ERR_FINISHED : (p ? a2 : a1) ? PS_ERR_ILLEGAL : PS_ERR_UNEXPECTED;
            if (probe_code(dx, &b, p, p ? a1 : a2, legal[!p]) != say) { bad = true; what = p ? "testfight taken or refused otherwise for player 2" : "testfight taken or refused otherwise for player 1"; }
          }
          if (!bad && !same_attackers(&before, &b, ended, added, differ < show)) { bad = true; what = "another list of attackers put together from the kept and the forgotten entries"; }
          if (!bad && asked && !same_answers(dx, &b, differ < show)) { bad = true; what = "another answer of the damage query"; }
          if (!bad && (left_draws || left_choices)) {
            alive = false;
            if (++differ <= show) printf("%s: the battle ends with %lld draws and %lld choices of the recording left over\n", name, (long long)left_draws, (long long)left_choices);
          }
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
        c1 = (ps_choice)number(0, INT32_MAX);
        c2 = (ps_choice)number(0, INT32_MAX);
        read_draws(); /* the chooser's own, where it uses the battle's generator: one for each player who is asked, an index of the legal choices */
        if (alive && n_draws) {
          drawn += n_draws;
          if (!same_generator(&gen) || !same_generator(&live)) what = "SplitMix64 gives the chooser another draw";
          uint32_t k = 0;
          for (int p = 0; p < 2; p++) {
            if (!(p ? a2 : a1)) continue;
            if (k == n_draws || draws[k].lo != 0 || draws[k].hi != n_legal[p] || legal[p][draws[k].value] != (p ? c2 : c1)) what = "the chooser's draw names another choice";
            k++;
          }
          if (k != n_draws) what = "the chooser drew for another number of players";
        }
        read_draws();
        if (!alive) continue;
        if (seeded && !same_generator(&gen)) what = "SplitMix64 gives another draw";
        total_draws += n_draws;
        before = b;
        ps_rng_replay(&rng, draws, n_draws);
        code = ps_step(&b, dx, c1, c2, &rng);
        if (code == PS_OK && rng.count != n_draws) what = "fewer draws than the reference";
        if (seeded && code == PS_OK && !what && (ps_step(&own, dx, c1, c2, &live) != PS_OK || live.seed != gen.seed || live.count != (drawn += n_draws))) what = "the battle played from the seed draws otherwise";
      }
      agree += alive;
    }
    if (in != stdin) fclose(in);
  }
  if (!index) die("no battle in the input");
  if (!named) die("no battle of the input has the name given with --only");
  if (!battles) die("no battle is in the part given with --part");
  printf("%ld battles: %ld agree, %ld differ, %ld stop at a handler that is not ported; %ld decision points and %ld draws compared\n", battles, agree, differ, gaps, points, total_draws);
  printf("attackers: turns=%ld forgotten=%ld\n", turns_ended, forgotten_compared);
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
    for (int i = 0; i < N_COUNT; i++) if (ps_coverage(i)) fprintf(out, "%s %ld\n", ps_dex_name(dx, "n_natives", i), ps_coverage(i));
    bool lost = ferror(out);
    if (fclose(out) || lost) die(covered);
#endif
  }
  ps_dex_free(dx);
  return differ || gaps ? 1 : 0;
}
