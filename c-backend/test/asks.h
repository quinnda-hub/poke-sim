/* The damage query against the reference's answers: the record that oracle/Ask.hs writes for a decision point. */
#ifndef ASKS_H
#define ASKS_H

static int64_t *asks; /* the record's numbers */
static size_t asks_n, asks_room, asks_at;
static void read_asks(void) {
  int64_t n = varint();
  if (n < 0 || n > 1 << 24) die("a damage query record too long to be one");
  if ((size_t)n > asks_room) {
    asks = realloc(asks, sizeof *asks * (asks_room = (size_t)n));
    if (!asks) die("out of memory");
  }
  asks_n = (size_t)n;
  for (size_t i = 0; i < asks_n; i++) asks[i] = varint();
}
static int64_t take(void) { if (asks_at >= asks_n) die("a damage query record ends early"); return asks[asks_at++]; }
/* A number of the record that must lie in [lo, hi], before it is narrowed or indexes anything. */
static int64_t take_in(int64_t lo, int64_t hi) {
  int64_t v = take();
  if (v < lo || v > hi) die("a number of a damage query record is out of its range");
  return v;
}
static int take_int(void) { return (int)take_in(INT32_MIN, INT32_MAX); }
static void take_team(ps_team *t) {
  t->n = (int)take_in(0, PS_TEAM);
  for (int i = 0; i < t->n; i++) {
    ps_set *s = &t->sets[i];
    *s = (ps_set){0};
    s->species = (int16_t)take_in(INT16_MIN, INT16_MAX); s->ability = (int16_t)take_in(INT16_MIN, INT16_MAX); s->item = (int16_t)take_in(INT16_MIN, INT16_MAX);
    s->level = (uint8_t)take_in(0, UINT8_MAX); s->nature = (uint8_t)take_in(0, UINT8_MAX);
    s->gender = (int8_t)take_in(INT8_MIN, INT8_MAX); s->tera_type = (int8_t)take_in(INT8_MIN, INT8_MAX); s->shiny = (uint8_t)take_in(0, UINT8_MAX);
    for (int k = 0; k < 6; k++) s->evs[k] = (uint8_t)take_in(0, UINT8_MAX);
    for (int k = 0; k < 6; k++) s->ivs[k] = (uint8_t)take_in(0, UINT8_MAX);
    s->n_moves = (uint8_t)take_in(0, PS_MOVES);
    for (int k = 0; k < s->n_moves; k++) s->moves[k] = (int16_t)take_in(INT16_MIN, INT16_MAX);
  }
}

static const char *const answer_names[] = {"ok", "no damage", "immune", "unexpected draw", "invalid", "stand-in", "error"};
enum { N_ANSWERS = PS_DAMAGE_ERROR + 1 };
static struct {
  long points, move_points, queries[N_ANSWERS], can_crit, always_crits, cells[N_ANSWERS], replaced_cells[N_ANSWERS], states, drew;
} asked_total;

static int64_t state_hash(const ps_battle *b) { /* 'hashOf' */
  static int64_t v[PS_SECTION_WORDS];
  uint64_t h = 14695981039346656037u;
  for (int s = 0; s < PS_SECTIONS; s++) {
    int n = ps_canon(b, s, v, NULL);
    if (n < 0) die("the canonical state is longer than PS_SECTION_WORDS");
    h = (h ^ (uint64_t)n) * 1099511628211u;
    for (int i = 0; i < n; i++) h = (h ^ (uint64_t)v[i]) * 1099511628211u;
  }
  return (int64_t)h;
}

static const char *mon_name(const ps_dex *dx, const ps_battle *b, int p, int o) { return o >= 0 && o < b->sides[p].n_mons ? ps_dex_name(dx, "n_species", b->sides[p].mons[o].species) : "?"; }
static const char *slot_name(const ps_dex *dx, const ps_battle *b, int p, int o, int slot) {
  return o >= 0 && o < b->sides[p].n_mons && slot >= 0 && slot < b->sides[p].mons[o].n_moves ? ps_dex_name(dx, "n_moves", b->sides[p].mons[o].moves[slot].move) : "?";
}
static void print_out(const char *who, const ps_damage_out *o) {
  printf("    %s: %s, reason %d, draw [%d, %d), crit %d/%d, rolls", who, answer_names[o->status < N_ANSWERS ? o->status : PS_DAMAGE_ERROR], o->reason, o->draw_lo, o->draw_hi, o->crit_num, o->crit_den);
  for (int i = 0; i < 16; i++) printf(" %d", o->rolls[i]);
  printf(" | crit");
  for (int i = 0; i < 16; i++) printf(" %d", o->crit_rolls[i]);
  printf("\n");
}

static bool same_queries(const ps_dex *dx, const ps_battle *b, bool print) {
  bool same = true;
  for (int64_t n = take_in(0, 1024); n > 0; n--) {
    int p = (int)take_in(0, 1), slot = (int)take_in(-1, 4), tera = (int)take_in(0, 1), high = -1, low = -1;
    ps_damage_out want_out, got;
    memset(&want_out, 0, sizeof want_out);
    memset(&got, 0x55, sizeof got); /* whatever was there */
    want_out.status = (uint8_t)take_in(0, N_ANSWERS - 1); want_out.reason = (uint8_t)take_in(0, UINT8_MAX);
    want_out.draw_lo = take_int(); want_out.draw_hi = take_int();
    want_out.crit_num = take_int(); want_out.crit_den = take_int();
    for (int i = 0; i < 16; i++) want_out.rolls[i] = take_int();
    for (int i = 0; i < 16; i++) want_out.crit_rolls[i] = take_int();
    int r_status = (int)take_in(0, N_ANSWERS - 1), r_high = take_int(), r_low = take_int();
    int status = ps_damage_query(b, dx, p, slot, tera, &got), range = ps_damage_range(b, dx, p, slot, tera, &high, &low);
    asked_total.queries[want_out.status]++;
    asked_total.can_crit += want_out.crit_num == 1 && want_out.crit_den > 1;
    asked_total.always_crits += want_out.crit_num == 1 && want_out.crit_den == 1;
    bool q = status == got.status && !memcmp(&want_out, &got, sizeof got), r = range == r_status && high == r_high && low == r_low;
    if (q && r) continue;
    same = false;
    if (!print) continue;
    print = false; /* the first of a point is enough */
    int o = b->sides[p].slots[0];
    printf("  %s of %s against %s%s (player %d, slot %d):\n", slot_name(dx, b, p, o, slot), mon_name(dx, b, p, o), mon_name(dx, b, !p, b->sides[!p].slots[0]), tera ? ", Terastallizing" : "", p + 1, slot);
    if (!q) { print_out("haskell", &want_out); print_out("c      ", &got); }
    if (!r) printf("    range: haskell %s %d %d, c %s %d %d\n", answer_names[r_status], r_high, r_low, answer_names[range], high, low);
    if (status == PS_DAMAGE_ERROR || range == PS_DAMAGE_ERROR) printf("    error detail %d\n", ps_error_detail());
  }
  return same;
}

static bool same_batch(const ps_dex *dx, const ps_battle *b, bool print) {
  enum { MAX_CELLS = 512 };
  static ps_team teams[2];
  static ps_damage_cell cells[MAX_CELLS];
  static ps_damage_cell_out want_rows[MAX_CELLS], got[MAX_CELLS];
  static ps_battle b1, with;
  bool has[2], same = true;
  has[0] = take_in(0, 1);
  has[1] = take_in(0, 1);
  for (int p = 0; p < 2; p++) {
    if (!has[p]) continue;
    take_team(&teams[p]);
    /* (ps_replace_sets is the engine's own, for sets that ps_damage_batch has looked at) */
    if (teams[p].n != b->sides[p].n_mons) die("a damage query record replaces another number of sets than the side has");
    for (int i = 0; i < teams[p].n; i++) if (!set_ok(dx, &teams[p].sets[i])) die("a damage query record has a set that is not one of this dex");
  }
  const ps_team *const given[2] = {has[0] ? &teams[0] : NULL, has[1] ? &teams[1] : NULL};
  uint8_t unsupported[2] = {0, 0};
  if (ps_replace_sets(b, dx, given, &b1, unsupported) != PS_DAMAGE_OK) { same = false; if (print) printf("  replacing the sets failed (detail %d)\n", ps_error_detail()); }
  if (state_hash(&b1) != take()) { same = false; if (print) printf("  the battle with replaced sets has another state\n"); }
  if (!masks_follow(dx, &b1)) { same = false; if (print) printf("  the battle with replaced sets has a stale mask\n"); }
  int n = (int)take_in(0, MAX_CELLS);
  for (int i = 0; i < n; i++) {
    cells[i].player = (int8_t)take_in(0, 1); /* the other three are out of their ranges in some cells, on purpose */
    cells[i].attacker = (int8_t)take_in(INT8_MIN, INT8_MAX); cells[i].move_slot = (int8_t)take_in(INT8_MIN, INT8_MAX); cells[i].defender = (int8_t)take_in(INT8_MIN, INT8_MAX);
    cells[i].tera = (int8_t)take_in(0, 1);
    want_rows[i].status = (int32_t)take_in(0, N_ANSWERS - 1); want_rows[i].high = take_int(); want_rows[i].low = take_int();
    (has[0] || has[1] ? asked_total.replaced_cells : asked_total.cells)[want_rows[i].status]++;
  }
  memset(got, 0x55, sizeof got);
  int code = ps_damage_batch(b, dx, given[0], given[1], cells, n, got);
  if (code != PS_OK) { same = false; if (print) printf("  the batch refused its teams (%d)\n", code); }
  for (int i = 0, shown = 0; i < n; i++) {
    if (!memcmp(&got[i], &want_rows[i], sizeof got[i])) continue;
    same = false;
    if (!print || shown++ == 3) break;
    const ps_damage_cell *c = &cells[i];
    printf("  cell %d%s: %s of %s against %s%s (player %d, %d to %d): haskell %s %d %d, c %s %d %d\n", i, has[0] || has[1] ? " with replaced sets" : "", slot_name(dx, &b1, c->player, c->attacker, c->move_slot), mon_name(dx, b, c->player, c->attacker),
           mon_name(dx, b, !c->player, c->defender), c->tera ? ", Terastallizing" : "", c->player + 1, c->attacker, c->defender, answer_names[want_rows[i].status], want_rows[i].high, want_rows[i].low,
           answer_names[got[i].status >= 0 && got[i].status < N_ANSWERS ? got[i].status : PS_DAMAGE_ERROR], got[i].high, got[i].low);
  }
  for (int64_t k = take_in(0, 1024); k > 0; k--) {
    int in[2];
    for (int p = 0; p < 2; p++) in[p] = (int)take_in(-1, b1.sides[p].n_mons - 1);
    int nt = (int)take_in(0, 1), made = (int)take_in(0, 1), lo = take_int(), hi = take_int();
    int64_t hash = take();
    int got_made = ps_with_pair(&b1, dx, in, nt, &with);
    asked_total.states++;
    asked_total.drew += !made;
    int detail = ps_error_detail();
    bool one = made ? got_made == PS_DAMAGE_OK && state_hash(&with) == hash : got_made == PS_DAMAGE_UNEXPECTED_DRAW && detail >> 16 == lo && (detail & 0xffff) == hi;
    if (one && !masks_follow(dx, &with)) { one = false; if (print) printf("  a stale mask:"); }
    if (one) continue;
    if (print && same) printf("  %d and %d come in%s: haskell %s [%d, %d), c %s (detail %d)%s\n", in[0], in[1], nt ? ", next turn" : "", made ? "makes the state" : "draws", lo, hi, answer_names[got_made], detail, made && got_made == PS_DAMAGE_OK ? ": another state" : "");
    same = false;
  }
  return same;
}

/* Whether every answer of the record is the C engine's too, and the battle is as it was. */
static bool same_answers(const ps_dex *dx, const ps_battle *b, bool print) {
  static ps_battle was;
  int a1, a2;
  memcpy(&was, b, sizeof was);
  asks_at = 0;
  asked_total.points++;
  asked_total.move_points += ps_request(b, &a1, &a2) == PS_REQ_MOVE && a1 && a2;
  bool same = same_queries(dx, b, print);
  for (int64_t n = take_in(0, 64); n > 0; n--) same &= same_batch(dx, b, print);
  if (asks_at != asks_n) die("a damage query record is longer than it says");
  if (memcmp(&was, b, sizeof was)) { same = false; if (print) printf("  the query changed the battle\n"); }
  return same;
}
/* tools/check.sh adds up the numbers of these lines over its processes: they are key=value. */
static void print_asked(void) {
  printf("asked: points=%ld at_a_move=%ld states=%ld drew=%ld\n", asked_total.points, asked_total.move_points, asked_total.states, asked_total.drew);
  const long *const rows[3] = {asked_total.queries, asked_total.cells, asked_total.replaced_cells};
  static const char *const names[3] = {"query", "cell", "replaced_cell"};
  for (int r = 0; r < 3; r++) {
    printf("asked:");
    for (int i = 0; i < N_ANSWERS; i++) {
      printf(" %s:", names[r]);
      for (const char *c = answer_names[i]; *c; c++) putchar(*c == ' ' ? '_' : *c);
      printf("=%ld", rows[r][i]);
    }
    printf("\n");
  }
  printf("asked: query:can_crit=%ld query:always_crits=%ld\n", asked_total.can_crit, asked_total.always_crits);
}
#endif
