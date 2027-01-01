/* Reading a PSCO stream (c-backend/oracle): the parts that the replay and the benchmark share. The format is written by playB of oracle/Main.hs. */
#ifndef PSCO_H
#define PSCO_H

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <limits.h>
#include "ps_internal.h"

static const char *psco_program = "psco";
static FILE *in;
static _Noreturn void die(const char *why) { fprintf(stderr, "%s: %s\n", psco_program, why); exit(2); }
static inline int byte(void) { int c = getc_unlocked(in); if (c == EOF) die("the stream ends early"); return c; }
static inline bool flag(void) { int c = byte(); if (c > 1) die("a flag that is neither 0 nor 1"); return c; }
static inline int64_t varint(void) {
  uint64_t w = 0;
  for (int s = 0;; s += 7) {
    int c = byte();
    if (s == 63 && c > 1) die("a number of more than 64 bits");
    w |= (uint64_t)(c & 127) << s;
    if (c < 128) break;
  }
  return (int64_t)(w >> 1) ^ -(int64_t)(w & 1);
}
/* A number of the stream that must lie in [lo, hi]: every count and id is read so, before it is narrowed or indexes anything. */
static inline int64_t number(int64_t lo, int64_t hi) {
  int64_t v = varint();
  if (v < lo || v > hi) die("a number out of its range");
  return v;
}
static inline uint64_t word(int n) { uint64_t w = 0; for (int i = 0; i < n; i++) w |= (uint64_t)byte() << (8 * i); return w; }

static inline void open_stream(const char *file, const ps_dex *dx) {
  in = strcmp(file, "-") ? fopen(file, "rb") : stdin;
  if (!in) die(file);
  if (word(4) != 0x4f435350u || word(4) != 8) die("not a PSCO stream of version 8");
  if (word(8) != ps_dex_hash(dx)) die("the stream was made with another dex");
  if (word(4) != PS_SECTIONS) die("the stream has another number of sections");
}

/* Whether another battle follows, after n of this stream. A stream ends with a record that has the number of its battles, and nothing behind it: one that stops without it is not whole. */
static inline bool another_battle(int64_t n) {
  int c = byte();
  if (c == 1) return true;
  if (c != 5) die("a battle was expected");
  if (varint() != n) die("the stream has another number of battles than it says");
  if (getc_unlocked(in) != EOF || ferror(in)) die("something behind the end of the stream");
  return false;
}

static inline void read_team(ps_team *t) {
  t->n = (int)number(0, PS_TEAM);
  for (int i = 0; i < t->n; i++) {
    ps_set *s = &t->sets[i];
    s->species = (int16_t)number(INT16_MIN, INT16_MAX); s->ability = (int16_t)number(INT16_MIN, INT16_MAX); s->item = (int16_t)number(INT16_MIN, INT16_MAX);
    s->level = (uint8_t)number(0, UINT8_MAX); s->nature = (uint8_t)number(0, UINT8_MAX);
    s->gender = (int8_t)number(INT8_MIN, INT8_MAX); s->tera_type = (int8_t)number(INT8_MIN, INT8_MAX); s->shiny = (uint8_t)number(0, 1);
    for (int k = 0; k < 6; k++) s->evs[k] = (uint8_t)number(0, UINT8_MAX);
    for (int k = 0; k < 6; k++) s->ivs[k] = (uint8_t)number(0, UINT8_MAX);
    s->n_moves = (uint8_t)number(0, PS_MOVES);
    for (int k = 0; k < s->n_moves; k++) s->moves[k] = (int16_t)number(INT16_MIN, INT16_MAX);
  }
}

/* What a step that ended a turn added to 'attackedBy' of each side's active Pokemon (attackedB of oracle/Main.hs). False: the step ended no turn. */
typedef struct { bool stayed; int n; ps_attacker at[PS_MAX_ATTACKERS]; } psco_added;
static inline bool read_added(psco_added a[2]) {
  if (!flag()) return false;
  for (int p = 0; p < 2; p++) {
    a[p].stayed = flag();
    a[p].n = (int)number(0, PS_MAX_ATTACKERS);
    for (int i = 0; i < a[p].n; i++) {
      ps_attacker *at = &a[p].at[i];
      *at = (ps_attacker){0};
      at->source = (int8_t)number(0, 15);
      at->damage = (int16_t)number(INT16_MIN, INT16_MAX);
      at->numeric = (uint8_t)number(0, 1);
      at->move = (int16_t)number(INT16_MIN, INT16_MAX);
      at->physical = (uint8_t)number(0, 1);
    }
  }
  return true;
}

/* 1, 2: the player whose 'testfight' the reference takes; 4, 8: the one whose Pokemon must Struggle */
static inline int player_bits(void) { int m = byte(); if (m > 15) die("bits of more than two players"); return m; }
static inline void skip_ints(int64_t n) { while (n-- > 0) varint(); }
enum { MOST_COUNT = 1 << 24, MOST_NAME = 1 << 16 }; /* more than any count of the stream, and than a battle's name */
/* The team pairs of a stream's first battles, at most `most`. The stream is read to its end, the battles' play and the teams of the others unused, so that one that is cut does not pass. */
static inline int read_pairs(const ps_dex *dx, const char *file, ps_team pairs[][2], int most) {
  int n = 0;
  ps_team unused[2];
  open_stream(file, dx);
  for (; another_battle(n); n++) {
    ps_team *pair = n < most ? pairs[n] : unused;
    if (n == INT_MAX) die("too many battles");
    for (int64_t len = number(0, MOST_NAME); len > 0; len--) byte();
    if (flag()) { word(8); word(8); word(8); }
    read_team(&pair[0]);
    read_team(&pair[1]);
    skip_ints(3 * number(0, MOST_COUNT));
    for (;;) {
      int kind = byte();
      if (kind == 4) { skip_ints(number(0, MOST_COUNT)); continue; }
      if (kind != 2 && kind != 3) die("a decision point was expected");
      for (int s = 0; s < PS_SECTIONS; s++) if (flag()) skip_ints(number(0, PS_SECTION_WORDS));
      skip_ints(3);
      psco_added added[2];
      read_added(added);
      skip_ints(number(0, PS_MAX_CHOICES));
      skip_ints(number(0, PS_MAX_CHOICES));
      player_bits();
      if (kind == 3) { skip_ints(2); break; }
      skip_ints(2);
      skip_ints(3 * number(0, MOST_COUNT));
      skip_ints(3 * number(0, MOST_COUNT));
    }
  }
  fclose(in);
  return n < most ? n : most;
}
#endif
