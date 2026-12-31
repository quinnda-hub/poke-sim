/* Reading a PSCO stream (c-backend/oracle): the parts that the replay and the benchmark share. The format is written by playB of oracle/Main.hs. */
#ifndef PSCO_H
#define PSCO_H

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "ps_internal.h"

static const char *psco_program = "psco";
static FILE *in;
static _Noreturn void die(const char *why) { fprintf(stderr, "%s: %s\n", psco_program, why); exit(2); }
static inline int byte(void) { int c = getc_unlocked(in); if (c == EOF) die("the stream ends early"); return c; }
static inline int64_t varint(void) {
  uint64_t w = 0;
  for (int s = 0;; s += 7) { int c = byte(); w |= (uint64_t)(c & 127) << s; if (c < 128) break; }
  return (int64_t)(w >> 1) ^ -(int64_t)(w & 1);
}
static inline uint64_t word(int n) { uint64_t w = 0; for (int i = 0; i < n; i++) w |= (uint64_t)byte() << (8 * i); return w; }

static inline void open_stream(const char *file, const ps_dex *dx) {
  in = strcmp(file, "-") ? fopen(file, "rb") : stdin;
  if (!in) die(file);
  if (word(4) != 0x4f435350u || word(4) != 1) die("not a PSCO stream of version 1");
  if (word(8) != ps_dex_hash(dx)) die("the stream was made with another dex");
  if (word(4) != PS_SECTIONS) die("the stream has another number of sections");
}

static inline void read_team(ps_team *t) {
  t->n = (int)varint();
  if (t->n > PS_TEAM) die("a team of more than six");
  for (int i = 0; i < t->n; i++) {
    ps_set *s = &t->sets[i];
    s->species = (int16_t)varint(); s->ability = (int16_t)varint(); s->item = (int16_t)varint(); s->level = (uint8_t)varint(); s->nature = (uint8_t)varint();
    s->gender = (int8_t)varint(); s->tera_type = (int8_t)varint(); s->shiny = (uint8_t)varint();
    for (int k = 0; k < 6; k++) s->evs[k] = (uint8_t)varint();
    for (int k = 0; k < 6; k++) s->ivs[k] = (uint8_t)varint();
    s->n_moves = (uint8_t)varint();
    if (s->n_moves > PS_MOVES) die("a set of more than four moves");
    for (int k = 0; k < s->n_moves; k++) s->moves[k] = (int16_t)varint();
  }
}

static inline void skip_ints(int64_t n) { while (n-- > 0) varint(); }
/* The team pairs of a stream's first battles, whose play is skipped. */
static inline int read_pairs(const ps_dex *dx, const char *file, ps_team pairs[][2], int most) {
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
      if (kind == 4) { skip_ints(varint()); continue; }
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
#endif
