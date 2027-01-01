/* Chance: src/Engine/Chance.hs. One draw is one step of the generator whatever its range, so a draw may never be skipped. */
#ifndef PS_RNG_H
#define PS_RNG_H

#include "pokesim_c.h"

static inline uint64_t ps_mix64(uint64_t z) {
  z = (z ^ (z >> 33)) * 0xff51afd7ed558ccdULL;
  z = (z ^ (z >> 33)) * 0xc4ceb9fe1a85ec53ULL;
  return z ^ (z >> 33);
}

/* 'Sample' of Engine.Chance: the high half of the word, scaled to the range. */
static inline int ps_sample(ps_rng *r, int lo, int hi) {
  r->seed += r->gamma;
  uint64_t w = ps_mix64(r->seed);
  r->count++;
  /* in 64 bits: hi - lo of a wide interval does not fit in an int */
  return (int)(lo + (int64_t)(((w >> 32) * (uint64_t)((int64_t)hi - lo)) >> 32));
}

#endif
