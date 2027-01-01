/* 'speedSortWith' of Engine.Chance: Showdown's speedSort, whose ties are shuffled with draws. The template sorts an array of small values;
 * PS_CMP(x, y) is negative, zero or positive as x goes before, ties with, or goes after y. */
#define PS_SPEED_SORT(name, type, PS_CMP)                                                        \
  static void name(ps_env *E, type *at, int n) {                                                 \
    if (n < 2) return;                                                                           \
    if (n == 2) {                                                                                \
      int c = PS_CMP(E, at[0], at[1]);                                                           \
      if (c > 0 || (c == 0 && roll(E, 0, 2) != 0)) { type t = at[0]; at[0] = at[1]; at[1] = t; } \
      return;                                                                                    \
    }                                                                                            \
    uint8_t tied[PS_MAX_HANDLERS];                                                               \
    for (int sorted = 0; sorted + 1 < n;) {                                                      \
      int k = 1, best = sorted;                                                                  \
      tied[0] = (uint8_t)sorted;                                                                 \
      for (int i = sorted + 1; i < n; i++) {                                                     \
        int c = PS_CMP(E, at[best], at[i]);                                                      \
        if (c > 0) { best = i; tied[0] = (uint8_t)i; k = 1; }                                    \
        else if (c == 0) tied[k++] = (uint8_t)i;                                                 \
      }                                                                                          \
      for (int i = 0; i < k; i++)                                                                \
        if (tied[i] != sorted + i) { type t = at[sorted + i]; at[sorted + i] = at[tied[i]]; at[tied[i]] = t; } \
      for (int i = sorted; i < sorted + k - 1; i++) { /* 'shuffleRange' */                       \
        int j = roll(E, i, sorted + k);                                                          \
        if (j != i) { type t = at[i]; at[i] = at[j]; at[j] = t; }                                \
      }                                                                                          \
      sorted += k;                                                                               \
    }                                                                                            \
  }
