/* The damage query: Engine.DamageQuery. Everything runs on copies of the battle on this stack; the engine's own code runs under a ps_ask, which answers the
 * draws of a hit and refuses every other one. */
#include "ps_internal.h"

static const ps_draw no_tape; /* its address sends every draw to ps_tape_roll */
#define ASK_ENV(battle, dex, k) (ps_env){.b = (battle), .dx = (dex), .rng = &(ps_rng){.tape = &no_tape}, .ask = (k)}

static inline bool alive(const ps_mon *m) { return !m->fainted && m->hp > 0; }
static inline const ps_mon *active_at(const ps_battle *b, int p) { return &b->sides[p].mons[b->sides[p].slots[0]]; }

/* ---- The query */
typedef struct {
  int p, slot;
  bool at_point, tera;
} question;

static int invalid(const ps_battle *b, const question *q) { /* a PS_INVALID_ reason, 0 for none */
  int a1, a2, p = q->p;
  if (q->at_point && (ps_request(b, &a1, &a2) != PS_REQ_MOVE || !a1 || !a2)) return PS_INVALID_REQUEST;
  if (p < 0 || p > 1) return PS_INVALID_SLOT;
  for (int s = 0; s < 2; s++) if (!b->sides[s].has_active || !alive(active_at(b, s))) return PS_INVALID_ACTIVE;
  const ps_mon *m = active_at(b, p);
  if (q->slot < 0 || q->slot >= m->n_moves) return PS_INVALID_SLOT;
  if (q->tera && (b->sides[p].tera_used || m->no_tera || hard_locked(b, p) || ps_must_struggle(b, p))) return PS_INVALID_TERA;
  return 0;
}

/* A move that is no attack, used as it is: the answer comes before anything runs, so no copy of the battle is needed. */
static bool no_attack(const ps_battle *b, const ps_dex *dx, const question *q) { return !q->tera && !dx->moves[active_at(b, q->p)->moves[q->slot].move].damaging; }

/* Steps 1 to 5 of the module comment and the move's own TryHit, on the battle of E: PS_DAMAGE_OK when the hit is next. */
static int prepare(ps_env *E, const question *q, ps_mv *mv, int *reason) {
  int user = active_actor(E, q->p), target = active_actor(E, !q->p);
  int ix = mon_of(E, user)->moves[q->slot].move;
  if (q->tera) {
    terastallize(E, user);
    if (!mon_of(E, user)->terastallized) { *reason = PS_INVALID_OGERPON; return PS_DAMAGE_INVALID; }
  }
  *mv = E->dx->moves[ix];
  mv->external = false;
  mv->source_effect = -1;
  if (!mv->damaging) return PS_DAMAGE_NO_DAMAGE;
  bool goes_on = prepare_move_in_use(E, user, target, mv), still_there = !mon_of(E, user)->fainted;
  int native = move_native(E, mv, EV_TryMove);
  bool charges = native == N_SolarTryMove || native == N_MeteorBeamTryMove || native == N_PhantomForceTryMove || native == N_ElectroShotTryMove;
  ps_relay tried = move_try_move(E, user, target, mv);
  if (charges && tried.tag == R_NULL) { /* the charge turn ends as a use of the move does, then the second turn's TryMove */
    move_after_move(E, user, target, mv);
    run_event(E, EV_AfterMove, user, target, mv, RNONE);
    tried = move_try_move(E, user, target, mv);
  }
  if (!goes_on || !still_there || !mv->damaging || !truthy(tried)) return PS_DAMAGE_NO_DAMAGE;
  if (mv->self_destruct == DESTRUCT_ALWAYS) faint_mon(E, user, user, MOVE_CAUSE);
  if (move_native(E, mv, EV_PrepareHit) == N_FlingPrepareHit && !fling_prepare(E, user, mv)) return PS_DAMAGE_NO_DAMAGE;
  if (!truthy(run_event(E, EV_PrepareHit, user, target, mv, RNONE))) return PS_DAMAGE_NO_DAMAGE;
  if (!mv->ignore_immunity && !(mv->type >= 0 && mv->ignore_immunity_types >> mv->type & 1) && is_immune_ev(E, target, mv->type)) return PS_DAMAGE_IMMUNE;
  mv->hit = 1;
  move_try_hit(E, user, target, mv);
  return PS_DAMAGE_OK;
}

#ifdef PS_COVERAGE
static __attribute__((noinline)) bool same_state(const ps_battle *a, const ps_battle *b) {
  int64_t x[PS_SECTION_WORDS], y[PS_SECTION_WORDS];
  for (int s = 0; s < PS_SECTIONS; s++) {
    int n = ps_canon(a, s, x, NULL);
    if (n < 0 || n != ps_canon(b, s, y, NULL) || memcmp(x, y, sizeof x[0] * (size_t)n)) return false;
  }
  return true;
}
#endif

/* One pass of the hit over the values of the damage roll ('hit_rolls': all of them, or two), with the critical hit's draw answered by crit, on the battle of E, which it changes. */
static int pass(ps_env *E, const question *q, const ps_mv *ready, bool crit, int *n, int32_t out[16], bool *was_crit) {
  int user = active_actor(E, q->p), target = active_actor(E, !q->p);
  ps_mv mv = *ready;
#ifdef PS_COVERAGE
  ps_battle start;
  ps_battle_clone(&start, E->b);
#endif
  *E->ask = (ps_ask){.hit = true, .crit = crit, .will_crit = mv.will_crit};
  int r = hit_rolls(E, user, target, &mv, n, out);
  *was_crit = mv.hit_crit;
#ifdef PS_COVERAGE
  /* the test build: every roll again, as a hit of its own from the same state ('runScript') */
  ps_ask after = *E->ask;
  ps_battle again;
  ps_env F = *E;
  F.b = &again;
  for (int i = 0; i < *n; i++) {
    ps_battle_clone(&again, &start);
    mv = *ready;
    *E->ask = (ps_ask){.hit = true, .crit = crit, .will_crit = mv.will_crit, .roll = (uint8_t)(*n == 2 ? 15 * i : i)};
    int d = hit_damage(&F, user, target, &mv);
    if (r == HIT_NONE ? d != NO_DAMAGE_HIT : d != out[i] || mv.hit_crit != *was_crit) PS_BUG(E);
    /* two runs need not agree in their padding: the canonical state, and the masks from what they are made of */
    if (E->ask->rolled != after.rolled || E->ask->crit_den != after.crit_den || !same_state(&again, E->b) || !masks_follow(E->dx, &again)) PS_BUG(E);
  }
#endif
  for (int i = 0; i < *n && r != HIT_NONE; i++) out[i] = max_i(0, out[i]);
  return r;
}

static __attribute__((noinline)) int range_in(ps_env *E, const question *q, int32_t ends[2], int *reason) { /* 'damageRangeAt' */
  ps_mv mv;
  bool was_crit;
  int32_t rolls[16];
  int r = prepare(E, q, &mv, reason), n = 2;
  if (r != PS_DAMAGE_OK) return r;
  r = pass(E, q, &mv, false, &n, rolls, &was_crit);
  if (r == HIT_NONE) return PS_DAMAGE_NO_DAMAGE;
  if (r == HIT_FIXED && E->ask->crit_den) ps_fail(E, PS_ERR_DRAW, 0); /* "the damage has no random factor" */
  ends[0] = ends[1] = rolls[0];
  for (int i = 1; i < n; i++) {
    ends[0] = max_i(ends[0], rolls[i]);
    ends[1] = min_i(ends[1], rolls[i]);
  }
  return PS_DAMAGE_OK;
}

static __attribute__((noinline)) int query_in(ps_env *E, const question *q, ps_damage_out *out, int *reason) { /* 'damageQuery' */
  ps_mv mv;
  ps_battle ready;
  bool was_crit;
  int r = prepare(E, q, &mv, reason), all = 16;
  if (r != PS_DAMAGE_OK) return r;
  bool again = !mv.will_crit;
  if (again) ps_battle_clone(&ready, E->b);
  r = pass(E, q, &mv, false, &all, out->rolls, &was_crit);
  int den = E->ask->crit_den;
  out->crit_den = 1;
  if (r == HIT_NONE) return PS_DAMAGE_NO_DAMAGE;
  if (r == HIT_FIXED) {
    if (den) ps_fail(E, PS_ERR_DRAW, 0);
    return PS_DAMAGE_OK;
  }
  if (den >= 2) {
    E->b = &ready;
    if (pass(E, q, &mv, true, &all, out->crit_rolls, &was_crit) != HIT_ROLLED) PS_BUG(E);
    if (was_crit) out->crit_den = den;
    else memset(out->crit_rolls, 0, sizeof out->crit_rolls); /* the target cancels it (Shell Armor) */
  } else if (was_crit) memcpy(out->crit_rolls, out->rolls, sizeof out->rolls);
  out->crit_num = was_crit;
  return PS_DAMAGE_OK;
}

/* What a failure inside a query answers; the engine leaves by longjmp ('ps_fail'), so what can fail is out of line. */
static int failed(int code) { return code == PS_ERR_DRAW ? PS_DAMAGE_UNEXPECTED_DRAW : PS_DAMAGE_ERROR; }
static int range_guarded(ps_env *E, const question *q, int32_t ends[2], int *reason) {
  jmp_buf left;
  E->out = &left;
  if (setjmp(left)) return failed(ps_error_code());
  return range_in(E, q, ends, reason);
}
static int query_guarded(ps_env *E, const question *q, ps_damage_out *out, int *reason) {
  jmp_buf left;
  E->out = &left;
  if (setjmp(left)) return failed(ps_error_code());
  return query_in(E, q, out, reason);
}

int ps_damage_query(const ps_battle *b, const ps_dex *dx, int player, int move_slot, int tera, ps_damage_out *out) {
  question q = {.p = player, .slot = move_slot, .at_point = true, .tera = tera != 0};
  ps_battle work;
  ps_ask ask = {0};
  int reason = invalid(b, &q), status = PS_DAMAGE_INVALID;
  ps_error_set(0, 0);
  memset(out, 0, sizeof *out);
  if (!reason && no_attack(b, dx, &q)) status = PS_DAMAGE_NO_DAMAGE;
  else if (!reason) {
    ps_battle_clone(&work, b);
    ps_env E = ASK_ENV(&work, dx, &ask);
    status = query_guarded(&E, &q, out, &reason);
    if (status != PS_DAMAGE_OK) memset(out, 0, sizeof *out);
    if (status == PS_DAMAGE_UNEXPECTED_DRAW) {
      out->draw_lo = ps_error_detail() >> 16;
      out->draw_hi = ps_error_detail() & 0xffff;
      ps_error_set(0, 0);
    }
  }
  out->reason = (uint8_t)reason;
  out->status = (uint8_t)status;
  return status;
}

static int range_of(const ps_battle *b, const ps_dex *dx, const question *q, int32_t ends[2]) {
  int reason = invalid(b, q), status = PS_DAMAGE_INVALID, code = ps_error_code(), detail = ps_error_detail();
  if (!reason && no_attack(b, dx, q)) status = PS_DAMAGE_NO_DAMAGE;
  else if (!reason) {
    ps_battle work;
    ps_ask ask = {0};
    ps_battle_clone(&work, b);
    ps_env E = ASK_ENV(&work, dx, &ask);
    status = range_guarded(&E, q, ends, &reason);
  }
  if (status != PS_DAMAGE_OK) ends[0] = ends[1] = 0;
  if (status == PS_DAMAGE_UNEXPECTED_DRAW) ps_error_set(code, detail); /* an answer, not an error: what an earlier cell left stays */
  return status;
}
int ps_damage_range(const ps_battle *b, const ps_dex *dx, int player, int move_slot, int tera, int *high, int *low) { /* 'damageRange' */
  int32_t ends[2];
  ps_error_set(0, 0);
  int status = range_of(b, dx, &(question){.p = player, .slot = move_slot, .at_point = true, .tera = tera != 0}, ends);
  *high = ends[0];
  *low = ends[1];
  return status;
}

/* ---- The state with a pair of Pokemon come in: 'hypotheticalSwitch' */
static inline bool being_replaced(const ps_mon *m) { return !alive(m) || m->switch_flag == SW_FORCED || m->switch_flag == SW_MOVE; } /* 'beingReplaced' */

static __attribute__((noinline)) void switch_pair(ps_env *E, const int in[2], bool next_turn) {
  ps_battle *b = E->b;
  ps_action ac[2];
  int n = 0;
  bool preview = b->request == REQ_TEAM;
  if (!preview)
    for (int p = 0; p < 2; p++)
      if (in[p] >= 0) ac[n++] = (ps_action){.kind = being_replaced(active_at(b, p)) ? A_INSTASWITCH : A_SWITCH, .actor = (int8_t)active_actor(E, p), .arg = in[p], .source = -1};
  if (b->request == REQ_SWITCH && next_turn) { commit_actions(E, ac, n); return; } /* 'finishTurn' */
  update_speed_all(E);
  if (preview) {
    for (int p = 0; p < 2; p++) { /* the lead first, the others in order */
      int8_t *at = side_of(E, p)->slots, i = 0;
      if (in[p] < 0) continue;
      while (at[i] != in[p]) i++;
      memmove(at + 1, at, (size_t)i);
      at[0] = (int8_t)in[p];
    }
  } else {
    for (int i = 0; i < n; i++) resolve_action(E, &ac[i]);
    sort_queue(E, ac, n);
    for (int i = n; i-- > 0;) queue_put(E, 0, &ac[i]);
  }
  b->request = REQ_NONE;
  while (b->n_queue && !b->result && !b->request) { /* the switches, the start and what they queue in front; the turn's own actions stay */
    ps_action next = b->queue[0];
    if (next.kind != A_START && next.kind != A_RUNSWITCH && next.kind != A_SWITCH && next.kind != A_INSTASWITCH) break;
    queue_drop(b, 0);
    run_action(E, &next);
  }
  if (!next_turn || b->result || b->request == REQ_SWITCH || b->n_queue) return;
  for (int p = 0; p < 2; p++) if (in[p] >= 0 && !(b->sides[p].mons[in[p]].active && alive(&b->sides[p].mons[in[p]]))) return;
  end_turn(E);
}
static int switch_guarded(ps_env *E, const int in[2], bool next_turn) {
  jmp_buf left;
  E->out = &left;
  if (setjmp(left)) return failed(ps_error_code());
  switch_pair(E, in, next_turn);
  return PS_DAMAGE_OK;
}
static void stand_in(ps_env *E, const int in[2]) { /* 'standIn' */
  for (int p = 0; p < 2; p++) {
    ps_side *s = side_of(E, p);
    if (in[p] < 0) continue;
    if (s->has_active) active_mon(E, p)->active = 0;
    if (s->n_volatiles) { /* a side has room for one Pokemon's volatiles, and nothing reads those of one that is not active */
      int owner = ACTOR(p, s->vol_owner);
      s->n_volatiles = 0;
      s->volatile_ids[0] = s->volatile_ids[1] = 0;
      heard_mon(E, owner);
    }
    for (int i = 1; i < s->n_mons; i++) if (s->slots[i] == in[p]) { s->slots[i] = s->slots[0]; s->slots[0] = (int8_t)in[p]; break; }
    s->has_active = 1;
    s->mons[in[p]].active = 1;
    take_killer(s, in[p]); /* (the list of the one that leaves goes, as its volatiles do) */
    heard_reach(E, p);
  }
}

/* ---- A side's sets replaced: 'replaceSets', 'replaceMember' */
static bool same_spread(const ps_mon *m, const ps_spread *old, const ps_set *t) { /* 'spreadOf s == old' */
  ps_spread q = spread_of(t);
  return t->level == m->level && q.nature == old->nature && !memcmp(q.points, old->points, sizeof q.points) && !memcmp(q.rest, old->rest, sizeof q.rest);
}
static void swap_atk_def(uint16_t stats[5]) { uint16_t x = stats[S_ATK]; stats[S_ATK] = stats[S_DEF]; stats[S_DEF] = x; }
static bool unsupported_replaced(ps_env *E, int a, const ps_set *t) { /* 'unsupportedReplaced', on the battle before the replacement */
  const ps_mon *m = mon_of(E, a);
  const ps_spread *old = &side_of(E, PLAYER(a))->spreads[a & 7];
  uint16_t stats[5];
  if (m->transformed) return true;
  if (same_spread(m, old, t)) return false;
  spread_stats(E, old, m->level, m->species, NULL, stats);
  if (has_vol(E, a, C_PowerTrick)) swap_atk_def(stats);
  return memcmp(stats, m->stats, sizeof stats);
}
static void replace_member(ps_env *E, int a, const ps_set *t) {
  ps_battle *b = E->b;
  ps_mon *m = mon_of(E, a);
  ps_spread *spread = &side_of(E, PLAYER(a))->spreads[a & 7];
  if (m->transformed) return;
  if (!same_spread(m, spread, t)) {
    ps_spread q = spread_of(t);
    q.species = spread->species;
    q.has_recycle = spread->has_recycle;
    *spread = q;
    int max_hp;
    uint16_t stats[5];
    spread_stats(E, spread, t->level, m->species, &max_hp, stats);
    if (E->dx->species[m->species].max_hp) max_hp = E->dx->species[m->species].max_hp;
    if (m->hp <= 0) m->hp = 0;
    else if (max_hp == m->max_hp) {}
    else if (m->hp >= m->max_hp) m->hp = (int16_t)max_hp;
    else m->hp = (int16_t)max_i(1, min_i(max_hp - 1, (m->hp * max_hp + m->max_hp - 1) / max_i(1, m->max_hp))); /* below full stays below full */
    m->max_hp = (int16_t)max_hp;
    m->level = t->level;
    memcpy(m->base_stats, stats, sizeof stats);
    if (!m->active) m->speed = stats[S_SPE];
    if (has_vol(E, a, C_PowerTrick)) swap_atk_def(stats);
    memcpy(m->stats, stats, sizeof stats);
  }
  if (t->ability != m->set_ability) {
    int now = m->ability != m->base_ability ? m->ability : t->ability; /* the current one follows unless the battle changed it */
    m->set_ability = m->base_ability = t->ability;
    if (now != m->ability) {
      m->ability = (int16_t)now;
      m->ability_state = (ps_effect_state){.a = -1, .b = -1, .order = m->active ? b->effect_order++ : 0};
    }
  }
  if (t->item != m->item) {
    m->item = t->item;
    m->item_state = (ps_effect_state){.a = -1, .b = -1, .order = m->active && t->item >= 0 ? b->effect_order++ : 0};
    if (m->active && !m->fainted && t->item == IT_boosterenergy) m->item_state.a = 1; /* 'startedItem' */
  }
  if (!m->terastallized) m->tera_type = t->tera_type >= 0 ? t->tera_type : E->dx->species[spread->species].type1;
  bool same = m->n_moves == t->n_moves;
  for (int i = 0; same && i < t->n_moves; i++) same = m->moves[i].move == t->moves[i];
  if (!same) {
    ps_move_slot old[PS_MOVES];
    memcpy(old, m->moves, sizeof old);
    for (int i = 0; i < t->n_moves; i++) {
      const ps_mv *mv = &E->dx->moves[t->moves[i]];
      uint8_t pp = full_pp(mv);
      m->moves[i] = (ps_move_slot){.move = t->moves[i], .pp = pp, .max_pp = pp};
      for (int k = m->n_moves - 1; k >= 0; k--) if (old[k].move == t->moves[i]) m->moves[i] = old[k];
    }
    m->n_moves = t->n_moves;
    m->n_base_moves = m->mimic_mask = 0;
  }
  heard_mon(E, a);
}
static __attribute__((noinline)) void refresh_speeds(ps_env *E, const ps_battle *old, const ps_team *const teams[2]) {
  for (int p = 0; p < 2; p++) {
    if (!teams[p] || !side_of(E, p)->has_active) continue;
    ps_mon *m = active_mon(E, p);
    const ps_mon *was = active_at(old, p);
    if (m->active && (memcmp(m->stats, was->stats, sizeof m->stats) || m->ability != was->ability || m->item != was->item)) m->speed = get_action_speed(E, active_actor(E, p));
  }
}
static int refresh_guarded(ps_env *E, const ps_battle *old, const ps_team *const teams[2]) {
  jmp_buf left;
  E->out = &left;
  if (setjmp(left)) return failed(ps_error_code());
  refresh_speeds(E, old, teams);
  return PS_DAMAGE_OK;
}

/* The battle b with the teams' sets, into out; a bit for each Pokemon that has no answer then ('unsupportedReplaced'). PS_DAMAGE_OK or PS_DAMAGE_ERROR. */
int ps_replace_sets(const ps_battle *b, const ps_dex *dx, const ps_team *const teams[2], ps_battle *out, uint8_t unsupported[2]) { /* 'replaceSets' */
  ps_battle before;
  ps_ask ask = {0};
  ps_battle_clone(out, b);
  ps_env E = ASK_ENV(out, dx, &ask);
  for (int p = 0; p < 2; p++) for (int i = 0; teams[p] && i < teams[p]->n; i++) unsupported[p] |= (uint8_t)(unsupported_replaced(&E, ACTOR(p, i), &teams[p]->sets[i]) << i);
  for (int p = 0; p < 2; p++) for (int i = 0; teams[p] && i < teams[p]->n; i++) replace_member(&E, ACTOR(p, i), &teams[p]->sets[i]);
  ps_battle_clone(&before, out);
  int refreshed = refresh_guarded(&E, b, teams);
  if (refreshed == PS_DAMAGE_ERROR) return refreshed;
  if (refreshed == PS_DAMAGE_UNEXPECTED_DRAW) { /* a speed that draws: as they were */
    ps_battle_clone(out, &before);
    ps_error_set(0, 0);
  }
  return PS_DAMAGE_OK;
}
/* The battle b with in[p] come in on side p (-1 for none), into out: PS_DAMAGE_OK, PS_DAMAGE_UNEXPECTED_DRAW (out then has the stand-ins) or PS_DAMAGE_ERROR. */
int ps_with_pair(const ps_battle *b, const ps_dex *dx, const int in[2], bool next_turn, ps_battle *out) {
  ps_ask ask = {0};
  ps_battle_clone(out, b);
  ps_env E = ASK_ENV(out, dx, &ask);
  int made = switch_guarded(&E, in, next_turn);
  if (made == PS_DAMAGE_UNEXPECTED_DRAW) { ps_battle_clone(out, b); stand_in(&E, in); }
  return made;
}

/* ---- The batch */
static bool move_pending(const ps_battle *b) { /* 'movePending' */
  for (int i = 0; i < b->n_queue; i++) if (b->queue[i].kind == A_MOVE && b->queue[i].actor >= 0 && !being_replaced(active_at(b, PLAYER(b->queue[i].actor)))) return true;
  return false;
}

/* The answers of the cells that read one state: a chain through out[].high from first on. */
static void answer_chain(const ps_battle *b, const ps_dex *dx, const ps_damage_cell *cells, ps_damage_cell_out *out, int first, bool stood) {
  for (int i = first, next; i >= 0; i = next) {
    const ps_damage_cell *c = &cells[i];
    int32_t ends[2] = {0, 0};
    int status = PS_DAMAGE_INVALID;
    next = out[i].high;
    if (b->sides[c->player].slots[0] == c->attacker && b->sides[!c->player].slots[0] == c->defender)
      status = range_of(b, dx, &(question){.p = c->player, .slot = c->move_slot, .tera = c->tera != 0}, ends);
    if (status == PS_DAMAGE_OK && stood) status = PS_DAMAGE_STAND_IN;
    out[i] = (ps_damage_cell_out){.high = ends[0], .low = ends[1], .status = status};
  }
}
static void fill_chain(ps_damage_cell_out *out, int first, int status) {
  for (int i = first, next; i >= 0; i = next) {
    next = out[i].high;
    out[i] = (ps_damage_cell_out){.status = status};
  }
}

int ps_damage_batch(const ps_battle *b0, const ps_dex *dx, const ps_team *p1, const ps_team *p2, const ps_damage_cell *cells, int n, ps_damage_cell_out *out) {
  const ps_team *const teams[2] = {p1, p2};
  const ps_battle *b = b0; /* with the sets replaced */
  ps_battle replaced, state;
  uint8_t unsupported[2] = {0, 0};
  int32_t first[2][7][7]; /* the chain of each state: next turn or not, and who comes in on each side, 0 for none */
  int code = PS_OK;
  ps_error_set(0, 0);
  if (n < 0) { ps_error_set(PS_ERR_ARGUMENT, 0); return PS_ERR_ARGUMENT; }
  for (int p = 0; p < 2; p++) {
    if (!teams[p]) continue;
    int bad = teams[p]->n != b0->sides[p].n_mons ? 6 : -1;
    for (int i = 0; bad < 0 && i < teams[p]->n; i++) if (!set_ok(dx, &teams[p]->sets[i])) bad = i;
    if (bad >= 0 && !code) ps_error_set(code = PS_ERR_TEAM, 10 * p + bad);
  }
  if (code || b0->result) {
    for (int i = 0; i < n; i++) out[i] = (ps_damage_cell_out){.status = PS_DAMAGE_INVALID};
    return code;
  }
  if (p1 || p2) {
    if (ps_replace_sets(b0, dx, teams, &replaced, unsupported) != PS_DAMAGE_OK) {
      for (int i = 0; i < n; i++) out[i] = (ps_damage_cell_out){.status = PS_DAMAGE_ERROR};
      return PS_OK;
    }
    b = &replaced;
  }
  bool preview = b0->request == REQ_TEAM, finishes = b0->request == REQ_SWITCH && !move_pending(b0);
  memset(first, -1, sizeof first);
  for (int i = n - 1; i >= 0; i--) {
    const ps_damage_cell *c = &cells[i];
    int p = c->player;
    out[i] = (ps_damage_cell_out){.status = PS_DAMAGE_INVALID};
    if (p < 0 || p > 1 || c->attacker < 0 || c->attacker >= b->sides[p].n_mons || c->defender < 0 || c->defender >= b->sides[!p].n_mons || c->move_slot < 0 || c->move_slot > 3) continue;
    const ps_mon *am = &b->sides[p].mons[c->attacker], *dm = &b->sides[!p].mons[c->defender];
    if (!alive(am) || !alive(dm) || (am->active && being_replaced(am)) || (dm->active && being_replaced(dm))) continue;
    if (unsupported[p] >> c->attacker & 1 || unsupported[!p] >> c->defender & 1) { out[i].status = PS_DAMAGE_UNEXPECTED_DRAW; continue; }
    int in[2];
    in[p] = preview || !am->active ? c->attacker + 1 : 0;
    in[!p] = preview || !dm->active ? c->defender + 1 : 0;
    bool next_turn = (in[0] || in[1]) && (preview || (b0->request == REQ_SWITCH ? finishes : in[p] > 0));
    int32_t *chain = &first[next_turn][in[0]][in[1]];
    out[i].high = *chain;
    *chain = i;
  }
  for (int nt = 0; nt < 2; nt++)
    for (int e1 = 0; e1 < 7; e1++)
      for (int e2 = 0; e2 < 7; e2++) {
        int32_t chain = first[nt][e1][e2];
        if (chain < 0) continue;
        if (!e1 && !e2) { answer_chain(b, dx, cells, out, chain, false); continue; }
        int code_was = ps_error_code(), detail_was = ps_error_detail(), made = ps_with_pair(b, dx, (const int[2]){e1 - 1, e2 - 1}, nt, &state);
        if (made == PS_DAMAGE_UNEXPECTED_DRAW) ps_error_set(code_was, detail_was);
        if (made == PS_DAMAGE_ERROR) fill_chain(out, chain, made);
        else if (made == PS_DAMAGE_OK && (state.request == REQ_SWITCH || state.result)) fill_chain(out, chain, PS_DAMAGE_INVALID); /* the switch left a request of its own, or ended the battle */
        else answer_chain(&state, dx, cells, out, chain, made != PS_DAMAGE_OK);
      }
  return PS_OK;
}
