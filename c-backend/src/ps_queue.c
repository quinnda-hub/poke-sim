/* The turn queue: Engine.Queue. The queue is kept in place, first action first. */
#include "ps_internal.h"
#include "ps_sort.h"

static int order_of(int kind) { /* 'orderOf' */
  switch (kind) {
    case A_TEAM: return 1;
    case A_START: return 2;
    case A_INSTASWITCH: return 3;
    case A_BEFORETURN: return 4;
    case A_BEFORETURNMOVE: return 5;
    case A_REVIVAL: return 6;
    case A_RUNSWITCH: return 101;
    case A_SWITCH: return 103;
    case A_TERASTALLIZE: return 106;
    case A_PRIORITYCHARGE: return 107;
    case A_MOVE: return 200;
    default: return 300;
  }
}

static inline int cmp_action(const ps_action *a, const ps_action *b) { /* 'comparePriority' */
  if (a->order != b->order) return a->order < b->order ? -1 : 1;
  if (a->priority != b->priority) return a->priority > b->priority ? -1 : 1;
  if (a->speed != b->speed) return a->speed > b->speed ? -1 : 1;
  return 0;
}
#define ACTION_CMP(E, x, y) cmp_action(&(x), &(y))
PS_SPEED_SORT(speed_sort_queue, ps_action, ACTION_CMP)
void sort_queue(ps_env *E, ps_action *at, int n) { speed_sort_queue(E, at, n); } /* 'sortQueue' */

const ps_mv *move_in_slot(ps_env *E, int a, int slot) { /* 'moveInSlot' */
  const ps_dex *dx = E->dx;
  const ps_mon *m = mon_of(E, a);
  if (slot == SLOT_STRUGGLE) return &dx->moves[dx->n_moves];
  if (slot == SLOT_UNKNOWN || slot == SLOT_RECHARGE) return NULL;
  if (slot <= -3) return &dx->moves[-(slot + 3)];
  return slot < m->n_moves ? &dx->moves[m->moves[slot].move] : NULL;
}

void action_speed_of(ps_env *E, ps_action *ac) { /* 'actionSpeedOf' */
  if (ac->actor < 0) { ac->speed = 2; return; }
  int a = ac->actor;
  if (ac->kind == A_MOVE) {
    const ps_mv *mv = move_in_slot(E, a, ac->arg);
    if (mv) {
      ac->prankster |= mv->status && has_ability(E, a, AB_prankster);
      ac->priority = move_priority_event(E, a, active_actor(E, !PLAYER(a)), mv) * 10 + ac->fractional;
    } else ac->priority = ac->fractional;
  }
  ac->speed = get_action_speed(E, a) * 2;
}

void resolve_action(ps_env *E, ps_action *ac) { /* 'resolveAction' */
  ac->order = (int16_t)order_of(ac->kind);
  if (ac->actor >= 0) {
    ps_mon *m = mon_of(E, ac->actor);
    if (ac->kind == A_SWITCH || ac->kind == A_INSTASWITCH) {
      if (m->switch_flag == SW_MOVE) ac->source = m->switch_move;
      m->switch_flag = SW_NONE;
    } else if (ac->kind == A_REVIVAL) m->switch_flag = SW_NONE;
    else if (ac->kind == A_MOVE) {
      ps_relay r = run_event(E, EV_FractionalPriority, ac->actor, -1, move_in_slot(E, ac->actor, ac->arg), RINT(0));
      ac->fractional = (int16_t)(r.tag == R_INT ? r.i : 0);
    }
  }
  action_speed_of(E, ac);
}

void queue_put(ps_env *E, int i, const ps_action *ac) {
  ps_battle *b = E->b;
  PS_LIMIT(E, b->n_queue < PS_MAX_QUEUE);
  memmove(&b->queue[i + 1], &b->queue[i], sizeof *ac * (size_t)(b->n_queue - i));
  b->queue[i] = *ac;
  b->n_queue++;
}
void queue_drop(ps_battle *b, int i) {
  memmove(&b->queue[i], &b->queue[i + 1], sizeof b->queue[0] * (size_t)(b->n_queue - i - 1));
  b->n_queue--;
}

void insert_choice(ps_env *E, ps_action ac) { /* 'insertChoice': among those it ties with, at a place that a draw picks */
  ps_battle *b = E->b;
  int n = b->n_queue, first = 0;
  while (first < n && cmp_action(&ac, &b->queue[first]) > 0) first++;
  if (first < n) {
    int last = first;
    while (last < n && cmp_action(&ac, &b->queue[last]) >= 0) last++;
    if (first != last) first = roll(E, first, last + 1);
  }
  queue_put(E, first, &ac);
}

void cancel_actions(ps_env *E, int a) { /* 'cancelAction' */
  ps_battle *b = E->b;
  int n = 0;
  for (int i = 0; i < b->n_queue; i++)
    if (b->queue[i].actor != a || b->queue[i].kind == A_RUNSWITCH) b->queue[n++] = b->queue[i];
  b->n_queue = (uint8_t)n;
}
void cancel_move(ps_env *E, int a) { /* 'cancelMove' */
  ps_battle *b = E->b;
  for (int i = 0; i < b->n_queue; i++)
    if (b->queue[i].kind == A_MOVE && b->queue[i].actor == a) { queue_drop(b, i); return; }
}

const ps_action *will_act(ps_env *E) { /* 'willAct' */
  const ps_battle *b = E->b;
  for (int i = 0; i < b->n_queue; i++)
    if (b->queue[i].kind == A_MOVE || b->queue[i].kind == A_SWITCH || b->queue[i].kind == A_INSTASWITCH) return &b->queue[i];
  return NULL;
}
const ps_action *will_move(ps_env *E, int a) { /* 'willMove' */
  const ps_battle *b = E->b;
  if (mon_of(E, a)->fainted) return NULL;
  for (int i = 0; i < b->n_queue; i++) if (b->queue[i].kind == A_MOVE && b->queue[i].actor == a) return &b->queue[i];
  return NULL;
}
