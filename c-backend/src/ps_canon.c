/* The canonical state: what c-backend/oracle/Canon.hs writes of the Haskell battle, from the C one. The order of the numbers is the contract between the two. */
#include "ps_internal.h"

typedef struct {
  int64_t *out;
  const char **labels;
  int n;
  bool full; /* a number found no room */
} sink;

static void put(sink *k, const char *label, int64_t v) {
  if (k->n >= PS_SECTION_WORDS) { k->full = true; return; }
  if (k->labels) k->labels[k->n] = label;
  k->out[k->n++] = v;
}
static void put_state(sink *k, const char *label, const ps_effect_state *st) {
  put(k, label, st->order);
  put(k, "  .duration", st->duration);
  put(k, "  .a", st->a);
  put(k, "  .b", st->b);
  put(k, "  .has_target", st->has_target);
}
/* The state of an ability or an item has no id and no target, and lends both to a: Opportunist and Mirror Herb pack seven stages into it. */
static void put_held_state(sink *k, const char *label, ps_effect_state st) {
  int64_t a = st.a < 0 ? st.a : st.a | (int64_t)st.id << 30 | (int64_t)st.has_target << 36;
  put(k, label, st.order);
  put(k, "  .duration", st.duration);
  put(k, "  .a", a);
  put(k, "  .b", st.b);
  put(k, "  .has_target", 0);
}
static void put_conds(sink *k, const char *label, const ps_effect_state *at, int n) {
  put(k, label, n);
  for (int i = 0; i < n; i++) { put(k, "  .id", at[i].id); put_state(k, "  .order", &at[i]); }
}

static void battle(sink *k, const ps_battle *b) {
  put(k, "turn", b->turn);
  put(k, "request", b->request);
  put(k, "result", b->result);
  put(k, "mid_turn", b->mid_turn);
  put(k, "effect_order", b->effect_order);
  put(k, "last_move", b->last_move);
  put(k, "last_successful", b->last_successful);
  put(k, "active_move", b->active_move.present);
  if (b->active_move.present) {
    put(k, "  .user", b->active_move.user);
    put(k, "  .ignore_ability", b->active_move.ignore_ability);
    put(k, "  .move", b->active_move.move);
    put(k, "  .has_sheer_force", b->active_move.has_sheer_force);
    put(k, "  .external", b->active_move.external);
    put(k, "  .type", b->active_move.type);
  }
  put(k, "speed_order", b->n_speed_order);
  for (int i = 0; i < b->n_speed_order; i++) put(k, "  .player", b->speed_order[i]);
  put(k, "faints", b->n_faints);
  for (int i = 0; i < b->n_faints; i++) {
    const ps_faint *f = &b->faints[i];
    put(k, "  .target", f->target);
    put(k, "  .source", f->source);
    put(k, "  .effect kind", f->effect == KEY_NONE ? -1 : KEY_KIND(f->effect));
    put(k, "  .effect id", f->effect == KEY_NONE ? -1 : KEY_ID(f->effect));
  }
  put(k, "queue", b->n_queue);
  for (int i = 0; i < b->n_queue; i++) {
    const ps_action *a = &b->queue[i];
    put(k, "  .kind", a->kind);
    put(k, "  .order", a->order);
    put(k, "  .priority", a->priority);
    put(k, "  .speed", a->speed);
    put(k, "  .actor", a->actor);
    put(k, "  .arg", a->arg);
    put(k, "  .prankster", a->prankster);
    put(k, "  .fractional", a->fractional);
    put(k, "  .source", a->source);
  }
}

static void field(sink *k, const ps_battle *b) {
  put(k, "weather", b->weather);
  put_state(k, "weather_state.order", &b->weather_state);
  put(k, "terrain", b->terrain);
  put_state(k, "terrain_state.order", &b->terrain_state);
  put_conds(k, "pseudo", b->pseudo, b->n_pseudo);
}

static void side(sink *k, const ps_side *s) {
  put(k, "left", s->left);
  put(k, "has_active", s->has_active);
  put(k, "tera_used", s->tera_used);
  put(k, "total_fainted", s->total_fainted);
  put(k, "fainted_this_turn", s->fainted_this_turn);
  put(k, "fainted_last_turn", s->fainted_last_turn);
  put(k, "slots", s->n_mons);
  for (int i = 0; i < s->n_mons; i++) put(k, "  .slot", s->slots[i]);
  put(k, "set_items", s->n_mons);
  for (int i = 0; i < s->n_mons; i++) put(k, "  .set_item", s->set_items[i]);
  put_conds(k, "conds", s->conds, s->n_conds);
  put_conds(k, "slot_conds", s->slot_conds, s->n_slot_conds);
  put(k, "spreads", s->n_mons);
  for (int i = 0; i < s->n_mons; i++) {
    const ps_spread *sp = &s->spreads[i];
    put(k, "  .species", sp->species);
    put(k, "  .level", s->mons[i].level);
    put(k, "  .nature", sp->nature);
    for (int t = 0; t < 6; t++) put(k, "  .points", sp->points[t]);
    for (int t = 0; t < 3; t++) put(k, "  .rest", sp->rest[t]);
    put(k, "  .has_recycle", sp->has_recycle);
  }
}

static void put_moves(sink *k, const char *label, const ps_move_slot *at, int n) {
  put(k, label, n);
  for (int i = 0; i < n; i++) {
    put(k, "  .move", at[i].move);
    put(k, "  .pp", at[i].pp);
    put(k, "  .max_pp", at[i].max_pp);
    put(k, "  .disabled", at[i].disabled);
    put(k, "  .used", at[i].used);
  }
}
/* Without n_forgotten and what follows the list: the reference has no such fields, and what stays here is compared by ps_replay's own check of them. */
static void put_attackers(sink *k, const ps_attacker *at, int n) {
  put(k, "attackers", n);
  for (int i = 0; i < n; i++) {
    put(k, "  .source", at[i].source);
    put(k, "  .damage", at[i].damage);
    put(k, "  .numeric", at[i].numeric);
    put(k, "  .this_turn", at[i].this_turn);
    put(k, "  .move", at[i].move);
    put(k, "  .slot", PLAYER(at[i].source));
    put(k, "  .physical", at[i].physical);
  }
}

static void mon(sink *k, const ps_side *s, int o) {
  static const char *const stats[5] = {"atk", "def", "spa", "spd", "spe"}, *const base[5] = {"base atk", "base def", "base spa", "base spd", "base spe"};
  static const char *const boosts[7] = {"+atk", "+def", "+spa", "+spd", "+spe", "+accuracy", "+evasion"};
  if (o >= s->n_mons) return;
  const ps_mon *m = &s->mons[o];
  put(k, "species", m->species);
  put(k, "base_species", m->base_species);
  put(k, "level", m->level);
  put(k, "gender", m->gender);
  put(k, "hp", m->hp);
  put(k, "max_hp", m->max_hp);
  put(k, "status", m->status);
  put_state(k, "status_state.order", &m->status_state);
  for (int i = 0; i < 5; i++) put(k, stats[i], m->stats[i]);
  for (int i = 0; i < 5; i++) put(k, base[i], m->base_stats[i]);
  for (int i = 0; i < 7; i++) put(k, boosts[i], m->boosts[i]);
  put(k, "type1", m->type1);
  put(k, "type2", m->type2);
  put(k, "added_type", m->added_type);
  put(k, "tera_type", m->tera_type);
  put(k, "terastallized", m->terastallized);
  put(k, "type bits (stellar_boosted, apparent_type)", (int64_t)(uint32_t)m->stellar_boosted | (int64_t)(m->apparent_type + 1) << 32);
  put(k, "speed", m->speed);
  put(k, "fainted", m->fainted);
  put(k, "faint_queued", m->faint_queued);
  put(k, "active", m->active);
  put(k, "switch_flag", m->switch_flag == SW_MOVE ? 6 + m->switch_move : m->switch_flag);
  put(k, "force_switch", m->force_switch);
  put(k, "trapped", m->trapped);
  put(k, "ability", m->ability);
  put(k, "base_ability", m->base_ability);
  put(k, "set_ability", m->set_ability);
  put_held_state(k, "ability_state.order", m->ability_state);
  put(k, "item", m->item);
  put_held_state(k, "item_state.order", m->item_state);
  put(k, "last_move", m->last_move);
  put(k, "last_move_used", m->last_move_used);
  put(k, "last_move_used_type", m->last_move_used_type);
  put(k, "active_turns", m->active_turns);
  put(k, "shield_boost", m->shield_boost);
  put(k, "sword_boost", m->sword_boost);
  put(k, "bond_triggered", m->bond_triggered);
  put(k, "syrup_triggered", m->syrup_triggered);
  put(k, "forme_flags", m->forme_flags);
  put(k, "move_this_turn", m->move_this_turn);
  put(k, "move_last_turn", m->move_last_turn);
  put(k, "newly_switched", m->newly_switched);
  put(k, "stats_raised", m->stats_raised);
  put(k, "stats_lowered", m->stats_lowered);
  put(k, "active_move_actions", m->active_move_actions);
  put(k, "used_item", m->used_item);
  put(k, "staleness", m->staleness);
  put(k, "pending_staleness", m->pending_staleness);
  put(k, "volatile_staleness", m->volatile_staleness);
  put(k, "last_item", m->last_item);
  put(k, "hurt_this_turn", m->hurt_this_turn);
  put(k, "times_attacked", m->times_attacked);
  put(k, "ate_berry", m->ate_berry);
  put(k, "mimic_mask", m->mimic_mask);
  put(k, "transformed", m->transformed);
  put(k, "no_tera", m->no_tera);
  put(k, "hidden", m->hidden);
  put(k, "illusion", m->illusion);
  put_moves(k, "moves", m->moves, m->n_moves);
  put_moves(k, "base_moves", m->base_moves, m->n_base_moves);
  put_conds(k, "volatiles", s->volatiles, s->vol_owner == o ? s->n_volatiles : 0);
  if (m->has_killer) put_attackers(k, &m->killer, 1);
  else put_attackers(k, s->attackers, s->att_owner == o ? s->n_attackers : 0);
}

static void put_mask(sink *k, const char *label, const uint64_t h[2]) {
  put(k, label, (int64_t)h[0]);
  put(k, "  .high", (int64_t)h[1]);
}
static void heard(sink *k, const ps_battle *b) {
  put_mask(k, "field_heard", b->field_heard);
  for (int p = 0; p < 2; p++) {
    const ps_side *s = &b->sides[p];
    put_mask(k, "conds_heard", s->conds_heard);
    put_mask(k, "slot_heard", s->slot_heard);
    put_mask(k, "reach", s->reach);
    for (int i = 0; i < s->n_mons; i++) put_mask(k, "mon heard", s->mons[i].heard);
  }
}

int ps_canon(const ps_battle *b, int section, int64_t *out, const char **labels) {
  sink k = {out, labels, 0, false};
  if ((unsigned)section >= PS_SECTIONS) return -1;
  if (section == 0) battle(&k, b);
  else if (section == 1) field(&k, b);
  else if (section < 4) side(&k, &b->sides[section - 2]);
  else if (section < 16) mon(&k, &b->sides[(section - 4) / 6], (section - 4) % 6);
  else heard(&k, b);
  return k.full ? -1 : k.n;
}
