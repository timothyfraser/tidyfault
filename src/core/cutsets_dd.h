// cutsets_dd.h: minimal cut sets with decision diagrams, after Rauzy (1993):
// the tree's function as a binary decision diagram, then its minimal sets as a
// family of sets (zero-suppressed), counted by size or listed. No R or Python
// include; C++11. Limits leave as statuses, interrupts through the hook in
// common.h.
#ifndef TIDYFAULT_CORE_CUTSETS_DD_H
#define TIDYFAULT_CORE_CUTSETS_DD_H

#include "common.h"
#include "bitset.h"
#include "dd.h"
#include "cutset_result.h"
#include <algorithm>
#include <array>
#include <climits>
#include <numeric>
#include <string>
#include <vector>

namespace tfcore {

// What a cut-set engine returns. A status other than OK carries only the
// fields its limit names.

namespace ddsets {

// The minimal sets of a monotone function f = x f1 + f0 are those of f0, and
// x with each minimal set of f1 that holds no set of f0.
struct Minimal {
  const tfdd::Table& B;
  tfdd::Table& Z;
  std::vector<int> memo;  // row of B -> its minimal sets, a row of Z
  std::vector<int> wf, wg, wr;
  size_t ticks;

  Minimal(const tfdd::Table& B, tfdd::Table& Z)
      : B(B), Z(Z), memo(B.size(), -1), ticks(0) {
    reset(1 << 12);
  }

  void reset(size_t n) {
    wf.assign(n, -1);
    wg.assign(n, -1);
    wr.assign(n, -1);
  }

  bool has_empty(int g) const {
    while (g > 1) g = Z.lo(g);
    return g == 1;
  }

  // The sets of F that hold no set of G
  int without(int F, int G) {
    if (F == 0 || G == 1) return 0;
    if (G == 0) return F;
    if (F == 1) return has_empty(G) ? 0 : 1;
    if (F == G) return 0;
    const uint64_t key = tfdd::mix((uint64_t)(uint32_t)F << 32 | (uint32_t)G);
    size_t at = key & (wf.size() - 1);
    if (wf[at] == F && wg[at] == G) return wr[at];
    if ((++ticks & 0xFFFF) == 0) tfcore::check_interrupt();
    const int x = Z.level(F), y = Z.level(G);
    int r;
    if (x < y) {
      const int l = without(Z.lo(F), G);
      r = Z.mk(x, l, without(Z.hi(F), G));
    } else if (x > y) {
      r = without(F, Z.lo(G));
    } else {
      const int l = without(Z.lo(F), Z.lo(G));
      r = Z.mk(x, l, without(without(Z.hi(F), Z.hi(G)), Z.lo(G)));
    }
    if (Z.size() > wf.size() && wf.size() < ((size_t)1 << 22)) reset(wf.size() * 2);
    at = key & (wf.size() - 1);
    wf[at] = F;
    wg[at] = G;
    wr[at] = r;
    return r;
  }

  int minimal(int f) {
    if (f < 2) return f;
    if (memo[f] >= 0) return memo[f];
    const int L = minimal(B.lo(f));
    const int H = without(minimal(B.hi(f)), L);
    return memo[f] = Z.mk(B.level(f), L, H);
  }
};

// Levels: events as first met walking down from the top gate, inputs with
// fewer events beneath first. Returns the event at each level.
inline std::vector<int> event_levels(const GateTable& T, std::vector<int>& level) {
  const int* child_flat = T.child_flat;
  const int* child_start = T.child_start;
  const int* child_end = T.child_end;
  const int* child_is_gate = T.child_is_gate;
  const int* order = T.order;
  const int n_events = T.n_events;
  const int n_gates = T.n_gates;
  std::vector<double> beneath(n_gates, 0);
  for (int oi = 0; oi < T.n_order; oi++) {
    const int g = order[oi];
    for (int c = child_start[g]; c < child_end[g]; c++) {
      beneath[g] += child_is_gate[c] ? beneath[child_flat[c]] : 1;
    }
  }
  auto weight = [&](int c) {
    return child_is_gate[c] ? beneath[child_flat[c]] : 1.0;
  };
  level.assign(n_events, -1);
  std::vector<int> event_at;
  std::vector<char> seen(n_gates, 0);
  const int top = order[T.n_order - 1];
  std::vector<int> stack(1, top);
  seen[top] = 1;
  while (!stack.empty()) {
    const int g = stack.back();
    stack.pop_back();
    std::vector<int> kids;
    for (int c = child_start[g]; c < child_end[g]; c++) kids.push_back(c);
    std::stable_sort(kids.begin(), kids.end(),
                     [&](int a, int b) { return weight(a) < weight(b); });
    for (int c : kids) {
      const int k = child_flat[c];
      if (!child_is_gate[c] && level[k] < 0) {
        level[k] = (int)event_at.size();
        event_at.push_back(k);
      }
    }
    // Pushed last to first, so the first is walked first
    for (auto it = kids.rbegin(); it != kids.rend(); ++it) {
      const int k = child_flat[*it];
      if (child_is_gate[*it] && !seen[k]) {
        seen[k] = 1;
        stack.push_back(k);
      }
    }
  }
  return event_at;
}

}  // namespace ddsets

// Gates are AND (0) and OR (1) only. With `count_only`, `sizes` and `n` list
// the sizes present and how many sets there are of each; max_order 0 is no
// limit. A limit passed is the status TOO_MANY_SETS (with `total`) or
// TOO_MANY_NODES. `listing` gives the sets (ranks are the event numbers) in the
// order kept_order() gives; the caller pastes them with paste().
inline CutsetResult cutsets_dd(const GateTable& T, int max_order, double max_sets,
                               double max_nodes, bool count_only) {
  CutsetResult res;
  const int* gate_type = T.gate_type;
  const int* child_flat = T.child_flat;
  const int* child_start = T.child_start;
  const int* child_end = T.child_end;
  const int* child_is_gate = T.child_is_gate;
  const int* order = T.order;
  const int n_events = T.n_events;
  const int n_gates = T.n_gates;
  const int top_gate = order[T.n_order - 1];
  std::vector<int> level;
  const std::vector<int> event_at = ddsets::event_levels(T, level);
  const size_t limit = (size_t)std::max(3.0, std::min(max_nodes, 2147483647.0));

  try {
    tfdd::Table B(limit);
    std::vector<int> uses(n_gates, 0), root(n_gates, 0), done;
    for (int oi = 0; oi < T.n_order; oi++) {
      const int g = order[oi];
      for (int c = child_start[g]; c < child_end[g]; c++) {
        if (child_is_gate[c]) uses[child_flat[c]]++;
      }
    }
    for (int oi = 0; oi < T.n_order; oi++) {
      const int g = order[oi];
      const bool is_or = gate_type[g] == 1;
      int f = is_or ? 0 : 1;
      for (int c = child_start[g]; c < child_end[g]; c++) {
        const int k = child_flat[c];
        f = child_is_gate[c] ? (is_or ? B.lor(f, root[k]) : B.land(f, root[k]))
                             : (is_or ? B.lor(f, B.event(level[k]))
                                      : B.land(f, B.event(level[k])));
      }
      root[g] = f;
      if (g == top_gate) break;
      for (int c = child_start[g]; c < child_end[g]; c++) {
        if (child_is_gate[c]) uses[child_flat[c]]--;
      }
      done.push_back(g);
      std::vector<int> held, roots;
      for (int h : done) {
        if (uses[h] > 0) {
          held.push_back(h);
          roots.push_back(root[h]);
        }
      }
      if (B.collect_if_half_full(roots) > 0) {
        for (size_t i = 0; i < held.size(); i++) root[held[i]] = roots[i];
      }
    }

    tfdd::Table Z(limit, true);
    ddsets::Minimal m(B, Z);
    const int top = m.minimal(root[top_gate]);

    // Sets by size, inputs first: a row's counts are those of lo, plus
    // those of hi one size up. `least` is a row's smallest set.
    const int cap = max_order > 0 ? max_order : n_events;
    const std::vector<int> ids = Z.live(std::vector<int>(1, top));
    std::vector<std::vector<double>> n_of(Z.size());
    std::vector<int> least(Z.size(), INT_MAX);
    n_of[1].assign(1, 1.0);
    least[1] = 0;
    for (int r : ids) {
      const std::vector<double>&l = n_of[Z.lo(r)], &h = n_of[Z.hi(r)];
      const size_t len = std::min((size_t)cap + 1, std::max(l.size(), h.size() + 1));
      std::vector<double> v(len, 0.0);
      for (size_t s = 0; s < l.size() && s < len; s++) v[s] += l[s];
      for (size_t s = 0; s < h.size() && s + 1 < len; s++) v[s + 1] += h[s];
      n_of[r] = std::move(v);
      const int lh = least[Z.hi(r)];
      least[r] = std::min(least[Z.lo(r)], lh == INT_MAX ? INT_MAX : lh + 1);
    }
    const std::vector<double>& all = n_of[top];
    double total = 0;
    for (double x : all) total += x;

    if (count_only) {
      std::vector<int> size_out;
      std::vector<double> n_out;
      for (size_t s = 0; s < all.size(); s++) {
        if (all[s] > 0) {
          size_out.push_back((int)s);
          n_out.push_back(all[s]);
        }
      }
      res.sizes = size_out;
      res.n = n_out;
      return res;
    }
    if (total > max_sets) {
      res.status = TOO_MANY_SETS;
      res.total = total;
      return res;
    }

    // Listing: lo leaves the row's event out, hi puts it in. A step is
    // (row, length of the path before it, level to add or -1).
    BitSets out((size_t)total, n_events);
    size_t next = 0;
    std::vector<int> path;
    std::vector<std::array<int, 3>> todo;
    if (least[top] <= cap) todo.push_back({top, 0, -1});
    while (!todo.empty()) {
      const std::array<int, 3> t = todo.back();
      todo.pop_back();
      path.resize(t[1]);
      if (t[2] >= 0) path.push_back(t[2]);
      const int r = t[0], p = (int)path.size();
      if (r == 1) {
        for (int v : path) out.set(next, event_at[v]);
        if ((++next & 0xFFFF) == 0) tfcore::check_interrupt();
        continue;
      }
      if (least[Z.lo(r)] <= cap - p) todo.push_back({Z.lo(r), p, -1});
      if (least[Z.hi(r)] <= cap - p - 1) todo.push_back({Z.hi(r), p, Z.level(r)});
    }
    std::vector<int> kept(next), rank(n_events);
    std::iota(kept.begin(), kept.end(), 0);
    std::iota(rank.begin(), rank.end(), 0);
    res.listing = kept_order(out, kept, rank);
    return res;
  } catch (tfdd::TooManyNodes&) {
    res.status = TOO_MANY_NODES;
    return res;
  }
}

}  // namespace tfcore

#endif
