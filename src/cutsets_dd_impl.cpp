// Minimal cut sets with decision diagrams, after Rauzy (1993): the tree's
// function as a binary decision diagram, then its minimal sets as a family
// of sets (zero-suppressed), counted by size or listed.
#include <Rcpp.h>
#include <algorithm>
#include <array>
#include <climits>
#include <numeric>
#include "bitset.h"
#include "dd.h"
using namespace Rcpp;

namespace {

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
    if ((++ticks & 0xFFFF) == 0) checkUserInterrupt();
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
std::vector<int> event_levels(const IntegerVector& child_flat,
                              const IntegerVector& child_start,
                              const IntegerVector& child_end,
                              const LogicalVector& child_is_gate,
                              const IntegerVector& order, int n_events,
                              std::vector<int>& level) {
  const int n_gates = child_start.size();
  std::vector<double> beneath(n_gates, 0);
  for (int g : order) {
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
  const int top = order[order.size() - 1];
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

}  // namespace

// Arguments as for cutsets_bottomup_cpp(); the gates are AND (0) and OR (1)
// only. Returns the pasted cut sets with at most `max_order` events (0: no
// limit); with `count_only`, a list of the sizes present and how many sets
// there are of each; a list with `status` when a limit is passed.
// [[Rcpp::export]]
SEXP cutsets_dd_cpp(IntegerVector gate_type, IntegerVector child_flat,
                    IntegerVector child_start, IntegerVector child_end,
                    LogicalVector child_is_gate, IntegerVector order,
                    CharacterVector names, int max_order, double max_sets,
                    double max_nodes, bool count_only) {
  const int n_events = names.size();
  const int n_gates = gate_type.size();
  const int top_gate = order[order.size() - 1];
  std::vector<int> level;
  const std::vector<int> event_at = event_levels(
      child_flat, child_start, child_end, child_is_gate, order, n_events, level);
  const size_t limit = (size_t)std::max(3.0, std::min(max_nodes, 2147483647.0));

  try {
    tfdd::Table B(limit);
    std::vector<int> uses(n_gates, 0), root(n_gates, 0), done;
    for (int g : order) {
      for (int c = child_start[g]; c < child_end[g]; c++) {
        if (child_is_gate[c]) uses[child_flat[c]]++;
      }
    }
    for (int g : order) {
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
    Minimal m(B, Z);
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
      return List::create(_["order"] = wrap(size_out), _["n"] = wrap(n_out));
    }
    if (total > max_sets) {
      return List::create(_["status"] = "too many sets", _["total"] = total);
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
        if ((++next & 0xFFFF) == 0) checkUserInterrupt();
        continue;
      }
      if (least[Z.lo(r)] <= cap - p) todo.push_back({Z.lo(r), p, -1});
      if (least[Z.hi(r)] <= cap - p - 1) todo.push_back({Z.hi(r), p, Z.level(r)});
    }
    std::vector<int> kept(next), rank(n_events);
    std::iota(kept.begin(), kept.end(), 0);
    std::iota(rank.begin(), rank.end(), 0);
    return kept_to_strings(out, kept, rank, names);
  } catch (tfdd::TooManyNodes&) {
    return List::create(_["status"] = "too many nodes");
  }
}
