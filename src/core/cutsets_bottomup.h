// cutsets_bottomup.h
// Minimal cut sets from the basic events up: each gate's minimal sets are
// computed once, from its children's, and absorbed before its parents use them.
// No R or Python include; C++11.
#ifndef TIDYFAULT_CORE_CUTSETS_BOTTOMUP_H
#define TIDYFAULT_CORE_CUTSETS_BOTTOMUP_H
#include <algorithm>
#include <cstdint>
#include <numeric>
#include <utility>
#include <vector>
#include "common.h"
#include "bitset.h"

namespace tfcore {

namespace bottomup {

typedef std::vector<uint64_t> Row;

// A gate's minimal sets and the events they use.
struct Family {
  BitSets sets;
  Row support;

  explicit Family(int n_events) : sets(0, n_events), support(sets.W, 0) {}
  void push(const uint64_t* b) {
    sets.data.insert(sets.data.end(), b, b + sets.W);
    for (int w = 0; w < sets.W; w++) support[w] |= b[w];
  }
};

struct TooManySets {};

struct Engine {
  int n_events;
  int max_order;  // 0: no limit
  size_t max_sets;
  size_t ticks;

  void check(size_t n) const {
    if (n > max_sets) throw TooManySets();
  }

  Family minimal(const Family& f) const {
    Family out(n_events);
    for (int i : minimal_sets(f.sets)) out.push(f.sets.row(i));
    return out;
  }

  bool overlap(const Row& a, const Row& b) const {
    for (size_t w = 0; w < a.size(); w++) {
      if (a[w] & b[w]) return true;
    }
    return false;
  }

  // Append x | m for every listed x and every m, where x and m share no event.
  void cross(const Family& X, const std::vector<int>& xs, const BitSets& M,
             Family& out) {
    const int W = X.sets.W;
    std::vector<int> size(M.n()), ord(M.n());
    for (size_t j = 0; j < M.n(); j++) size[j] = M.count(j);
    std::iota(ord.begin(), ord.end(), 0);
    if (max_order > 0) {
      std::stable_sort(ord.begin(), ord.end(),
                       [&](int a, int b) { return size[a] < size[b]; });
    } else {
      check(out.sets.n() + xs.size() * M.n());
      out.sets.data.reserve(out.sets.data.size() + xs.size() * M.n() * W);
    }
    Row u(W);
    for (int i : xs) {
      const uint64_t* x = X.sets.row(i);
      const int room = max_order > 0 ? max_order - X.sets.count(i) : 0;
      for (int j : ord) {
        if (max_order > 0 && size[j] > room) break;
        if ((++ticks & 0xFFFFF) == 0) tfcore::check_interrupt();
        const uint64_t* m = M.row(j);
        for (int w = 0; w < W; w++) u[w] = x[w] | m[w];
        out.push(u.data());
      }
      if (max_order > 0) check(out.sets.n());
    }
  }

  // Move every set of `f` that holds some set of `inside` from `f` to `out`.
  void split(Family& f, const Family& inside, Family& out) const {
    SubsetIndex index(event_counts(f.sets), inside.sets.n());
    for (size_t i = 0; i < inside.sets.n(); i++) {
      index.add(inside.sets.row(i), inside.sets.W);
    }
    Family rest(n_events);
    for (size_t i = 0; i < f.sets.n(); i++) {
      const uint64_t* b = f.sets.row(i);
      (index.has_subset_of(b, f.sets.W) ? out : rest).push(b);
    }
    f = std::move(rest);
  }

  // The minimal sets of "X and Y".
  Family both(Family X, Family Y) {
    const int W = X.sets.W;
    Family out(n_events);
    if (!overlap(X.support, Y.support)) {
      // No shared event: every union is already minimal.
      std::vector<int> all(X.sets.n());
      std::iota(all.begin(), all.end(), 0);
      cross(X, all, Y.sets, out);
      return out;
    }

    // A set of one side that holds a set of the other is itself a union, and
    // lies inside every other union made from it.
    Family keep_x(n_events), rest_x = X;
    split(rest_x, Y, keep_x);
    split(Y, X, out);
    X = std::move(rest_x);
    for (size_t i = 0; i < keep_x.sets.n(); i++) out.push(keep_x.sets.row(i));

    // Sets of X that hold the same shared events s need only the minimal sets
    // of Y without s. Group the side with fewer distinct s.
    Row common(W);
    for (int w = 0; w < W; w++) common[w] = X.support[w] & Y.support[w];
    std::vector<int> ox, oy;
    size_t gx = groups(X.sets, common, ox), gy = groups(Y.sets, common, oy);
    if (gy * X.sets.n() < gx * Y.sets.n()) {
      std::swap(X, Y);
      std::swap(ox, oy);
    }

    std::vector<int> xs;
    Row s(W);
    for (size_t r = 0; r < ox.size();) {
      const uint64_t* x = X.sets.row(ox[r]);
      for (int w = 0; w < W; w++) s[w] = x[w] & common[w];
      xs.clear();
      for (; r < ox.size(); r++) {
        const uint64_t* b = X.sets.row(ox[r]);
        int w = 0;
        while (w < W && (b[w] & common[w]) == s[w]) w++;
        if (w < W) break;
        xs.push_back(ox[r]);
      }
      Family without(n_events);
      without.sets.data = Y.sets.data;
      for (size_t j = 0; j < without.sets.n(); j++) {
        uint64_t* b = without.sets.row(j);
        for (int w = 0; w < W; w++) b[w] &= ~s[w];
      }
      cross(X, xs, overlap(s, Y.support) ? minimal(without).sets : without.sets, out);
      tfcore::check_interrupt();
    }
    return minimal(out);
  }

  // Order the sets by the `common` events they hold; returns how many
  // different combinations there are.
  size_t groups(const BitSets& bs, const Row& common, std::vector<int>& ord) const {
    const int W = bs.W;
    auto cmp = [&](int a, int b) {
      const uint64_t *x = bs.row(a), *y = bs.row(b);
      for (int w = 0; w < W; w++) {
        const uint64_t p = x[w] & common[w], q = y[w] & common[w];
        if (p != q) return p < q;
      }
      return false;
    };
    ord.resize(bs.n());
    std::iota(ord.begin(), ord.end(), 0);
    std::stable_sort(ord.begin(), ord.end(), cmp);
    size_t g = ord.empty() ? 0 : 1;
    for (size_t r = 1; r < ord.size(); r++) g += cmp(ord[r - 1], ord[r]);
    return g;
  }

  // The minimal sets of "any of these".
  Family any(const std::vector<const Family*>& in) {
    Family out(n_events);
    bool shared = false;
    for (const Family* f : in) {
      shared = shared || overlap(out.support, f->support);
      check(out.sets.n() + f->sets.n());
      out.sets.data.insert(out.sets.data.end(), f->sets.data.begin(),
                           f->sets.data.end());
      for (size_t w = 0; w < out.support.size(); w++) {
        out.support[w] |= f->support[w];
      }
    }
    return shared ? minimal(out) : out;
  }
};

}  // namespace bottomup

#ifndef TIDYFAULT_CORE_CUTSET_RESULT
#define TIDYFAULT_CORE_CUTSET_RESULT
struct CutsetResult {
  Status status;
  int gate;            // bottom-up TOO_MANY_SETS: the gate row that passed the limit
  double limit;        // bottom-up: max_sets as used (capped at 2^31 - 1)
  double total;        // diagram TOO_MANY_SETS: the number of sets within max_order
  std::vector<int> sizes; std::vector<double> n;    // diagram, count_only
  Listing listing;     // OK and not count_only: the sets, in listing order
};
#endif

// `order` lists the gates children first (0-based rows); its last is the one
// under the top event. A child is a gate row or an event, both 0-based; events
// are numbered in the order their names sort.
inline CutsetResult cutsets_bottomup(const GateTable& t, int max_order, double max_sets) {
  using bottomup::Family;
  using bottomup::TooManySets;
  const int n_events = t.n_events;
  const int* order = t.order;
  const int* child_start = t.child_start;
  const int* child_end = t.child_end;
  const int* child_flat = t.child_flat;
  const int* child_is_gate = t.child_is_gate;
  const int* gate_type = t.gate_type;
  // Sets are numbered with int, so more than 2^31 - 1 cannot be held.
  bottomup::Engine eng = {n_events, max_order, (size_t)std::min(max_sets, 2147483647.0), 0};
  CutsetResult res;
  res.status = OK;
  res.gate = 0;
  res.limit = 0;
  res.total = 0;

  const int n_gates = t.n_gates;
  std::vector<int> uses(n_gates, 0);
  for (int i = 0; i < t.n_order; i++) {
    const int g = order[i];
    for (int c = child_start[g]; c < child_end[g]; c++) {
      if (child_is_gate[c]) uses[child_flat[c]]++;
    }
  }

  std::vector<Family> fam(n_gates, Family(n_events));
  for (int oi = 0; oi < t.n_order; oi++) {
    const int g = order[oi];
    std::vector<Family> events;
    std::vector<const Family*> in;
    events.reserve(child_end[g] - child_start[g]);
    for (int c = child_start[g]; c < child_end[g]; c++) {
      if (child_is_gate[c]) {
        in.push_back(&fam[child_flat[c]]);
      } else {
        BitSets one(1, n_events);
        one.set(0, child_flat[c]);
        events.push_back(Family(n_events));
        events.back().push(one.row(0));
        in.push_back(&events.back());
      }
    }
    try {
      if (gate_type[g] == 1) {
        fam[g] = eng.any(in);
      } else {
        std::stable_sort(in.begin(), in.end(), [](const Family* a, const Family* b) {
          return a->sets.n() < b->sets.n();
        });
        Family f = *in[0];
        for (size_t k = 1; k < in.size(); k++) f = eng.both(std::move(f), *in[k]);
        fam[g] = std::move(f);
      }
    } catch (TooManySets&) {
      res.status = TOO_MANY_SETS;
      res.gate = g;
      res.limit = (double)eng.max_sets;
      return res;
    }
    for (int c = child_start[g]; c < child_end[g]; c++) {
      if (child_is_gate[c] && --uses[child_flat[c]] == 0) {
        fam[child_flat[c]] = Family(n_events);
      }
    }
  }

  const BitSets& top = fam[order[t.n_order - 1]].sets;
  std::vector<int> kept(top.n()), rank(n_events);
  std::iota(kept.begin(), kept.end(), 0);
  std::iota(rank.begin(), rank.end(), 0);
  res.listing = kept_order(top, kept, rank);
  return res;
}

}  // namespace tfcore
#endif
