// bitset.h
// Bit sets of basic events and absorption (minimal sets), header only.
//
// A BitSets holds n sets over n_events events, W 64-bit words each, in one
// flat vector. minimal_sets() drops duplicates and every set that has a
// kept subset, and returns the kept indices, fewest events first.
#ifndef TIDYFAULT_BITSET_H
#define TIDYFAULT_BITSET_H

#include "common.h"
#include <algorithm>
#include <cstdint>
#include <string>
#include <vector>

#if defined(__GNUC__) || defined(__clang__)
inline int popcount64(uint64_t x) { return __builtin_popcountll(x); }
inline int ctz64(uint64_t x) { return __builtin_ctzll(x); }
#else
// Other compilers (MSVC builds the Python package on Windows): count the bits
// in constant time, and find the lowest set bit with MSVC's intrinsic.
inline int popcount64(uint64_t x) {
  x = x - ((x >> 1) & 0x5555555555555555ULL);
  x = (x & 0x3333333333333333ULL) + ((x >> 2) & 0x3333333333333333ULL);
  x = (x + (x >> 4)) & 0x0F0F0F0F0F0F0F0FULL;
  return (int)((x * 0x0101010101010101ULL) >> 56);
}
#if defined(_MSC_VER)
#include <intrin.h>
inline int ctz64(uint64_t x) {
  unsigned long i;
  _BitScanForward64(&i, x);
  return (int)i;
}
#else
inline int ctz64(uint64_t x) { return popcount64((x & (~x + 1)) - 1); }
#endif
#endif

struct BitSets {
  int W;
  std::vector<uint64_t> data;

  BitSets(size_t n, int n_events)
      : W(n_events > 0 ? (n_events + 63) / 64 : 1), data(n * (size_t)W, 0) {}
  size_t n() const { return data.size() / (size_t)W; }
  uint64_t* row(size_t i) { return &data[i * (size_t)W]; }
  const uint64_t* row(size_t i) const { return &data[i * (size_t)W]; }
  // event is 0-based
  void set(size_t i, int event) {
    row(i)[event >> 6] |= (uint64_t)1 << (event & 63);
  }
  int count(size_t i) const {
    const uint64_t* b = row(i);
    int s = 0;
    for (int w = 0; w < W; w++) s += popcount64(b[w]);
    return s;
  }
};

// Smallest power of two that is at least x (and at least 16).
inline size_t pow2_at_least(size_t x) {
  size_t h = 16;
  while (h < x) h <<= 1;
  return h;
}

// Answers "does any stored set lie inside this one?". Events are renumbered
// rarest first (by how many of the sets to be tested hold them) and each
// stored set is filed under its two rarest events, so a test reads only the
// sets filed under a pair it holds. Two pairs may share a slot: that costs
// time, never correctness.
class SubsetIndex {
  std::vector<int> pos;  // event -> rarest-first position, -1 if unused
  int W;                 // words per renumbered set
  size_t U, mask;
  bool has_empty;
  std::vector<uint64_t> rows, single, first, buf;
  std::vector<int> head, next, members;

  size_t slot(size_t a, size_t b) const {
    const size_t k = a * U + b;
    return (k ^ (k >> 17)) & mask;
  }

 public:
  // freq[e]: how many of the sets to be tested hold event e.
  SubsetIndex(const std::vector<size_t>& freq, size_t n_sets)
      : pos(freq.size(), -1), has_empty(false) {
    std::vector<int> used;
    for (size_t e = 0; e < freq.size(); e++) {
      if (freq[e] > 0) used.push_back((int)e);
    }
    std::sort(used.begin(), used.end(), [&](int a, int b) {
      return freq[a] != freq[b] ? freq[a] < freq[b] : a < b;
    });
    U = used.size();
    for (size_t r = 0; r < U; r++) pos[used[r]] = (int)r;
    W = U > 0 ? (int)((U + 63) / 64) : 1;
    const size_t h = pow2_at_least(std::min(U * U, 2 * n_sets));
    mask = h - 1;
    head.assign(h, -1);
    single.assign(W, 0);
    first.assign(W, 0);
    buf.assign(W, 0);
  }

  // Store a set. One with an event no tested set holds is never inside one.
  void add(const uint64_t* row, int W_row) {
    std::fill(buf.begin(), buf.end(), 0);
    for (int w = 0; w < W_row; w++) {
      for (uint64_t x = row[w]; x; x &= x - 1) {
        const int r = pos[w * 64 + ctz64(x)];
        if (r < 0) return;
        buf[r >> 6] |= (uint64_t)1 << (r & 63);
      }
    }
    int a = -1, b = -1;
    for (int w = 0; w < W && b < 0; w++) {
      for (uint64_t x = buf[w]; x && b < 0; x &= x - 1) {
        (a < 0 ? a : b) = w * 64 + ctz64(x);
      }
    }
    if (a < 0) {
      has_empty = true;
    } else if (b < 0) {
      single[a >> 6] |= (uint64_t)1 << (a & 63);
    } else {
      first[a >> 6] |= (uint64_t)1 << (a & 63);
      const size_t s = slot(a, b);
      next.push_back(head[s]);
      head[s] = (int)next.size() - 1;
      rows.insert(rows.end(), buf.begin(), buf.end());
    }
  }

  bool has_subset_of(const uint64_t* row, int W_row) {
    if (has_empty) return true;
    std::fill(buf.begin(), buf.end(), 0);
    for (int w = 0; w < W_row; w++) {
      for (uint64_t x = row[w]; x; x &= x - 1) {
        const int r = pos[w * 64 + ctz64(x)];
        if (r >= 0) buf[r >> 6] |= (uint64_t)1 << (r & 63);
      }
    }
    for (int w = 0; w < W; w++) {
      if (buf[w] & single[w]) return true;
    }
    if (next.empty()) return false;

    members.clear();
    for (int w = 0; w < W; w++) {
      for (uint64_t x = buf[w]; x; x &= x - 1) {
        members.push_back(w * 64 + ctz64(x));
      }
    }
    const size_t m = members.size();
    for (size_t i = 0; i + 1 < m; i++) {
      const int a = members[i];
      if (!((first[a >> 6] >> (a & 63)) & 1)) continue;
      for (size_t j = i + 1; j < m; j++) {
        for (int k = head[slot(a, members[j])]; k >= 0; k = next[k]) {
          const uint64_t* kb = &rows[(size_t)k * W];
          int w = 0;
          while (w < W && !(kb[w] & ~buf[w])) w++;
          if (w == W) return true;
        }
      }
    }
    return false;
  }
};

// How many sets hold each event.
inline std::vector<size_t> event_counts(const BitSets& bs) {
  std::vector<size_t> freq((size_t)bs.W * 64, 0);
  const size_t n = bs.n();
  for (size_t i = 0; i < n; i++) {
    const uint64_t* b = bs.row(i);
    for (int w = 0; w < bs.W; w++) {
      for (uint64_t x = b[w]; x; x &= x - 1) freq[w * 64 + ctz64(x)]++;
    }
  }
  return freq;
}

// Indices of the minimal sets, fewest events first (ties in input order). If
// `sizes` is not null it receives every input set's size. Sets of one size
// cannot absorb each other, so each size is checked for duplicates and then
// tested against the kept sets of smaller sizes only.
inline std::vector<int> minimal_sets(const BitSets& bs,
                                     std::vector<int>* sizes = nullptr) {
  const int W = bs.W;
  const size_t n = bs.n();
  std::vector<int> size(n), ord(n), kept;
  std::vector<size_t> start((size_t)W * 64 + 2, 0);  // where each size begins
  for (size_t i = 0; i < n; i++) {
    size[i] = bs.count(i);
    start[size[i] + 1]++;
  }
  for (size_t s = 1; s < start.size(); s++) start[s] += start[s - 1];
  std::vector<size_t> at(start);
  for (size_t i = 0; i < n; i++) ord[at[size[i]]++] = (int)i;
  tfcore::check_interrupt();

  if (n > 0 && size[ord[0]] == 0) {
    kept.push_back(ord[0]);  // the empty set lies inside every other
  } else if (n > 0) {
    SubsetIndex index(event_counts(bs), n);
    std::vector<int> seen;
    for (size_t s = 1; s + 1 < start.size() && start[s] < n; s++) {
      const size_t from = start[s], to = start[s + 1];
      if (from == to) continue;
      const size_t kept_before = kept.size();
      const size_t h = pow2_at_least(2 * (to - from));
      seen.assign(h, -1);
      for (size_t r = from; r < to; r++) {
        if ((r & 0xFFF) == 0) tfcore::check_interrupt();
        const int i = ord[r];
        const uint64_t* c = bs.row(i);
        uint64_t key = 0;
        for (int w = 0; w < W; w++) {
          key = (key ^ c[w]) * 0x9E3779B97F4A7C15ULL;
          key ^= key >> 32;
        }
        size_t q = (size_t)key & (h - 1);
        while (seen[q] >= 0 && !std::equal(c, c + W, bs.row(seen[q]))) {
          q = (q + 1) & (h - 1);
        }
        if (seen[q] >= 0) continue;
        seen[q] = i;
        if (!index.has_subset_of(c, W)) kept.push_back(i);
      }
      if (to == n) break;
      for (size_t k = kept_before; k < kept.size(); k++) {
        index.add(bs.row(kept[k]), W);
      }
    }
  }

  if (sizes) *sizes = std::move(size);
  return kept;
}
// The kept sets, ordered for listing: events in rank order, sets ordered by
// number of events, then by their rank sequence. `rank[e]` (e 0-based) is the
// event's 0-based position in the caller's ordering. Set `ord[q]` is the q-th
// to list; its ranks are ranks[start[ord[q]] .. start[ord[q] + 1]).
struct Listing {
  std::vector<int> ranks;
  std::vector<size_t> start, ord;
};

inline Listing kept_order(const BitSets& bs, const std::vector<int>& kept,
                          const std::vector<int>& rank) {
  Listing L;
  const size_t m = kept.size();
  L.start.assign(m + 1, 0);
  for (size_t q = 0; q < m; q++) {
    const uint64_t* b = bs.row(kept[q]);
    const size_t s0 = L.ranks.size();
    for (int w = 0; w < bs.W; w++) {
      for (uint64_t x = b[w]; x; x &= x - 1) {
        L.ranks.push_back(rank[w * 64 + ctz64(x)]);
      }
    }
    std::sort(L.ranks.begin() + s0, L.ranks.end());
    L.start[q + 1] = L.ranks.size();
    if ((q & 0xFFFF) == 0) tfcore::check_interrupt();
  }

  L.ord.resize(m);
  for (size_t q = 0; q < m; q++) L.ord[q] = q;
  const std::vector<int>& ranks = L.ranks;
  const std::vector<size_t>& start = L.start;
  std::sort(L.ord.begin(), L.ord.end(), [&](size_t a, size_t b) {
    const size_t la = start[a + 1] - start[a], lb = start[b + 1] - start[b];
    if (la != lb) return la < lb;
    return std::lexicographical_compare(
        ranks.begin() + start[a], ranks.begin() + start[a + 1],
        ranks.begin() + start[b], ranks.begin() + start[b + 1]);
  });
  tfcore::check_interrupt();
  return L;
}

// Builds each set's string, events joined by "*", in listing order, and calls
// emit(q, s) for the q-th set (q 0-based, s a std::string valid for the call).
// `label[e]` is event e's name; label.size() is the number of events.
template <class Emit>
void paste(const Listing& L, const std::vector<int>& rank,
           const std::vector<std::string>& label, Emit emit) {
  const int n_events = (int)label.size();
  std::vector<int> by_rank(n_events, -1);
  for (int e = 0; e < n_events; e++) {
    if (rank[e] >= 0 && rank[e] < n_events) by_rank[rank[e]] = e;
  }
  const size_t m = L.ord.size();
  std::string s;
  for (size_t q = 0; q < m; q++) {
    const size_t a = L.ord[q];
    s.clear();
    for (size_t p = L.start[a]; p < L.start[a + 1]; p++) {
      if (p > L.start[a]) s += '*';
      s += label[by_rank[L.ranks[p]]];
    }
    emit(q, s);
    if ((q & 0xFFFF) == 0) tfcore::check_interrupt();
  }
}

#endif
