// bitset.h
// Bit sets of basic events and absorption (minimal sets), header only.
//
// A BitSets holds n sets over n_events events, W 64-bit words each, in one
// flat vector. minimal_sets() drops duplicates and every set that has a
// kept subset, and returns the kept indices, fewest events first.
#ifndef TIDYFAULT_BITSET_H
#define TIDYFAULT_BITSET_H

#include <Rcpp.h>
#include <algorithm>
#include <cstdint>
#include <string>
#include <vector>

inline int popcount64(uint64_t x) {
  int c = 0;
  while (x) {
    x &= x - 1;
    c++;
  }
  return c;
}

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

// Indices of the minimal sets, fewest events first (ties by bit pattern).
// Kept sets are bucketed under one member event, so a candidate is tested
// only against kept sets filed under one of its own events. If `sizes` is
// not null it receives every input set's size.
inline std::vector<int> minimal_sets(const BitSets& bs,
                                     std::vector<int>* sizes = nullptr) {
  const int n_events = bs.W * 64;
  const int n_prod = (int)bs.n();
  const int W = bs.W;

  std::vector<int> size(n_prod);
  for (int i = 0; i < n_prod; i++) {
    size[i] = bs.count(i);
    if ((i & 0xFFFF) == 0) Rcpp::checkUserInterrupt();
  }

  std::vector<int> ord(n_prod);
  for (int i = 0; i < n_prod; i++) ord[i] = i;
  std::sort(ord.begin(), ord.end(), [&](int a, int b) {
    if (size[a] != size[b]) return size[a] < size[b];
    const uint64_t* x = bs.row(a);
    const uint64_t* y = bs.row(b);
    for (int w = 0; w < W; w++) {
      if (x[w] != y[w]) return x[w] < y[w];
    }
    return a < b;
  });
  Rcpp::checkUserInterrupt();

  std::vector<std::vector<int>> bucket(n_events);
  std::vector<int> kept;
  std::vector<int> members;
  members.reserve(64);

  for (int r = 0; r < n_prod; r++) {
    if ((r & 0x3FF) == 0) Rcpp::checkUserInterrupt();
    const int i = ord[r];
    const uint64_t* c = bs.row(i);

    if (r > 0) {
      const int j = ord[r - 1];
      if (size[j] == size[i] && std::equal(c, c + W, bs.row(j))) continue;
    }

    members.clear();
    for (int w = 0; w < W; w++) {
      uint64_t x = c[w];
      while (x) {
        int t = 0;
        uint64_t y = x;
        while (!(y & 1)) {
          y >>= 1;
          t++;
        }
        members.push_back(w * 64 + t);
        x &= x - 1;
      }
    }

    // An empty product is a subset of every other product.
    if (members.empty()) {
      if (kept.empty()) kept.push_back(i);
      continue;
    }
    if (!kept.empty() && size[kept[0]] == 0) continue;

    bool absorbed = false;
    for (int e : members) {
      for (int k : bucket[e]) {
        if (size[k] >= size[i]) continue;
        const uint64_t* kb = bs.row(k);
        bool subset = true;
        for (int w = 0; w < W; w++) {
          if (kb[w] & ~c[w]) {
            subset = false;
            break;
          }
        }
        if (subset) {
          absorbed = true;
          break;
        }
      }
      if (absorbed) break;
    }
    if (absorbed) continue;

    kept.push_back(i);
    int best = members[0];
    for (int e : members) {
      if (bucket[e].size() < bucket[best].size()) best = e;
    }
    bucket[best].push_back(i);
  }

  if (sizes) *sizes = std::move(size);
  return kept;
}

// The kept sets as strings: events in rank order joined by "*", sets ordered
// by number of events, then by their rank sequence. `rank[e]` (e 0-based) is
// the event's 0-based position in the caller's ordering; `names[e]` its label.
inline Rcpp::CharacterVector kept_to_strings(const BitSets& bs,
                                             const std::vector<int>& kept,
                                             const std::vector<int>& rank,
                                             const Rcpp::CharacterVector& names) {
  const int n_events = (int)names.size();
  const size_t m = kept.size();
  std::vector<size_t> start(m + 1, 0);
  std::vector<int> ranks;
  for (size_t q = 0; q < m; q++) {
    const uint64_t* b = bs.row(kept[q]);
    const size_t s0 = ranks.size();
    for (int e = 0; e < n_events; e++) {
      if (b[e >> 6] & ((uint64_t)1 << (e & 63))) ranks.push_back(rank[e]);
    }
    std::sort(ranks.begin() + s0, ranks.end());
    start[q + 1] = ranks.size();
    if ((q & 0xFFFF) == 0) Rcpp::checkUserInterrupt();
  }

  std::vector<int> by_rank(n_events, -1);
  for (int e = 0; e < n_events; e++) {
    if (rank[e] >= 0 && rank[e] < n_events) by_rank[rank[e]] = e;
  }
  std::vector<std::string> label(n_events);
  for (int e = 0; e < n_events; e++) {
    SEXP ch = STRING_ELT(names, e);
    if (ch != NA_STRING) label[e] = Rf_translateCharUTF8(ch);
  }

  std::vector<size_t> ord(m);
  for (size_t q = 0; q < m; q++) ord[q] = q;
  std::sort(ord.begin(), ord.end(), [&](size_t a, size_t b) {
    const size_t la = start[a + 1] - start[a], lb = start[b + 1] - start[b];
    if (la != lb) return la < lb;
    return std::lexicographical_compare(
        ranks.begin() + start[a], ranks.begin() + start[a + 1],
        ranks.begin() + start[b], ranks.begin() + start[b + 1]);
  });
  Rcpp::checkUserInterrupt();

  Rcpp::CharacterVector out(m);
  std::string s;
  for (size_t q = 0; q < m; q++) {
    const size_t a = ord[q];
    s.clear();
    for (size_t p = start[a]; p < start[a + 1]; p++) {
      if (p > start[a]) s += '*';
      s += label[by_rank[ranks[p]]];
    }
    out[q] = Rf_mkCharLenCE(s.c_str(), (int)s.size(), CE_UTF8);
    if ((q & 0xFFFF) == 0) Rcpp::checkUserInterrupt();
  }
  return out;
}

#endif
