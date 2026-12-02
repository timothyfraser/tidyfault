// absorb_impl.cpp
// Minimal cut sets by absorption, in C++.
//
// Each product is a set of basic events, given as 1-based integer indices.
// Products become bit sets (vectors of 64-bit words, so any number of events
// works), duplicates are dropped, and the rest are visited fewest events
// first. A candidate is kept only if no kept set is a subset of it. Kept sets
// are bucketed by one of their member events, so a candidate is tested only
// against kept sets filed under one of its own events.
// [[Rcpp::plugins(cpp11)]]
#include <Rcpp.h>
#include <algorithm>
#include <cstdint>
#include <vector>

using namespace Rcpp;

static inline int popcount64(uint64_t x) {
  int c = 0;
  while (x) {
    x &= x - 1;
    c++;
  }
  return c;
}

// [[Rcpp::export]]
List absorb_cpp_impl(IntegerVector flat, IntegerVector lens, int n_events) {
  const int n_prod = lens.size();
  const int W = n_events > 0 ? (n_events + 63) / 64 : 1;

  // 1. Encode every product as a bit set.
  std::vector<uint64_t> bits((size_t)n_prod * W, 0);
  std::vector<int> size(n_prod, 0);
  R_xlen_t pos = 0;
  for (int i = 0; i < n_prod; i++) {
    uint64_t* b = &bits[(size_t)i * W];
    for (int k = 0; k < lens[i]; k++, pos++) {
      int e = flat[pos];
      if (e == NA_INTEGER || e < 1 || e > n_events) {
        stop("absorb_cpp_impl(): event index out of range.");
      }
      e -= 1;
      b[e >> 6] |= (uint64_t)1 << (e & 63);
    }
    int s = 0;
    for (int w = 0; w < W; w++) s += popcount64(b[w]);
    size[i] = s;
    if ((i & 0xFFFF) == 0) checkUserInterrupt();
  }

  // 2. Order by size, then by bit pattern, and drop duplicates.
  std::vector<int> ord(n_prod);
  for (int i = 0; i < n_prod; i++) ord[i] = i;
  std::sort(ord.begin(), ord.end(), [&](int a, int b) {
    if (size[a] != size[b]) return size[a] < size[b];
    const uint64_t* x = &bits[(size_t)a * W];
    const uint64_t* y = &bits[(size_t)b * W];
    for (int w = 0; w < W; w++) {
      if (x[w] != y[w]) return x[w] < y[w];
    }
    return a < b;
  });
  checkUserInterrupt();

  // 3. Absorption. bucket[e] holds kept sets filed under event e; each kept
  // set is filed once, under its member with the smallest bucket so far.
  std::vector<std::vector<int>> bucket(n_events > 0 ? n_events : 1);
  std::vector<int> kept;
  std::vector<int> members;
  members.reserve(64);

  for (int r = 0; r < n_prod; r++) {
    if ((r & 0x3FF) == 0) checkUserInterrupt();
    const int i = ord[r];
    const uint64_t* c = &bits[(size_t)i * W];

    if (r > 0) {
      const int j = ord[r - 1];
      if (size[j] == size[i] &&
          std::equal(c, c + W, &bits[(size_t)j * W])) {
        continue;  // duplicate of the previous product
      }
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
      const std::vector<int>& bk = bucket[e];
      for (int k : bk) {
        if (size[k] >= size[i]) continue;
        const uint64_t* kb = &bits[(size_t)k * W];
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

  // 4. Return each kept set as its sorted 1-based event indices.
  List out(kept.size());
  for (size_t m = 0; m < kept.size(); m++) {
    const uint64_t* b = &bits[(size_t)kept[m] * W];
    IntegerVector v(size[kept[m]]);
    int q = 0;
    for (int e = 0; e < n_events; e++) {
      if (b[e >> 6] & ((uint64_t)1 << (e & 63))) v[q++] = e + 1;
    }
    out[m] = v;
  }
  return out;
}
