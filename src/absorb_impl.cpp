// absorb_impl.cpp
// Minimal cut sets by absorption, in C++. The bit-set core is in bitset.h.
//
// Each product is a set of basic events, given as 1-based integer indices.
// [[Rcpp::plugins(cpp11)]]
#include <Rcpp.h>
#include "bitset_r.h"

using namespace Rcpp;

static BitSets encode_products(IntegerVector flat, IntegerVector lens,
                               int n_events) {
  const int n_prod = lens.size();
  BitSets bs(n_prod, n_events);
  R_xlen_t pos = 0;
  for (int i = 0; i < n_prod; i++) {
    for (int k = 0; k < lens[i]; k++, pos++) {
      int e = flat[pos];
      if (e == NA_INTEGER || e < 1 || e > n_events) {
        stop("absorb_cpp_impl(): event index out of range.");
      }
      bs.set(i, e - 1);
    }
    if ((i & 0xFFFF) == 0) checkUserInterrupt();
  }
  return bs;
}

// [[Rcpp::export]]
List absorb_cpp_impl(IntegerVector flat, IntegerVector lens, int n_events) {
  tfcore::InterruptScope scope(tf_r_check);
  BitSets bs = encode_products(flat, lens, n_events);
  std::vector<int> size;
  std::vector<int> kept = minimal_sets(bs, &size);

  List out(kept.size());
  for (size_t m = 0; m < kept.size(); m++) {
    const uint64_t* b = bs.row(kept[m]);
    IntegerVector v(size[kept[m]]);
    int q = 0;
    for (int e = 0; e < n_events; e++) {
      if (b[e >> 6] & ((uint64_t)1 << (e & 63))) v[q++] = e + 1;
    }
    out[m] = v;
  }
  return out;
}

// Minimal sets as strings. `rank[e]` is event e's 1-based position in R's
// sort() of the labels in use; `names` are the labels.
// [[Rcpp::export]]
CharacterVector absorb_strings_cpp(IntegerVector flat, IntegerVector lens,
                                   int n_events, IntegerVector rank,
                                   CharacterVector names) {
  tfcore::InterruptScope scope(tf_r_check);
  if (rank.size() != n_events || names.size() != n_events) {
    stop("absorb_strings_cpp(): rank and names must have length n_events.");
  }
  BitSets bs = encode_products(flat, lens, n_events);
  std::vector<int> kept = minimal_sets(bs);
  std::vector<int> rk(n_events);
  for (int e = 0; e < n_events; e++) {
    rk[e] = rank[e] == NA_INTEGER ? -1 : rank[e] - 1;
  }
  return kept_to_strings(bs, kept, rk, names);
}
