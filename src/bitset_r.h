// bitset_r.h: the R side of the bit-set core. Turns the kept sets into an R
// character vector, with the same labels and order as the core's paste().
#ifndef TIDYFAULT_BITSET_R_H
#define TIDYFAULT_BITSET_R_H

#include <Rcpp.h>
#include "core/bitset.h"

// R's interrupt check, for tfcore::InterruptScope.
static inline void tf_r_check() { Rcpp::checkUserInterrupt(); }

// A listing as strings: events in rank order joined by "*", in the listing's
// order. `rank[e]` (e 0-based) is the event's 0-based position in the
// caller's ordering; `names[e]` its label (NA gives an empty label).
inline Rcpp::CharacterVector listing_to_strings(const Listing& L,
                                                const std::vector<int>& rank,
                                                const Rcpp::CharacterVector& names) {
  const int n_events = (int)names.size();
  std::vector<std::string> label(n_events);
  for (int e = 0; e < n_events; e++) {
    SEXP ch = STRING_ELT(names, e);
    if (ch != NA_STRING) label[e] = Rf_translateCharUTF8(ch);
  }
  Rcpp::CharacterVector out(L.ord.size());
  paste(L, rank, label, [&](size_t q, const std::string& s) {
    out[q] = Rf_mkCharLenCE(s.c_str(), (int)s.size(), CE_UTF8);
  });
  return out;
}

// The same with the identity rank: events in the order of `names`.
inline Rcpp::CharacterVector listing_to_strings(const Listing& L,
                                                const Rcpp::CharacterVector& names) {
  std::vector<int> rank(names.size());
  for (size_t e = 0; e < rank.size(); e++) rank[e] = (int)e;
  return listing_to_strings(L, rank, names);
}

// The kept sets as strings, ordered by number of events, then by their rank
// sequence.
inline Rcpp::CharacterVector kept_to_strings(const BitSets& bs,
                                             const std::vector<int>& kept,
                                             const std::vector<int>& rank,
                                             const Rcpp::CharacterVector& names) {
  return listing_to_strings(kept_order(bs, kept, rank), rank, names);
}

#endif
