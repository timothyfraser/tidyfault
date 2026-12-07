// bitset_r.h: the R side of the bit-set core. Turns the kept sets into an R
// character vector, with the same labels and order as the core's paste().
#ifndef TIDYFAULT_BITSET_R_H
#define TIDYFAULT_BITSET_R_H

#include <Rcpp.h>
#include "core/bitset.h"

// R's interrupt check, for tfcore::InterruptScope.
static inline void tf_r_check() { Rcpp::checkUserInterrupt(); }

// The kept sets as strings: events in rank order joined by "*", sets ordered
// by number of events, then by their rank sequence. `rank[e]` (e 0-based) is
// the event's 0-based position in the caller's ordering; `names[e]` its label.
inline Rcpp::CharacterVector kept_to_strings(const BitSets& bs,
                                             const std::vector<int>& kept,
                                             const std::vector<int>& rank,
                                             const Rcpp::CharacterVector& names) {
  const int n_events = (int)names.size();
  std::vector<std::string> label(n_events);
  for (int e = 0; e < n_events; e++) {
    SEXP ch = STRING_ELT(names, e);
    if (ch != NA_STRING) label[e] = Rf_translateCharUTF8(ch);
  }
  const Listing L = kept_order(bs, kept, rank);
  Rcpp::CharacterVector out(kept.size());
  paste(L, rank, label, [&](size_t q, const std::string& s) {
    out[q] = Rf_mkCharLenCE(s.c_str(), (int)s.size(), CE_UTF8);
  });
  return out;
}

#endif
