// cutsets_bottomup_impl.cpp
// Rcpp wrapper for the bottom-up cut-set engine in core/cutsets_bottomup.h.
// [[Rcpp::plugins(cpp11)]]
#include <Rcpp.h>
#include <algorithm>
#include <numeric>
#include "core/common.h"
#include "core/cutsets_bottomup.h"
#include "bitset_r.h"

using namespace Rcpp;

// `order` lists the gates children first (0-based rows); its last is the one
// under the top event. A child is a gate row or an event, both 0-based; events
// are numbered in the order their names sort. `names` are the event names.
// [[Rcpp::export]]
SEXP cutsets_bottomup_cpp(IntegerVector gate_type, IntegerVector child_flat,
                                     IntegerVector child_start, IntegerVector child_end,
                                     LogicalVector child_is_gate, IntegerVector order,
                                     CharacterVector names, CharacterVector gate_names,
                                     int max_order, double max_sets) {
  const int n_events = names.size();
  tfcore::InterruptScope scope(&tf_r_check);

  tfcore::GateTable t;
  t.gate_type = gate_type.begin();
  t.n_gates = gate_type.size();
  t.child_flat = child_flat.begin();
  t.child_is_gate = child_is_gate.begin();
  t.child_start = child_start.begin();
  t.child_end = child_end.begin();
  t.order = order.begin();
  t.n_order = order.size();
  t.n_events = n_events;

  const tfcore::CutsetResult res = tfcore::cutsets_bottomup(t, max_order, max_sets);
  if (res.status == tfcore::TOO_MANY_SETS) {
    return List::create(_["status"] = tfcore::status_text(res.status),
                        _["gate"] = as<std::string>(gate_names[res.gate]),
                        _["limit"] = res.limit);
  }

  std::vector<std::string> label(n_events);
  for (int e = 0; e < n_events; e++) {
    SEXP ch = STRING_ELT(names, e);
    if (ch != NA_STRING) label[e] = Rf_translateCharUTF8(ch);
  }
  std::vector<int> rank(n_events);
  std::iota(rank.begin(), rank.end(), 0);
  CharacterVector out(res.listing.ord.size());
  paste(res.listing, rank, label, [&](size_t q, const std::string& s) {
    out[q] = Rf_mkCharLenCE(s.c_str(), (int)s.size(), CE_UTF8);
  });
  return wrap(out);
}
