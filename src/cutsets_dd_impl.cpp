// Minimal cut sets with decision diagrams, after Rauzy (1993): the tree's
// function as a binary decision diagram, then its minimal sets as a family
// of sets (zero-suppressed), counted by size or listed. The engine is in
// core/cutsets_dd.h; this file reads the R vectors and shapes the result.
#include <Rcpp.h>
#include <string>
#include <vector>
#include "core/common.h"
#include "core/bitset.h"
#include "core/cutset_result.h"
#include "core/cutsets_dd.h"
#include "bitset_r.h"
using namespace Rcpp;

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
  tfcore::GateTable T;
  T.gate_type = gate_type.begin();
  T.n_gates = (int)gate_type.size();
  T.child_flat = child_flat.begin();
  T.child_is_gate = child_is_gate.begin();
  T.child_start = child_start.begin();
  T.child_end = child_end.begin();
  T.order = order.begin();
  T.n_order = (int)order.size();
  T.n_events = n_events;

  tfcore::InterruptScope scope(tf_r_check);
  const tfcore::CutsetResult res =
      tfcore::cutsets_dd(T, max_order, max_sets, max_nodes, count_only);

  if (res.status == tfcore::TOO_MANY_NODES) {
    return List::create(_["status"] = tfcore::status_text(res.status));
  }
  if (res.status == tfcore::TOO_MANY_SETS) {
    return List::create(_["status"] = tfcore::status_text(res.status),
                        _["total"] = res.total);
  }
  if (count_only) {
    return List::create(_["order"] = wrap(res.sizes), _["n"] = wrap(res.n));
  }

  std::vector<std::string> label(n_events);
  for (int e = 0; e < n_events; e++) {
    SEXP ch = STRING_ELT(names, e);
    if (ch != NA_STRING) label[e] = Rf_translateCharUTF8(ch);
  }
  std::vector<int> rank(n_events);
  for (int e = 0; e < n_events; e++) rank[e] = e;
  CharacterVector out(res.listing.ord.size());
  paste(res.listing, rank, label, [&](size_t q, const std::string& s) {
    out[q] = Rf_mkCharLenCE(s.c_str(), (int)s.size(), CE_UTF8);
  });
  return out;
}
