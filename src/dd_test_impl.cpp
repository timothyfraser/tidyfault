// Test hooks for dd.h.
#include <Rcpp.h>
#include "core/dd.h"

static void r_check() { Rcpp::checkUserInterrupt(); }

// Gates are given inputs first, 0-based. type: 1 and, 2 or, 3 not, 4 xor,
// 5 at least k. child_kind: 0 gate, 1 event (its level), 2 constant.
// Returns the truth table of every gate on all 2^n_events rows (bit v of the
// row number: event v fails), after freeing every row no gate needs when
// `collect` is true.
// [[Rcpp::export]]
Rcpp::List dd_test_formula_cpp(Rcpp::IntegerVector type, Rcpp::IntegerVector k,
                               Rcpp::IntegerVector child_start,
                               Rcpp::IntegerVector child_end,
                               Rcpp::IntegerVector child_kind,
                               Rcpp::IntegerVector child_val, int n_events,
                               double max_rows, bool collect) {
  tfcore::InterruptScope scope(r_check);
  tfdd::Table t((size_t)max_rows);
  const int n_gates = type.size();
  std::vector<int> of(n_gates, 0);
  try {
    for (int g = 0; g < n_gates; g++) {
      std::vector<int> in;
      for (int c = child_start[g]; c < child_end[g]; c++)
        in.push_back(child_kind[c] == 0   ? of[child_val[c]]
                     : child_kind[c] == 1 ? t.event(child_val[c])
                                          : child_val[c]);
      int r = in.empty() ? 0 : in[0];
      if (type[g] == 3) {
        r = t.lnot(in[0]);
      } else if (type[g] == 5) {
        r = t.at_least(k[g], in);
      } else {
        for (size_t i = 1; i < in.size(); i++)
          r = type[g] == 1   ? t.land(r, in[i])
              : type[g] == 2 ? t.lor(r, in[i])
                             : t.lxor(r, in[i]);
      }
      of[g] = r;
    }
  } catch (tfdd::TooManyNodes&) {
    return Rcpp::List::create(Rcpp::Named("status") = "too many nodes",
                              Rcpp::Named("rows") = (double)t.size());
  }
  const double made = (double)t.size();
  const double freed = collect ? (double)t.collect(of) : 0.0;
  const int n_rows = 1 << n_events;
  Rcpp::LogicalMatrix truth(n_rows, n_gates);
  for (int row = 0; row < n_rows; row++)
    for (int g = 0; g < n_gates; g++) {
      int f = of[g];
      while (f > 1) f = (row >> t.level(f)) & 1 ? t.hi(f) : t.lo(f);
      truth(row, g) = f == 1;
    }
  bool inputs_first = true;
  for (size_t n = 2; n < t.size(); n++)
    if (t.lo((int)n) >= (int)n || t.hi((int)n) >= (int)n) inputs_first = false;
  return Rcpp::List::create(
      Rcpp::Named("status") = "ok", Rcpp::Named("rows") = (double)t.size(),
      Rcpp::Named("made") = made, Rcpp::Named("freed") = freed,
      Rcpp::Named("inputs_first") = inputs_first, Rcpp::Named("truth") = truth);
}

// x1 & x2 | x3 & x4 | ... with n_pairs pairs; events ordered pairwise, or
// (pairwise = false) all first events before all second ones.
// Returns the live rows of the result (constants not counted), or the
// status "too many nodes" when max_rows is passed.
// [[Rcpp::export]]
Rcpp::List dd_test_pairs_cpp(int n_pairs, bool pairwise, double max_rows) {
  tfcore::InterruptScope scope(r_check);
  tfdd::Table t((size_t)max_rows);
  try {
    int r = 0;
    for (int i = 0; i < n_pairs; i++)
      r = t.lor(r, pairwise ? t.land(t.event(2 * i), t.event(2 * i + 1))
                            : t.land(t.event(i), t.event(i + n_pairs)));
    std::vector<int> roots(1, r);
    return Rcpp::List::create(Rcpp::Named("status") = "ok",
                              Rcpp::Named("rows") = (double)t.live(roots).size(),
                              Rcpp::Named("made") = (double)t.size());
  } catch (tfdd::TooManyNodes&) {
    return Rcpp::List::create(Rcpp::Named("status") = "too many nodes",
                              Rcpp::Named("rows") = (double)t.size());
  }
}
