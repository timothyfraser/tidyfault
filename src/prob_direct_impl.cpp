// Exact top-event probability from the Boolean formula itself (see
// R/quantify_prob_direct.R for the method in words). The solver lives in
// core/prob_direct.h; this file reads R's parse tree into its formula table and
// turns its statuses into the list R expects.

#include <Rcpp.h>
#include <algorithm>
#include <cmath>
#include <unordered_map>
#include <vector>

#include "core/prob_direct.h"

namespace {

using tfcore::prob::Formula;
using tfcore::prob::Op;
using tfcore::prob::AND;
using tfcore::prob::OR;
using tfcore::prob::NOT;
using tfcore::prob::XOR;
using tfcore::prob::VOTE;
using tfcore::prob::CONSTANT;
using tfcore::prob::EVENT;
typedef std::vector<int> Ids;

static void r_check() { Rcpp::checkUserInterrupt(); }

// Reads an R expression made of `(`, `+`, `*`, not(x), xor(a, b), vote(k, ...),
// the constants 0 and 1, and event names.
class Reader {
 public:
  bool ok;
  Reader(Formula& F, Rcpp::CharacterVector names)
    : ok(true), F(F), plus(Rf_install("+")), times(Rf_install("*")), paren(Rf_install("(")),
      not_(Rf_install("not")), xor_(Rf_install("xor")), vote(Rf_install("vote")),
      brace(Rf_install("{")), arrow(Rf_install("<-")), equals(Rf_install("=")) {
    for (int i = 0; i < names.size(); ++i)
      events.emplace(Rf_installTrChar(STRING_ELT(names, i)), i);
  }

  int read(SEXP e) {
    e = strip(e);
    if (TYPEOF(e) == SYMSXP) {
      auto local = locals.find(e);
      if (local != locals.end()) return local->second;
      auto it = events.find(e);
      return it == events.end() ? fail() : F.event(it->second);
    }
    if (is_number(e)) {
      const double x = Rf_asReal(e);
      return x == 0.0 || x == 1.0 ? static_cast<int>(x) : fail();
    }
    if (TYPEOF(e) != LANGSXP) return fail();
    if (CAR(e) == brace) return read_block(e);
    auto hit = seen.find(e);
    if (hit != seen.end()) return hit->second;
    if (!is_call(e, plus) && !is_call(e, times)) {
      const int res = read_gate(e);
      seen[e] = res;
      return res;
    }
    // Follow a chain such as ((a + b) + c) + d without one call per link.
    const SEXP sign = CAR(e);
    Ids in;
    SEXP cur = e;
    for (; is_call(cur, sign); cur = strip(CADR(cur))) {
      in.push_back(read(CADDR(cur)));
      if (!ok) return 0;
    }
    in.push_back(read(cur));
    if (!ok) return 0;
    std::reverse(in.begin(), in.end());
    const int res = F.make(sign == plus ? OR : AND, in);
    seen[e] = res;
    return res;
  }

 private:
  Formula& F;
  SEXP plus, times, paren, not_, xor_, vote, brace, arrow, equals;
  std::unordered_map<SEXP, int> events, seen, locals;

  // { name <- formula; ...; formula }: each name is set once, before it is used.
  int read_block(SEXP e) {
    SEXP s = CDR(e);
    if (s == R_NilValue) return fail();
    for (; CDR(s) != R_NilValue; s = CDR(s)) {
      const SEXP a = CAR(s);
      if (!is_call(a, arrow) && !is_call(a, equals)) return fail();
      const SEXP name = CADR(a);
      if (TYPEOF(name) != SYMSXP || events.count(name) || locals.count(name)) return fail();
      const int value = read(CADDR(a));
      if (!ok) return 0;
      locals.emplace(name, value);
    }
    return read(CAR(s));
  }

  int read_gate(SEXP e) {
    const SEXP f = CAR(e);
    const int n_args = Rf_length(e) - 1;
    SEXP arg = CDR(e);
    Op o;
    int need = 0;
    if (f == not_ && n_args == 1) {
      o = NOT;
    } else if (f == xor_ && n_args == 2) {
      o = XOR;
    } else if (f == vote && n_args > 1 && is_number(CAR(arg))) {
      const double k = Rf_asReal(CAR(arg));
      if (!(k > 0 && k == std::floor(k))) return fail();
      o = VOTE;
      need = static_cast<int>(std::min(k, double(n_args)));
      arg = CDR(arg);
    } else {
      return fail();
    }
    Ids in;
    for (; arg != R_NilValue; arg = CDR(arg)) {
      in.push_back(read(CAR(arg)));
      if (!ok) return 0;
    }
    return F.make(o, in, need);
  }

  int fail() { ok = false; return 0; }
  static bool is_number(SEXP e) {
    return (TYPEOF(e) == REALSXP || TYPEOF(e) == INTSXP) && Rf_length(e) == 1;
  }
  static bool is_call(SEXP e, SEXP f) {
    return TYPEOF(e) == LANGSXP && CAR(e) == f && Rf_length(e) == 3;
  }
  SEXP strip(SEXP e) const {
    while (TYPEOF(e) == LANGSXP && CAR(e) == paren && Rf_length(e) == 2) e = CADR(e);
    return e;
  }
};

}  // namespace

// [[Rcpp::export]]
Rcpp::List prob_direct_cpp_impl(SEXP formula, Rcpp::CharacterVector events,
                                Rcpp::NumericMatrix P, double max_splits,
                                std::string engine = "split", double max_nodes = 2e7) {
  tfcore::InterruptScope scope(r_check);
  const int n_events = events.size();
  Formula F(n_events);
  Reader reader(F, events);
  const int root = reader.read(formula);
  if (!reader.ok) return Rcpp::List::create(Rcpp::_["status"] = "not a formula");

  tfcore::prob::Result r = tfcore::prob::prob_direct(
      F, root, n_events, P.begin(), P.nrow(), max_splits, engine == "table", max_nodes);
  if (r.status == tfcore::TOO_MANY_SPLITS)
    return Rcpp::List::create(Rcpp::_["status"] = tfcore::status_text(r.status),
                              Rcpp::_["splits"] = r.splits);
  if (r.status == tfcore::TOO_MANY_NODES)
    return Rcpp::List::create(Rcpp::_["status"] = tfcore::status_text(r.status),
                              Rcpp::_["nodes"] = r.nodes);
  return Rcpp::List::create(Rcpp::_["status"] = "ok", Rcpp::_["prob"] = Rcpp::wrap(r.prob),
                            Rcpp::_["splits"] = r.splits, Rcpp::_["nodes"] = r.nodes);
}
