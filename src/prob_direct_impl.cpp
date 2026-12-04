// Exact top-event probability from the Boolean formula itself (see
// R/quantify_prob_direct.R for the method in words).
//
// Three steps:
//  1. The formula is read into a table of nodes. Equal sub-formulas are stored
//     once, so each has one integer id and "was this solved before" is an
//     array lookup.
//  2. The formula is solved symbolically. Inputs that share no event are
//     solved apart; inputs that do are split on a shared event. The result is
//     a list of arithmetic steps, not a number.
//  3. The steps are run on the probability columns, a block of rows at a time.
//
// To add a node type: give it an Op, recognise it in Reader::read(), simplify
// it in Formula::make(), and give the arithmetic for independent inputs in
// Steps::run().

#include <Rcpp.h>
#include <algorithm>
#include <cstdint>
#include <unordered_map>
#include <utility>
#include <vector>

namespace {

typedef std::vector<int> Ids;

enum Op : unsigned char { CONSTANT, EVENT, AND, OR, SPLIT };

struct TooManySplits {};

// Arithmetic steps. Slots 0..n_events-1 are the probability columns, the next
// two hold 0 and 1, and every step writes the slot after the last one.
class Steps {
 public:
  explicit Steps(int n_events) : n_events(n_events), n_slots(n_events + 2) {}

  int constant(int value) const { return n_events + value; }

  int add(Op op, const Ids& args) {
    if (args.size() == 1) return args[0];
    ops.push_back(op);
    first.push_back(pool.size());
    pool.insert(pool.end(), args.begin(), args.end());
    return n_slots++;
  }

  void run(const double* P, int n_rows, double* out, int result) const {
    const int n_work = n_slots - n_events;
    const int block = std::max(1, std::min(512, 2000000 / n_work));
    std::vector<double> work(static_cast<size_t>(n_work) * block, 0.0);
    std::fill(work.begin() + block, work.begin() + 2 * block, 1.0);

    for (int from = 0; from < n_rows; from += block) {
      const int m = std::min(block, n_rows - from);
      if ((from / block) % 64 == 0) Rcpp::checkUserInterrupt();
      auto column = [&](int slot) -> const double* {
        return slot < n_events
          ? P + static_cast<size_t>(slot) * n_rows + from
          : work.data() + static_cast<size_t>(slot - n_events) * block;
      };
      for (size_t s = 0; s < ops.size(); ++s) {
        double* w = work.data() + (s + 2) * block;
        const size_t end = s + 1 < ops.size() ? first[s + 1] : pool.size();
        const double* a = column(pool[first[s]]);
        if (ops[s] == SPLIT) {
          const double* hi = column(pool[first[s] + 1]);
          const double* lo = column(pool[first[s] + 2]);
          for (int r = 0; r < m; ++r) w[r] = a[r] * hi[r] + (1.0 - a[r]) * lo[r];
          continue;
        }
        if (ops[s] == AND) {
          std::copy(a, a + m, w);
          for (size_t j = first[s] + 1; j < end; ++j) {
            const double* b = column(pool[j]);
            for (int r = 0; r < m; ++r) w[r] *= b[r];
          }
        } else {
          std::copy(a, a + m, w);
          for (size_t j = first[s] + 1; j < end; ++j) {
            const double* b = column(pool[j]);
            for (int r = 0; r < m; ++r) w[r] = w[r] + b[r] * (1.0 - w[r]);
          }
        }
      }
      const double* res = column(result);
      std::copy(res, res + m, out + from);
    }
  }

 private:
  int n_events, n_slots;
  std::vector<unsigned char> ops;
  std::vector<size_t> first;
  Ids pool;
};

// Formula nodes, each distinct sub-formula stored once. Ids 0 and 1 are the
// constants; events are numbered 0..n_events-1.
class Formula {
 public:
  explicit Formula(int n_events)
    : words(n_events / 64 + 1), table(1024, -1), memo_key(1024, 0), memo_val(1024, 0) {
    intern(CONSTANT, Ids(1, 0));
    intern(CONSTANT, Ids(1, 1));
  }

  int size() const { return static_cast<int>(ops.size()); }
  Op op(int n) const { return static_cast<Op>(ops[n]); }
  const int* begin(int n) const { return pool.data() + first[n]; }
  const int* end(int n) const { return begin(n) + len[n]; }
  Ids kids(int n) const { return Ids(begin(n), end(n)); }
  const uint64_t* events(int n) const { return bits.data() + static_cast<size_t>(n) * words; }
  bool has(int n, int e) const { return (events(n)[e / 64] >> (e % 64)) & 1; }
  int event(int e) { return intern(EVENT, Ids(1, e)); }
  int n_words() const { return words; }

  // An AND or OR node, simplified: constants fold, same-operator inputs merge,
  // repeats drop, an event that is itself an input is fixed inside the other
  // inputs (a + f is a + f without a; a * f is a * f with a), and an input
  // that another one covers drops (a*b + a*b*c is a*b).
  int make(Op o, Ids in) {
    const int neutral = o == AND ? 1 : 0;
    Ids out;
    for (;;) {
      out.clear();
      for (int k : in) {
        if (k == neutral) continue;
        if (k == 1 - neutral) return k;
        if (op(k) == o) out.insert(out.end(), begin(k), end(k)); else out.push_back(k);
      }
      std::sort(out.begin(), out.end());
      out.erase(std::unique(out.begin(), out.end()), out.end());
      std::vector<uint64_t> lone(words, 0);
      bool any = false, changed = false;
      for (int k : out) {
        if (op(k) != EVENT) continue;
        const int e = *begin(k);
        lone[e / 64] |= uint64_t(1) << (e % 64);
        any = true;
      }
      if (any) for (int& k : out) {
        if (op(k) == EVENT) continue;
        for (int w = 0; w < words; ++w) {
          uint64_t both;
          while ((both = events(k)[w] & lone[w]) != 0) {
            k = assign(k, w * 64 + lowest(both), neutral);
            changed = true;
          }
        }
      }
      if (!changed) break;
      in.swap(out);
    }
    if (out.size() > 1 && out.size() <= 64) absorb(out);
    if (out.empty()) return neutral;
    if (out.size() == 1) return out[0];
    return intern(o, out);
  }

  // The formula with event `e` fixed at 0 or 1.
  int assign(int n, int e, int value) {
    if (!has(n, e)) return n;
    if (op(n) == EVENT) return value;
    const uint64_t key = (uint64_t(n) << 32) | (uint64_t(e) << 1) | uint64_t(value);
    size_t at = mix(key) & (memo_key.size() - 1);
    if (memo_key[at] == key) return memo_val[at];
    Ids k = kids(n);
    for (int& x : k) x = assign(x, e, value);
    const int res = make(op(n), k);
    at = mix(key) & (memo_key.size() - 1);
    memo_key[at] = key;
    memo_val[at] = res;
    return res;
  }

  static int lowest(uint64_t x) {
    int i = 0;
    while (!(x & 0xFF)) { x >>= 8; i += 8; }
    while (!(x & 1)) { x >>= 1; ++i; }
    return i;
  }

 private:
  int words;
  std::vector<unsigned char> ops;
  std::vector<size_t> first;
  Ids len, pool, table;
  std::vector<uint64_t> bits, hashes, memo_key;
  Ids memo_val;

  static uint64_t mix(uint64_t x) {
    x ^= x >> 33; x *= 0xff51afd7ed558ccdULL;
    x ^= x >> 33; x *= 0xc4ceb9fe1a85ec53ULL;
    return x ^ (x >> 33);
  }

  void absorb(Ids& v) const {
    Ids keep;
    for (size_t i = 0; i < v.size(); ++i) {
      bool drop = false;
      if (op(v[i]) != EVENT) for (size_t j = 0; j < v.size() && !drop; ++j) {
        if (i == j || op(v[j]) == EVENT) continue;
        const uint64_t *a = events(v[i]), *b = events(v[j]);
        bool within = true;
        for (int w = 0; w < words && within; ++w) within = (b[w] & ~a[w]) == 0;
        if (!within) continue;
        drop = len[v[j]] < len[v[i]] &&
          std::includes(begin(v[i]), end(v[i]), begin(v[j]), end(v[j]));
      }
      if (!drop) keep.push_back(v[i]);
    }
    v.swap(keep);
  }

  int intern(Op o, const Ids& k) {
    uint64_t h = mix(o + 1);
    for (int x : k) h = mix(h ^ (uint64_t(x) + 0x9e3779b97f4a7c15ULL));
    size_t at = h & (table.size() - 1);
    for (; table[at] >= 0; at = (at + 1) & (table.size() - 1)) {
      const int n = table[at];
      if (hashes[n] == h && ops[n] == o && len[n] == static_cast<int>(k.size()) &&
          std::equal(k.begin(), k.end(), begin(n))) return n;
    }
    const int id = size();
    table[at] = id;
    ops.push_back(o);
    hashes.push_back(h);
    first.push_back(pool.size());
    len.push_back(static_cast<int>(k.size()));
    pool.insert(pool.end(), k.begin(), k.end());
    bits.resize(bits.size() + words, 0);
    uint64_t* b = bits.data() + static_cast<size_t>(id) * words;
    if (o == EVENT) b[k[0] / 64] |= uint64_t(1) << (k[0] % 64);
    else if (o != CONSTANT)
      for (int x : k) for (int w = 0; w < words; ++w) b[w] |= events(x)[w];
    if (ops.size() * 2 > table.size()) grow();
    return id;
  }

  void grow() {
    table.assign(table.size() * 2, -1);
    for (int n = 0; n < size(); ++n) {
      size_t at = hashes[n] & (table.size() - 1);
      while (table[at] >= 0) at = (at + 1) & (table.size() - 1);
      table[at] = n;
    }
    if (memo_key.size() < (size_t(1) << 22)) {
      memo_key.assign(table.size(), 0);
      memo_val.assign(table.size(), 0);
    }
  }
};

// Splits one formula. `slots` gives, for each of its events, the slot that
// holds the event's probability.
class Splitter {
 public:
  Splitter(Formula& F, const Ids& slots, Steps& steps, int& splits, double max_splits)
    : F(F), slots(slots), steps(steps), splits(splits), max_splits(max_splits) {}

  int solve(int n) {
    if (F.op(n) == CONSTANT) return steps.constant(n);
    if (F.op(n) == EVENT) return slots[*F.begin(n)];
    if (n < static_cast<int>(done.size()) && done[n] >= 0) return done[n];

    int res;
    const std::vector<Ids> groups = separate(n);
    if (groups.size() > 1) {
      Ids parts;
      for (const Ids& g : groups)
        parts.push_back(solve(g.size() == 1 ? g[0] : F.make(F.op(n), g)));
      res = steps.add(F.op(n), parts);
    } else {
      if (++splits > max_splits) throw TooManySplits();
      if (splits % 1024 == 0) Rcpp::checkUserInterrupt();
      const int e = pivot(n);
      const int hi = solve(F.assign(n, e, 1));
      const int lo = solve(F.assign(n, e, 0));
      res = hi == lo ? hi : steps.add(SPLIT, Ids{slots[e], hi, lo});
    }
    if (n >= static_cast<int>(done.size())) done.resize(F.size(), -1);
    done[n] = res;
    return res;
  }

 private:
  Formula& F;
  const Ids& slots;
  Steps& steps;
  int& splits;
  double max_splits;
  Ids done;

  // Inputs of `n` in groups that share no event with each other.
  std::vector<Ids> separate(int n) const {
    const int W = F.n_words();
    std::vector<Ids> groups;
    std::vector<std::vector<uint64_t>> seen;
    for (const int* k = F.begin(n); k != F.end(n); ++k) {
      Ids g(1, *k);
      std::vector<uint64_t> b(F.events(*k), F.events(*k) + W);
      size_t to = 0;
      for (size_t i = 0; i < groups.size(); ++i) {
        bool meet = false;
        if (F.op(*k) != EVENT)
          for (int w = 0; w < W && !meet; ++w) meet = (seen[i][w] & F.events(*k)[w]) != 0;
        if (meet) {
          g.insert(g.end(), groups[i].begin(), groups[i].end());
          for (int w = 0; w < W; ++w) b[w] |= seen[i][w];
        } else {
          if (to != i) { groups[to].swap(groups[i]); seen[to].swap(seen[i]); }
          ++to;
        }
      }
      groups.resize(to); seen.resize(to);
      groups.push_back(g); seen.push_back(b);
    }
    return groups;
  }

  // The first event, in reading order, that two inputs of `n` share. One fixed
  // order makes the halves of different splits meet in equal formulas.
  int pivot(int n) const {
    const int W = F.n_words();
    std::vector<uint64_t> once(W, 0), twice(W, 0);
    for (const int* k = F.begin(n); k != F.end(n); ++k)
      for (int w = 0; w < W; ++w) {
        twice[w] |= once[w] & F.events(*k)[w];
        once[w] |= F.events(*k)[w];
      }
    int w = 0;
    while (!twice[w]) ++w;
    return w * 64 + Formula::lowest(twice[w]);
  }
};

// A depth-first walk of the distinct nodes under `root`.
class Walk {
 public:
  Ids order;     // inputs before the gates that use them
  bool repeats;  // some node is used more than once
  Walk(const Formula& F, int root) : repeats(false), F(F), clock(0) {
    visit(root);
    for (int n : order) {
      Info& x = info[n];
      x.low = clock + 1;
      x.high = 0;
      if (F.op(n) == EVENT) continue;
      for (const int* k = F.begin(n); k != F.end(n); ++k) {
        const Info& y = info[*k];
        x.low = std::min(x.low, std::min(y.enter, y.low));
        x.high = std::max(x.high, std::max(y.last, y.high));
      }
    }
  }

  // Nothing under `n` is used outside it.
  bool closed(int n) {
    const Info& x = info[n];
    return x.low > x.enter && x.high < x.leave;
  }

  Op parent_op(int n) { return F.op(info[n].parents[0]); }

  // Sets of events that are inputs of exactly the same gates, all of one kind.
  std::vector<Ids> together() {
    std::vector<std::pair<Ids, int>> key;
    for (int n : order) {
      if (F.op(n) != EVENT) continue;
      Ids p = info[n].parents;
      std::sort(p.begin(), p.end());
      bool same = true;
      for (int x : p) same = same && F.op(x) == F.op(p[0]);
      if (same) key.push_back(std::make_pair(p, n));
    }
    std::sort(key.begin(), key.end());
    std::vector<Ids> out;
    for (size_t i = 0, j; i < key.size(); i = j) {
      Ids g;
      for (j = i; j < key.size() && key[j].first == key[i].first; ++j) g.push_back(key[j].second);
      if (g.size() > 1) out.push_back(g);
    }
    return out;
  }

 private:
  struct Info { int enter = 0, leave = 0, last = 0, low = 0, high = 0; Ids parents; };
  const Formula& F;
  std::unordered_map<int, Info> info;
  int clock;

  void visit(int n) {
    Info& x = info[n];
    x.last = ++clock;
    if (x.enter) { repeats = true; return; }
    x.enter = clock;
    if (F.op(n) != EVENT) for (const int* k = F.begin(n); k != F.end(n); ++k) {
      info[*k].parents.push_back(n);
      visit(*k);
    }
    x.leave = ++clock;
    order.push_back(n);
  }
};

class Solver {
 public:
  Steps steps;
  int splits;
  Solver(int n_events, double max_splits)
    : steps(n_events), splits(0), max_splits(max_splits) {}

  // Before splitting, replace by a single event (a) every gate whose inputs
  // are used nowhere else, solved on its own, and (b) every set of events that
  // always appear together. Repeat until nothing is left to replace.
  int solve(Formula& F, int root, const Ids& slots) {
    if (F.op(root) == CONSTANT) return steps.constant(root);
    if (F.op(root) == EVENT) return slots[*F.begin(root)];

    Walk walk(F, root);
    if (!walk.repeats) return Splitter(F, slots, steps, splits, max_splits).solve(root);

    std::unordered_map<int, int> to;  // node of F -> node of G
    std::unordered_map<int, bool> closed;
    std::vector<Ids> together;
    int n_events = 0;
    for (int n : walk.order) {
      if (F.op(n) == EVENT) ++n_events;
      else if (n != root && walk.closed(n)) closed[n] = true;
    }
    if (closed.empty()) together = walk.together();

    Formula G(n_events + static_cast<int>(closed.size() + together.size()));
    Ids new_slots;
    for (const Ids& t : together) {
      Ids s;
      for (int n : t) s.push_back(slots[*F.begin(n)]);
      const int one = G.event(static_cast<int>(new_slots.size()));
      new_slots.push_back(steps.add(walk.parent_op(t[0]), s));
      for (int n : t) to[n] = one;
    }
    const int top = copy(F, root, G, to, closed, slots, new_slots);
    if (!closed.empty() || !together.empty()) return solve(G, top, new_slots);
    return Splitter(G, new_slots, steps, splits, max_splits).solve(top);
  }

 private:
  double max_splits;

  // Copy `n` into G, numbering events in reading order.
  int copy(Formula& F, int n, Formula& G, std::unordered_map<int, int>& to,
           const std::unordered_map<int, bool>& closed, const Ids& slots, Ids& new_slots) {
    if (F.op(n) == CONSTANT) return n;
    auto hit = to.find(n);
    if (hit != to.end()) return hit->second;
    int res;
    if (F.op(n) == EVENT || closed.count(n)) {
      const int s = F.op(n) == EVENT ? slots[*F.begin(n)] : solve(F, n, slots);
      res = G.event(static_cast<int>(new_slots.size()));
      new_slots.push_back(s);
    } else {
      Ids k = F.kids(n);
      for (int& x : k) x = copy(F, x, G, to, closed, slots, new_slots);
      res = G.make(F.op(n), k);
    }
    to[n] = res;
    return res;
  }
};

// Reads an R expression made of `(`, `+`, `*` and event names.
class Reader {
 public:
  bool ok;
  Reader(Formula& F, Rcpp::CharacterVector names)
    : ok(true), F(F), plus(Rf_install("+")), times(Rf_install("*")), paren(Rf_install("(")) {
    for (int i = 0; i < names.size(); ++i)
      events.emplace(Rf_installTrChar(STRING_ELT(names, i)), i);
  }

  int read(SEXP e) {
    e = strip(e);
    if (TYPEOF(e) == SYMSXP) {
      auto it = events.find(e);
      return it == events.end() ? fail() : F.event(it->second);
    }
    if (!is_call(e, plus) && !is_call(e, times)) return fail();
    auto hit = seen.find(e);
    if (hit != seen.end()) return hit->second;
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
  SEXP plus, times, paren;
  std::unordered_map<SEXP, int> events, seen;

  int fail() { ok = false; return 0; }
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
                                Rcpp::NumericMatrix P, double max_splits) {
  const int n_events = events.size();
  Formula F(n_events);
  Reader reader(F, events);
  const int root = reader.read(formula);
  if (!reader.ok) return Rcpp::List::create(Rcpp::_["status"] = "not a formula");

  Solver solver(n_events, max_splits);
  Ids slots(n_events);
  for (int i = 0; i < n_events; ++i) slots[i] = i;
  int result;
  try {
    result = solver.solve(F, root, slots);
  } catch (TooManySplits&) {
    return Rcpp::List::create(Rcpp::_["status"] = "too many splits",
                              Rcpp::_["splits"] = solver.splits);
  }
  Rcpp::NumericVector out(P.nrow());
  solver.steps.run(P.begin(), P.nrow(), out.begin(), result);
  return Rcpp::List::create(Rcpp::_["status"] = "ok", Rcpp::_["prob"] = out,
                            Rcpp::_["splits"] = solver.splits);
}
