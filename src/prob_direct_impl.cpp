// Exact top-event probability from the Boolean formula itself (see
// R/quantify_prob_direct.R for the method in words).
//
// Three steps:
//  1. The formula is read into a table of nodes. Equal sub-formulas are stored
//     once, so each has one integer id and "was this solved before" is an
//     array lookup.
//  2. The formula is solved symbolically. Inputs that share no event are
//     solved apart; inputs that do are split on a shared event, whatever the
//     operator. The result is a list of arithmetic steps, not a number.
//  3. The steps are run on the probability columns, a block of rows at a time.
//
// To add a node type: give it an Op, recognise it in Reader::read(), simplify
// it in Formula::make(), and give the arithmetic for independent inputs in
// Steps::run().

#include <Rcpp.h>
#include <algorithm>
#include <climits>
#include <cmath>
#include <cstdint>
#include <unordered_map>
#include <utility>
#include <vector>

#include "dd.h"

namespace {

typedef std::vector<int> Ids;

enum Op : unsigned char { CONSTANT, EVENT, AND, OR, SPLIT, NOT, XOR, VOTE };

struct TooManySplits {};

// Arithmetic steps. Slots 0..n_events-1 are the probability columns, the next
// two hold 0 and 1, and every step writes the slot after the last one. The
// first argument of a VOTE step is not a slot but the number of failures needed.
class Steps {
 public:
  explicit Steps(int n_events) : n_events(n_events), n_slots(n_events + 2) {}

  int constant(int value) const { return n_events + value; }

  int add(Op op, const Ids& args) {
    if (args.size() == 1 && op != NOT) return args[0];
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
    std::vector<double> exactly;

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
        if (ops[s] == VOTE) {
          // exactly[j]: j of the inputs so far failed, for j below the number
          // needed; w: that number was reached. Sums of positive terms only.
          const int need = pool[first[s]];
          exactly.assign(static_cast<size_t>(need) * m, 0.0);
          std::fill(exactly.begin(), exactly.begin() + m, 1.0);
          std::fill(w, w + m, 0.0);
          for (size_t i = first[s] + 1; i < end; ++i) {
            const double* b = column(pool[i]);
            double* x = exactly.data() + static_cast<size_t>(need - 1) * m;
            for (int r = 0; r < m; ++r) w[r] += x[r] * b[r];
            for (int j = need - 1; j > 0; --j, x -= m)
              for (int r = 0; r < m; ++r) x[r] = x[r] * (1.0 - b[r]) + x[r - m] * b[r];
            for (int r = 0; r < m; ++r) x[r] *= 1.0 - b[r];
          }
          continue;
        }
        const double* a = column(pool[first[s]]);
        if (ops[s] == NOT) {
          for (int r = 0; r < m; ++r) w[r] = 1.0 - a[r];
          continue;
        }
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
        } else if (ops[s] == XOR) {
          std::copy(a, a + m, w);
          for (size_t j = first[s] + 1; j < end; ++j) {
            const double* b = column(pool[j]);
            for (int r = 0; r < m; ++r) w[r] = w[r] * (1.0 - b[r]) + (1.0 - w[r]) * b[r];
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
  int need(int n) const { return needs[n]; }  // failures a VOTE node needs
  int n_words() const { return words; }

  // A node, simplified. `need` is the number of failures of a VOTE node.
  int make(Op o, const Ids& in, int need = 0) {
    if (o == NOT) return negate(in[0]);
    if (o == XOR) return make_xor(in);
    if (o == VOTE) return make_vote(in, need);
    return make_and_or(o, in);
  }

  // NOT: constants fold and two in a row cancel.
  int negate(int n) {
    if (op(n) == CONSTANT) return 1 - n;
    if (op(n) == NOT) return *begin(n);
    return intern(NOT, Ids(1, n));
  }

  // XOR, true when an odd number of inputs are: XOR inputs merge, an input met
  // twice cancels, and a constant 1 or a NOT moves outside as one NOT.
  int make_xor(const Ids& in) {
    bool flip = false;
    Ids all, out;
    for (int k : in) {
      if (op(k) == NOT) { flip = !flip; k = *begin(k); }
      if (op(k) == CONSTANT) flip = flip != (k == 1);
      else if (op(k) == XOR) all.insert(all.end(), begin(k), end(k));
      else all.push_back(k);
    }
    std::sort(all.begin(), all.end());
    for (int k : all)
      if (!out.empty() && out.back() == k) out.pop_back(); else out.push_back(k);
    const int res = out.empty() ? 0 : out.size() == 1 ? out[0] : intern(XOR, out);
    return flip ? negate(res) : res;
  }

  // VOTE: constants fold, and "one of" is OR and "all of" is AND. An input given
  // twice counts twice, so repeats stay.
  int make_vote(const Ids& in, int need) {
    Ids out;
    for (int k : in) if (k == 1) --need; else if (k != 0) out.push_back(k);
    if (need <= 0) return 1;
    if (need > static_cast<int>(out.size())) return 0;
    if (need == 1) return make_and_or(OR, out);
    if (need == static_cast<int>(out.size())) return make_and_or(AND, out);
    std::sort(out.begin(), out.end());
    return intern(VOTE, out, need);
  }

  // AND or OR: constants fold, same-operator inputs merge, repeats drop, an
  // event or its negation that is itself an input is fixed inside the other
  // inputs (a + f is a + f without a; a * f is a * f with a), an input next to
  // its own negation decides the gate, and an input that another one covers
  // drops (a*b + a*b*c is a*b). None of these needs the inputs to be monotone.
  int make_and_or(Op o, Ids in) {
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
      std::vector<uint64_t> lone(words, 0), lone_not;
      bool any = false, changed = false;
      for (int k : out) {
        const bool negated = op(k) == NOT;
        if (negated && std::binary_search(out.begin(), out.end(), *begin(k))) return 1 - neutral;
        if (op(k) != EVENT && !not_event(k)) continue;
        if (negated && lone_not.empty()) lone_not.assign(words, 0);
        const int e = negated ? *begin(*begin(k)) : *begin(k);
        (negated ? lone_not : lone)[e / 64] |= uint64_t(1) << (e % 64);
        any = true;
      }
      if (any) for (int& k : out) {
        if (op(k) == EVENT || not_event(k)) continue;
        for (int w = 0; w < words; ++w) {
          uint64_t both;
          while ((both = events(k)[w] & lone[w]) != 0) {
            k = assign(k, w * 64 + lowest(both), neutral);
            changed = true;
          }
          if (!lone_not.empty()) while ((both = events(k)[w] & lone_not[w]) != 0) {
            k = assign(k, w * 64 + lowest(both), 1 - neutral);
            changed = true;
          }
        }
      }
      if (!changed) break;
      in.swap(out);
    }
    if (out.size() > 1 && out.size() <= 64) absorb(out, o == AND ? OR : AND);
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
    const int res = make(op(n), k, need(n));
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
  Ids len, needs, pool, table;
  std::vector<uint64_t> bits, hashes, memo_key;
  Ids memo_val;

  static uint64_t mix(uint64_t x) {
    x ^= x >> 33; x *= 0xff51afd7ed558ccdULL;
    x ^= x >> 33; x *= 0xc4ceb9fe1a85ec53ULL;
    return x ^ (x >> 33);
  }

  bool not_event(int n) const { return op(n) == NOT && op(*begin(n)) == EVENT; }

  // `inner` is the operator of the inputs that can cover each other.
  void absorb(Ids& v, Op inner) const {
    Ids keep;
    for (size_t i = 0; i < v.size(); ++i) {
      bool drop = false;
      if (op(v[i]) == inner) for (size_t j = 0; j < v.size() && !drop; ++j) {
        if (i == j || op(v[j]) != inner) continue;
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

  int intern(Op o, const Ids& k, int need = 0) {
    uint64_t h = mix(o + 1 + (uint64_t(need) << 8));
    for (int x : k) h = mix(h ^ (uint64_t(x) + 0x9e3779b97f4a7c15ULL));
    size_t at = h & (table.size() - 1);
    for (; table[at] >= 0; at = (at + 1) & (table.size() - 1)) {
      const int n = table[at];
      if (hashes[n] == h && ops[n] == o && needs[n] == need &&
          len[n] == static_cast<int>(k.size()) &&
          std::equal(k.begin(), k.end(), begin(n))) return n;
    }
    const int id = size();
    table[at] = id;
    ops.push_back(o);
    needs.push_back(need);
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
    const Op o = F.op(n);
    const std::vector<Ids> groups = separate(n);
    if (o == NOT) {
      res = steps.add(NOT, Ids(1, solve(*F.begin(n))));
    } else if (o == VOTE && groups.size() == F.kids(n).size()) {
      Ids parts(1, F.need(n));
      for (const Ids& g : groups) parts.push_back(solve(g[0]));
      res = steps.add(VOTE, parts);
    } else if (o != VOTE && groups.size() > 1) {
      Ids parts;
      for (const Ids& g : groups)
        parts.push_back(solve(g.size() == 1 ? g[0] : F.make(o, g)));
      res = steps.add(o, parts);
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

  // Inputs of `n` in groups that share no event with each other. An event that
  // is an input of an AND or OR is in no other input (see make_and_or()).
  std::vector<Ids> separate(int n) const {
    const int W = F.n_words();
    const bool and_or = F.op(n) == AND || F.op(n) == OR;
    std::vector<Ids> groups;
    std::vector<std::vector<uint64_t>> seen;
    for (const int* k = F.begin(n); k != F.end(n); ++k) {
      Ids g(1, *k);
      std::vector<uint64_t> b(F.events(*k), F.events(*k) + W);
      size_t to = 0;
      for (size_t i = 0; i < groups.size(); ++i) {
        bool meet = false;
        if (!and_or || F.op(*k) != EVENT)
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

// Solves one formula through its binary decision diagram: each row of the
// diagram becomes one SPLIT step on its event. Events are ordered by a
// depth-first walk that takes the inputs with fewer events first.
class TableSolver {
 public:
  TableSolver(Formula& F, const Ids& slots, Steps& steps, double max_nodes, int& nodes)
    : F(F), slots(slots), steps(steps), nodes(nodes),
      max_rows(max_nodes >= INT_MAX ? INT_MAX : max_nodes < 2 ? 2 : static_cast<size_t>(max_nodes)) {}

  int solve(int root) {
    order(root);
    tfdd::Table T(max_rows);
    const int top = build(T, root);
    const Ids ids = T.live(Ids(1, top));
    nodes += static_cast<int>(ids.size());
    Ids slot(T.size(), -1);
    slot[0] = steps.constant(0);
    slot[1] = steps.constant(1);
    for (int id : ids)
      slot[id] = steps.add(SPLIT, Ids{slots[event_at[T.level(id)]], slot[T.hi(id)], slot[T.lo(id)]});
    return slot[top];
  }

 private:
  Formula& F;
  const Ids& slots;
  Steps& steps;
  int& nodes;
  size_t max_rows;
  Ids level_of, event_at, count;

  int n_below(int n) {
    if (count[n] < 0) {
      int c = 0;
      for (int w = 0; w < F.n_words(); ++w) c += __builtin_popcountll(F.events(n)[w]);
      count[n] = c;
    }
    return count[n];
  }

  void order(int root) {
    level_of.assign(slots.size(), -1);
    event_at.clear();
    count.assign(F.size(), -1);
    std::vector<char> seen(F.size(), 0);
    Ids stack(1, root);
    while (!stack.empty()) {
      const int n = stack.back();
      stack.pop_back();
      if (seen[n]) continue;
      seen[n] = 1;
      if (F.op(n) == CONSTANT) continue;
      if (F.op(n) == EVENT) {
        const int e = *F.begin(n);
        if (level_of[e] < 0) { level_of[e] = static_cast<int>(event_at.size()); event_at.push_back(e); }
        continue;
      }
      Ids k = F.kids(n);
      std::stable_sort(k.begin(), k.end(), [&](int a, int b) { return n_below(a) < n_below(b); });
      for (auto it = k.rbegin(); it != k.rend(); ++it) if (!seen[*it]) stack.push_back(*it);
    }
  }

  int build(tfdd::Table& T, int root) {
    Ids memo(F.size(), -1), uses = count_uses(root);
    size_t next_collect = max_rows / 2;
    std::vector<std::pair<int, bool> > stack(1, std::make_pair(root, false));
    while (!stack.empty()) {
      const int n = stack.back().first;
      const bool ready = stack.back().second;
      stack.pop_back();
      if (memo[n] >= 0) continue;
      const Op o = F.op(n);
      if (o == CONSTANT) { memo[n] = n; continue; }
      if (o == EVENT) { memo[n] = T.event(level_of[*F.begin(n)]); continue; }
      if (!ready) {
        stack.push_back(std::make_pair(n, true));
        for (const int* k = F.begin(n); k != F.end(n); ++k)
          if (memo[*k] < 0) stack.push_back(std::make_pair(*k, false));
        continue;
      }
      Ids in;
      for (const int* k = F.begin(n); k != F.end(n); ++k) in.push_back(memo[*k]);
      int r = in[0];
      if (o == NOT) r = T.lnot(r);
      else if (o == VOTE) r = T.at_least(F.need(n), in);
      else for (size_t i = 1; i < in.size(); ++i)
        r = o == AND ? T.land(r, in[i]) : o == OR ? T.lor(r, in[i]) : T.lxor(r, in[i]);
      memo[n] = r;
      for (const int* k = F.begin(n); k != F.end(n); ++k)
        if (--uses[*k] == 0) memo[*k] = -1;
      if (T.size() >= next_collect) {
        Ids keep, roots;
        for (int m = 0; m < F.size(); ++m)
          if (memo[m] >= 0) { keep.push_back(m); roots.push_back(memo[m]); }
        T.collect_if_half_full(roots);
        for (size_t i = 0; i < keep.size(); ++i) memo[keep[i]] = roots[i];
        // Collect again only once the table has grown halfway to the limit.
        next_collect = T.size() + (max_rows - T.size()) / 2;
      }
    }
    return memo[root];
  }

  // How many gates use each node under root; the root itself counts once more.
  Ids count_uses(int root) {
    Ids uses(F.size(), 0);
    std::vector<char> seen(F.size(), 0);
    Ids stack(1, root);
    seen[root] = 1;
    while (!stack.empty()) {
      const int n = stack.back();
      stack.pop_back();
      if (F.op(n) == CONSTANT || F.op(n) == EVENT) continue;
      for (const int* k = F.begin(n); k != F.end(n); ++k) {
        ++uses[*k];
        if (!seen[*k]) { seen[*k] = 1; stack.push_back(*k); }
      }
    }
    ++uses[root];
    return uses;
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

  // Sets of events that are inputs of exactly the same gates, all AND or all OR.
  std::vector<Ids> together() {
    std::vector<std::pair<Ids, int>> key;
    for (int n : order) {
      if (F.op(n) != EVENT) continue;
      Ids p = info[n].parents;
      std::sort(p.begin(), p.end());
      bool same = F.op(p[0]) == AND || F.op(p[0]) == OR;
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
  int nodes;
  Solver(int n_events, double max_splits, bool table = false, double max_nodes = 2e7)
    : steps(n_events), splits(0), nodes(0), max_splits(max_splits), table(table),
      max_nodes(max_nodes) {}

  // Before splitting, replace by a single event (a) every gate whose inputs
  // are used nowhere else, solved on its own, and (b) every set of events that
  // always appear together. Repeat until nothing is left to replace.
  int solve(Formula& F, int root, const Ids& slots) {
    if (F.op(root) == CONSTANT) return steps.constant(root);
    if (F.op(root) == EVENT) return slots[*F.begin(root)];

    Walk walk(F, root);
    if (!walk.repeats) return engine(F, slots, root);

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
    return engine(G, new_slots, top);
  }

 private:
  double max_splits;
  bool table;
  double max_nodes;

  int engine(Formula& F, const Ids& slots, int root) {
    if (table) return TableSolver(F, slots, steps, max_nodes, nodes).solve(root);
    return Splitter(F, slots, steps, splits, max_splits).solve(root);
  }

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
      res = G.make(F.op(n), k, F.need(n));
    }
    to[n] = res;
    return res;
  }
};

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
  const int n_events = events.size();
  Formula F(n_events);
  Reader reader(F, events);
  const int root = reader.read(formula);
  if (!reader.ok) return Rcpp::List::create(Rcpp::_["status"] = "not a formula");

  Solver solver(n_events, max_splits, engine == "table", max_nodes);
  Ids slots(n_events);
  for (int i = 0; i < n_events; ++i) slots[i] = i;
  int result;
  try {
    result = solver.solve(F, root, slots);
  } catch (TooManySplits&) {
    return Rcpp::List::create(Rcpp::_["status"] = "too many splits",
                              Rcpp::_["splits"] = solver.splits);
  } catch (tfdd::TooManyNodes&) {
    return Rcpp::List::create(Rcpp::_["status"] = "too many nodes",
                              Rcpp::_["nodes"] = solver.nodes);
  }
  Rcpp::NumericVector out(P.nrow());
  solver.steps.run(P.begin(), P.nrow(), out.begin(), result);
  return Rcpp::List::create(Rcpp::_["status"] = "ok", Rcpp::_["prob"] = out,
                            Rcpp::_["splits"] = solver.splits,
                            Rcpp::_["nodes"] = solver.nodes);
}
