// dd.h
// Decision diagrams: a table of rows (level, lo, hi), header only.
//
// Usage:
//   tfdd::Table t(max_rows);           // binary decision diagram
//   int x = t.event(0), y = t.event(1); // levels are event positions, 0 first
//   int f = t.lor(t.land(x, y), t.lnot(x));
//   t.level(f), t.lo(f), t.hi(f);       // lo: the event works; hi: it fails
//   std::vector<int> ids = t.live({f}); // live rows, inputs first
// Ids 0 and 1 are the constants (false / empty family, true / family of the
// empty set); their level is tfdd::TERMINAL. Every other row's branches have
// smaller ids than the row, so ascending ids visit inputs first.
// Passing max_rows throws tfdd::TooManyNodes; the caller reports
// "too many nodes".
//
// Table t(max_rows, true) holds families of sets instead (zero-suppressed:
// a row whose hi branch is 0 is dropped). Only mk(), the accessors, live()
// and collect() apply to it; ite() and the logic are for the other kind.
// Set operations (minimal sets, without, counting) are written by the caller
// on top of mk(), level(), lo() and hi(), with caches of their own, which
// they must clear after collect().
#ifndef TIDYFAULT_DD_H
#define TIDYFAULT_DD_H

#include <Rcpp.h>
#include <algorithm>
#include <climits>
#include <cstdint>
#include <vector>

namespace tfdd {

const int TERMINAL = INT_MAX;

struct TooManyNodes {};

inline uint64_t mix(uint64_t x) {
  x ^= x >> 33;
  x *= 0xff51afd7ed558ccdULL;
  x ^= x >> 33;
  x *= 0xc4ceb9fe1a85ec53ULL;
  return x ^ (x >> 33);
}

inline uint64_t key3(int a, int b, int c) {
  return mix(mix((uint64_t)(uint32_t)a * 0x9e3779b97f4a7c15ULL ^
                 (uint64_t)(uint32_t)b) ^
             ((uint64_t)(uint32_t)c << 1));
}

class Table {
 public:
  explicit Table(size_t max_rows, bool zero_suppressed = false)
      : zs(zero_suppressed), max_rows(max_rows), ticks(0) {
    lev.assign(2, TERMINAL);
    lo_.push_back(0);
    lo_.push_back(1);
    hi_.push_back(0);
    hi_.push_back(1);
    slot.assign(1 << 12, -1);
    reset_cache(1 << 12);
  }

  size_t size() const { return lev.size(); }
  int level(int f) const { return lev[f]; }
  int lo(int f) const { return lo_[f]; }
  int hi(int f) const { return hi_[f]; }
  bool zero_suppressed() const { return zs; }

  // The row (level, lo, hi), made once.
  int mk(int v, int l, int h) {
    if (zs ? h == 0 : l == h) return l;
    tick();
    size_t at = key3(v, l, h) & (slot.size() - 1);
    for (; slot[at] >= 0; at = (at + 1) & (slot.size() - 1)) {
      const int n = slot[at];
      if (lev[n] == v && lo_[n] == l && hi_[n] == h) return n;
    }
    if (size() >= max_rows) throw TooManyNodes();
    const int id = (int)size();
    lev.push_back(v);
    lo_.push_back(l);
    hi_.push_back(h);
    slot[at] = id;
    if (size() * 2 > slot.size()) rehash(slot.size() * 2);
    if (size() > cf.size() && cf.size() < MAX_CACHE) reset_cache(cf.size() * 2);
    return id;
  }

  // The event at level v (in a set table: the family {{v}}).
  int event(int v) { return mk(v, 0, 1); }

  // if f then g else h
  int ite(int f, int g, int h) {
    if (f == 1) return g;
    if (f == 0) return h;
    if (g == f) g = 1;
    if (h == f) h = 0;
    if (g == h) return g;
    if (g == 1 && h == 0) return f;
    const size_t at = key3(f, g, h) & (cf.size() - 1);
    if (cf[at] == f && cg[at] == g && ch[at] == h) return cr[at];
    const int v = std::min(lev[f], std::min(lev[g], lev[h]));
    const int l = ite(lev[f] == v ? lo_[f] : f, lev[g] == v ? lo_[g] : g,
                      lev[h] == v ? lo_[h] : h);
    const int u = ite(lev[f] == v ? hi_[f] : f, lev[g] == v ? hi_[g] : g,
                      lev[h] == v ? hi_[h] : h);
    const int r = mk(v, l, u);
    // mk() may have replaced the cache
    const size_t at2 = key3(f, g, h) & (cf.size() - 1);
    cf[at2] = f;
    cg[at2] = g;
    ch[at2] = h;
    cr[at2] = r;
    return r;
  }
  int land(int a, int b) { return ite(a, b, 0); }
  int lor(int a, int b) { return ite(a, 1, b); }
  int lnot(int a) { return ite(a, 0, 1); }
  int lxor(int a, int b) { return ite(a, lnot(b), b); }

  // At least k of the inputs; at[j]: at least j of those seen so far.
  int at_least(int k, const std::vector<int>& in) {
    if (k <= 0) return 1;
    if (k > (int)in.size()) return 0;
    std::vector<int> at(k + 1, 0);
    at[0] = 1;
    for (size_t i = 0; i < in.size(); i++)
      for (int j = k; j >= 1; j--) at[j] = ite(in[i], at[j - 1], at[j]);
    return at[k];
  }

  // Rows reachable from the roots, constants left out, inputs first.
  std::vector<int> live(const std::vector<int>& roots) const {
    std::vector<char> seen;
    mark(roots, seen);
    std::vector<int> ids;
    for (size_t n = 2; n < seen.size(); n++)
      if (seen[n]) ids.push_back((int)n);
    return ids;
  }

  // Frees every row not reachable from the roots and renumbers the rest
  // (order kept, so inputs still come first); roots are rewritten in place.
  // Clears the ite cache. Returns the number of rows freed.
  size_t collect(std::vector<int>& roots) {
    std::vector<char> seen;
    mark(roots, seen);
    std::vector<int> to(size(), -1);
    to[0] = 0;
    to[1] = 1;
    size_t m = 2;
    for (size_t n = 2; n < size(); n++) {
      if ((n & 0xFFFFF) == 0) Rcpp::checkUserInterrupt();
      if (!seen[n]) continue;
      to[n] = (int)m;
      lev[m] = lev[n];
      lo_[m] = to[lo_[n]];
      hi_[m] = to[hi_[n]];
      m++;
    }
    const size_t freed = size() - m;
    lev.resize(m);
    lo_.resize(m);
    hi_.resize(m);
    for (size_t i = 0; i < roots.size(); i++) roots[i] = to[roots[i]];
    rehash(slot.size());
    reset_cache(cf.size());
    return freed;
  }

  // collect() when the table is at least half full.
  size_t collect_if_half_full(std::vector<int>& roots) {
    return size() * 2 >= max_rows ? collect(roots) : 0;
  }

 private:
  static const size_t MAX_CACHE = (size_t)1 << 22;
  bool zs;
  size_t max_rows;
  size_t ticks;
  std::vector<int> lev, lo_, hi_, slot;
  std::vector<int> cf, cg, ch, cr;

  // A user interrupt (Esc, a time limit) is checked every 65,536 calls of
  // mk() that may make a row; every ite() that misses its cache ends in one.
  void tick() {
    if ((++ticks & 0xFFFF) == 0) Rcpp::checkUserInterrupt();
  }

  void reset_cache(size_t n) {
    cf.assign(n, -1);
    cg.assign(n, -1);
    ch.assign(n, -1);
    cr.assign(n, -1);
  }

  void rehash(size_t n) {
    slot.assign(n, -1);
    for (size_t r = 2; r < size(); r++) {
      if ((r & 0xFFFFF) == 0) Rcpp::checkUserInterrupt();
      size_t at = key3(lev[r], lo_[r], hi_[r]) & (n - 1);
      while (slot[at] >= 0) at = (at + 1) & (n - 1);
      slot[at] = (int)r;
    }
  }

  void mark(const std::vector<int>& roots, std::vector<char>& seen) const {
    seen.assign(size(), 0);
    std::vector<int> st(roots.begin(), roots.end());
    for (size_t step = 1; !st.empty(); step++) {
      if ((step & 0xFFFFF) == 0) Rcpp::checkUserInterrupt();
      const int x = st.back();
      st.pop_back();
      if (x < 2 || seen[x]) continue;
      seen[x] = 1;
      st.push_back(lo_[x]);
      st.push_back(hi_[x]);
    }
  }
};

}  // namespace tfdd

#endif
