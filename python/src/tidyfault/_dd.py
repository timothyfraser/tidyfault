"""A binary decision diagram of a formulate() function, as a table of rows
(level, lo, hi) kept in plain Python lists and dictionaries (internal; mirrors
the table of the package's C++ code).

Ids 0 and 1 are the constants (false, true). Level v is the v-th basic event of
the walk order; ``lo`` is the row when the event works, ``hi`` when it fails.
Every row's branches have smaller ids than the row, so ascending ids visit the
inputs first. ``ite`` recurses once per level at most, so never deeper than the
number of basic events.
"""

from __future__ import annotations

import sys

import numpy as np

from .formulate import _children, _post

TERMINAL = sys.maxsize
MAX_CACHE = 1 << 22


class TooManyNodes(Exception):
    """The table passed ``max_rows`` rows."""


class NotAFormula(Exception):
    """The function holds something other than events, 0/1, + * not xor vote."""


class Table:
    def __init__(self, max_rows):
        self.max_rows = max_rows
        self.lev, self.lo, self.hi = [TERMINAL, TERMINAL], [0, 1], [0, 1]
        self.unique, self.cache = {}, {}

    def __len__(self):
        return len(self.lev)

    def mk(self, v, lo, hi):
        if lo == hi:
            return lo
        key = (v, lo, hi)
        hit = self.unique.get(key)
        if hit is not None:
            return hit
        if len(self.lev) >= self.max_rows:
            raise TooManyNodes()
        self.lev.append(v)
        self.lo.append(lo)
        self.hi.append(hi)
        self.unique[key] = len(self.lev) - 1
        return len(self.lev) - 1

    def event(self, v):
        return self.mk(v, 0, 1)

    def ite(self, f, g, h):
        """if f then g else h"""
        if f == 1:
            return g
        if f == 0:
            return h
        if g == f:
            g = 1
        if h == f:
            h = 0
        if g == h:
            return g
        if g == 1 and h == 0:
            return f
        key = (f, g, h)
        hit = self.cache.get(key)
        if hit is not None:
            return hit
        lev, lo, hi = self.lev, self.lo, self.hi
        v = min(lev[f], lev[g], lev[h])
        lf, lg, lh = lev[f] == v, lev[g] == v, lev[h] == v
        low = self.ite(lo[f] if lf else f, lo[g] if lg else g, lo[h] if lh else h)
        high = self.ite(hi[f] if lf else f, hi[g] if lg else g, hi[h] if lh else h)
        r = self.mk(v, low, high)
        if len(self.cache) >= MAX_CACHE:
            self.cache.clear()
        self.cache[key] = r
        return r

    def land(self, a, b):
        return self.ite(a, b, 0)

    def lor(self, a, b):
        return self.ite(a, 1, b)

    def lnot(self, a):
        return self.ite(a, 0, 1)

    def lxor(self, a, b):
        return self.ite(a, self.lnot(b), b)

    def at_least(self, k, ins):
        if k <= 0:
            return 1
        if k > len(ins):
            return 0
        at = [1] + [0] * k  # at[j]: at least j of the inputs seen so far
        for x in ins:
            for j in range(k, 0, -1):
                at[j] = self.ite(x, at[j - 1], at[j])
        return at[k]

    def live(self, roots):
        """Ids of the rows reachable from the roots, constants left out, ascending."""
        seen, stack = set(), list(roots)
        while stack:
            x = stack.pop()
            if x < 2 or x in seen:
                continue
            seen.add(x)
            stack.append(self.lo[x])
            stack.append(self.hi[x])
        return sorted(seen)

    def collect(self, roots):
        """Frees every row not reachable from the roots, renumbers the rest in
        order and returns the roots' new ids; clears the ite cache."""
        to = {0: 0, 1: 1}
        lev, lo, hi = [TERMINAL, TERMINAL], [0, 1], [0, 1]
        self.unique = {}
        for n in self.live(roots):
            to[n] = len(lev)
            lev.append(self.lev[n])
            lo.append(to[self.lo[n]])
            hi.append(to[self.hi[n]])
            self.unique[(lev[-1], lo[-1], hi[-1])] = to[n]
        self.lev, self.lo, self.hi = lev, lo, hi
        self.cache.clear()
        return [to[r] for r in roots]


def _dag(f, fargs):
    """The function as a graph of numbered nodes: ``("e", i)`` event i of
    ``fargs``, ``("c", v)``, ``("*" | "+" | "x" | "!", kids)`` and ``("k", kids, k)``.
    Each part of a compact function is one node, however many gates use it."""
    nodes, seen, index = [], {}, {a: i for i, a in enumerate(fargs)}
    part_roots, parts = set(), {}

    def add(node):
        i = seen.get(node)
        if i is None:
            i = seen[node] = len(nodes)
            nodes.append(node)
        return i

    def op(kind, kids):
        flat = []
        for k in kids:  # a chain of one operator is one gate; a shared part stays one node
            if nodes[k][0] == kind and k not in part_roots:
                flat.extend(nodes[k][1])
            else:
                flat.append(k)
        return add((kind, tuple(flat)))

    def convert(tree):
        val = {}
        for n in _post(tree):
            kind = n[0]
            if kind == "name":
                if n[1] in parts:
                    r = parts[n[1]]
                elif n[1] in index:
                    r = add(("e", index[n[1]]))
                else:
                    raise NotAFormula()
            elif kind == "num":
                if n[1] not in (0.0, 1.0):
                    raise NotAFormula()
                r = add(("c", int(n[1])))
            elif kind == "paren":
                r = val[id(n[1])]
            elif kind in ("+", "*"):
                r = op(kind, [val[id(n[1])], val[id(n[2])]])
            else:
                kids = [val[id(c)] for c in _children(n)]
                if n[1] == "not":
                    r = add(("!", (kids[0],)))
                elif n[1] == "xor":
                    r = add(("x", tuple(kids)))
                else:
                    r = add(("k", tuple(kids), n[2]))
            val[id(n)] = r
        return val[id(tree)]

    for k in range(len(f.parts), 0, -1):
        parts[f.parts[k - 1]] = convert(f._trees[k])
        part_roots.add(parts[f.parts[k - 1]])
    return nodes, convert(f._trees[0])


def _kids(node):
    return () if node[0] in ("e", "c") else node[1]


def _order(nodes, root):
    """Event levels by a depth-first walk that takes inputs with fewer events first."""
    bits = []
    for n in nodes:
        if n[0] == "e":
            bits.append(1 << n[1])
        elif n[0] == "c":
            bits.append(0)
        else:
            b = 0
            for k in n[1]:
                b |= bits[k]
            bits.append(b)
    size = [b.bit_count() for b in bits]
    level, seen, stack = {}, set(), [root]
    while stack:
        n = stack.pop()
        if n in seen:
            continue
        seen.add(n)
        if nodes[n][0] == "e":
            level.setdefault(nodes[n][1], len(level))
        elif nodes[n][0] != "c":
            stack.extend(k for k in reversed(sorted(nodes[n][1], key=size.__getitem__)) if k not in seen)
    return level


def build(f, fargs, max_nodes):
    """(table, root row, event index of each level) for a formulate() function.
    Raises NotAFormula or TooManyNodes."""
    nodes, root = _dag(f, fargs)
    level = _order(nodes, root)
    uses = {}
    stack, seen = [root], {root}
    while stack:
        for k in _kids(nodes[stack.pop()]):
            uses[k] = uses.get(k, 0) + 1
            if k not in seen:
                seen.add(k)
                stack.append(k)
    uses[root] = uses.get(root, 0) + 1

    max_rows = int(min(max_nodes, 2 ** 62)) if max_nodes >= 2 else 2
    table = Table(max_rows)
    memo, next_collect = {}, max_rows // 2
    todo = [(root, False)]
    while todo:
        n, ready = todo.pop()
        if n in memo:
            continue
        node = nodes[n]
        if node[0] == "c":
            memo[n] = node[1]
        elif node[0] == "e":
            memo[n] = table.event(level[node[1]])
        elif not ready:
            todo.append((n, True))
            todo.extend((k, False) for k in node[1] if k not in memo)
        else:
            ins = [memo[k] for k in node[1]]
            r = ins[0]
            if node[0] == "!":
                r = table.lnot(r)
            elif node[0] == "k":
                r = table.at_least(node[2], ins)
            else:
                for x in ins[1:]:
                    r = (table.land(r, x) if node[0] == "*" else
                         table.lor(r, x) if node[0] == "+" else table.lxor(r, x))
            memo[n] = r
            for k in node[1]:
                uses[k] -= 1
                if uses[k] == 0:
                    del memo[k]
            if len(table) >= next_collect:
                if len(table) * 2 >= max_rows:
                    keys = list(memo)
                    for key, new in zip(keys, table.collect([memo[k] for k in keys])):
                        memo[key] = new
                next_collect = len(table) + (max_rows - len(table)) // 2
    event_at = [None] * len(level)
    for e, lv in level.items():
        event_at[lv] = e
    return table, memo[root], event_at


def prob(table, root, event_at, P):
    """Probability per row of ``P`` (scenarios x events): each live row is
    ``p * hi + (1 - p) * lo`` of its event, taken level by level from the last."""
    if root < 2:
        return np.full(P.shape[0], float(root))
    ids = np.array(table.live([root]), dtype=np.int64)
    pos = np.zeros(len(table), dtype=np.int64)
    pos[1] = 1
    pos[ids] = np.arange(2, len(ids) + 2)
    lev = np.array(table.lev, dtype=np.int64)[ids]
    lo = pos[np.array(table.lo, dtype=np.int64)[ids]]
    hi = pos[np.array(table.hi, dtype=np.int64)[ids]]
    V = np.zeros((len(ids) + 2, P.shape[0]))
    V[1] = 1.0
    for lv in np.unique(lev)[::-1]:
        sel = np.nonzero(lev == lv)[0]
        p = P[:, event_at[lv]]
        V[sel + 2] = p * V[hi[sel]] + (1.0 - p) * V[lo[sel]]
    return V[pos[root]]


def prob_table(f, fargs, P, max_nodes):
    """Exact probability per row of ``P`` by the decision diagram, or None when
    ``f`` is not a formula of events, 0/1, +, *, not, xor and vote. Raises
    TooManyNodes past ``max_nodes`` rows."""
    limit = sys.getrecursionlimit()
    sys.setrecursionlimit(max(limit, 4 * len(fargs) + 1000))
    try:
        table, root, event_at = build(f, fargs, max_nodes)
    except NotAFormula:
        return None
    finally:
        sys.setrecursionlimit(limit)
    return prob(table, root, event_at, P)
