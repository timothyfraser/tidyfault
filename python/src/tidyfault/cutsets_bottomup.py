"""Minimal cut sets from the basic events up, for AND/OR gate tables from curate().
Pure Python, bit sets are ints. Each gate's minimal sets are found once from its
children's and freed after the gate's last parent; two families with no shared
event are crossed without absorption."""

from __future__ import annotations

from . import _dd
from ._options import options
from .formulate import r_sort
from .mocus import _gate_table


def _minimal(sets):
    """Drop duplicates and supersets. Fewest events first; a candidate is tested only
    against kept sets whose lowest event it holds."""
    ordered = sorted(set(sets), key=int.bit_count)
    holders, kept = {}, []
    pending, size = [], -1
    for m in ordered:
        n = m.bit_count()
        if n != size:  # sets of equal size cannot absorb each other
            for k in pending:
                holders.setdefault(k & -k, []).append(k)
            pending, size = [], n
        t, absorbed = m, False
        while t and not absorbed:
            low = t & -t
            t ^= low
            for k in holders.get(low, ()):
                if k & ~m == 0:
                    absorbed = True
                    break
        if not absorbed:
            kept.append(m)
            pending.append(m)
    return kept


def _cap(sets, max_order):
    return sets if not max_order else [s for s in sets if s.bit_count() <= max_order]


class TooManySets(ValueError):
    """More candidate (or minimal) cut sets than the limit."""


class TooManyNodes(ValueError):
    """The decision diagram passed ``options["max_nodes"]`` rows."""


def _too_many(name, limit):
    return TooManySets(f"Gate {name} produced more than {limit:,.0f} candidate cut sets. "
                      "Use `max_order` to keep only cut sets up to a given size.")


def _both(x, y, max_order, limit, name):
    if len(x[0]) * len(y[0]) > limit:
        raise _too_many(name, limit)
    out = _cap([a | b for a in x[0] for b in y[0]], max_order)
    support = x[1] | y[1]
    # no shared event: every union is already minimal
    return (out if not (x[1] & y[1]) else _minimal(out)), support


def _any(fams, limit, name):
    out, support, shared = [], 0, False
    for sets, sup in fams:
        shared = shared or bool(support & sup)
        out.extend(sets)
        support |= sup
        if len(out) > limit:
            raise _too_many(name, limit)
    return (_minimal(out) if shared else list(dict.fromkeys(out))), support


def _reachable_order(table, start):
    """Gates reachable from `start`, children first (iterative depth first)."""
    order, state, stack, nxt = [], {}, [start], {}
    while stack:
        g = stack[-1]
        typ, kids = table[g]
        if g not in state:
            if typ not in ("and", "or"):
                raise ValueError('concentrate(method = "bottomup") reads AND and OR gates only; '
                                 f"found type `{typ}`.")
            if not kids:
                raise ValueError(f"These gates have no children: `{g}`. "
                                 "Build the gate table with curate().")
            state[g] = 1
        i = nxt.get(g, 0)
        while i < len(kids) and (kids[i] not in table or state.get(kids[i]) == 2):
            i += 1
        nxt[g] = i
        if i == len(kids):
            state[g] = 2
            order.append(g)
            stack.pop()
        elif state.get(kids[i]) == 1:
            raise ValueError("These gates contain each other in a loop: "
                             + ", ".join(f"`{x}`" for x in stack[stack.index(kids[i]):]) + ".")
        else:
            stack.append(kids[i])
    return order


def cutsets_bottomup(data, max_order=None, max_sets=None):
    """Minimal cut sets as strings like ``"A*B"``, ordered fewest events first, then by
    the events' sorted positions: the same list as R's ``concentrate()``."""
    table, start = _gate_table(data)
    limit = options["max_sets"] if max_sets is None else max_sets
    order = _reachable_order(table, start)

    events = r_sort(list({c for g in order for c in table[g][1] if c not in table}))
    bit = {e: 1 << i for i, e in enumerate(events)}
    uses = dict.fromkeys(order, 0)
    for g in order:
        for c in dict.fromkeys(table[g][1]):
            if c in uses:
                uses[c] += 1

    fam = {}
    for g in order:
        typ, kids = table[g]
        kids = list(dict.fromkeys(kids))
        ins = [fam[c] if c in table else ([bit[c]], bit[c]) for c in kids]
        if typ == "or":
            fam[g] = _any(ins, limit, g)
        else:
            ins.sort(key=lambda f: len(f[0]))  # start from the smallest child
            f = ins[0]
            for nxt in ins[1:]:
                f = _both(f, nxt, max_order, limit, g)
            fam[g] = (_cap(f[0], max_order), f[1])
        for c in kids:
            if c in uses:
                uses[c] -= 1
                if uses[c] == 0:
                    del fam[c]  # free a gate's sets after its last parent

    top = _cap(fam[order[-1]][0], max_order)
    pos = {e: i for i, e in enumerate(events)}
    names = [[e for e in events if m & bit[e]] for m in top]
    names.sort(key=lambda s: (len(s), [pos[e] for e in s]))
    return ["*".join(s) for s in names]


def cutsets_dd(data, max_order=None, count_only=False):
    """Minimal cut sets from a decision diagram of the tree (AND/OR gates only):
    the list of ``cutsets_bottomup()``, in the same order. With ``count_only``, a
    DataFrame of the sizes present (``order``) and how many sets there are of
    each (``n``)."""
    import sys

    import numpy as np
    import pandas as pd

    table, start = _gate_table(data)
    order = _reachable_order(table, start)
    kids = {g: list(dict.fromkeys(table[g][1])) for g in order}
    events = r_sort(list({c for g in order for c in kids[g] if c not in table}))
    max_sets, max_nodes = options["max_sets"], options["max_nodes"]
    limit = sys.getrecursionlimit()
    sys.setrecursionlimit(max(limit, 4 * len(events) + 1000))
    try:
        Z, top, event_at = _dd.cutset_sets(table, order, kids, max_nodes)
        counts, least = _dd.count_by_size(Z, top, max_order or len(events))
        total = float(counts.sum())
        if count_only:
            sizes = np.nonzero(counts > 0)[0]
            return pd.DataFrame({"order": sizes.astype("int64"), "n": counts[sizes].astype("float64")})
        if total > max_sets:
            raise TooManySets(f"This tree has {total:,.0f} minimal cut sets, more than can be listed "
                              f"(limit {max_sets:,.0f}). Use `max_order` to list the small ones, "
                              "or `count_cutsets()` to count them by size.")
        sets = _dd.list_sets(Z, top, least, max_order or len(events))
    except _dd.TooManyNodes:
        raise TooManyNodes(f"The decision diagram of this tree passed {int(max_nodes):,} rows. "
                           "Raise the limit with tidyfault._options.options['max_nodes'] = ....") from None
    finally:
        sys.setrecursionlimit(limit)
    pos = {e: i for i, e in enumerate(events)}
    named = [sorted((event_at[v] for v in s), key=pos.__getitem__) for s in sets]
    named.sort(key=lambda s: (len(s), [pos[e] for e in s]))
    return ["*".join(s) for s in named]
