"""Exact top-event probability from the tree's own formula, without a truth
table (internal; mirrors R's quantify_prob_direct()).

An AND gate multiplies its inputs' probabilities and an OR gate is one minus the
product of their complements. When a basic event feeds several inputs of one
gate, the formula is split on it (pivotal decomposition):
``P = p * P(event failed) + (1 - p) * P(event working)``, each half simplified
first. All arithmetic is numpy column arithmetic, one array entry per scenario.

Nodes are tuples: ``("v", i)`` a basic event (column ``i``), ``("c", v)`` the
constant 0 or 1, ``("*" | "+", kids)`` with same-operator chains flattened,
``("!", (kid,))`` NOT, ``("x", (a, b))`` XOR and ``("k", kids, k)`` at least
``k`` of the inputs. Constants fold as each node is built.
"""

from __future__ import annotations

from collections import Counter

import numpy as np

from . import _dd, _engine
from ._options import options
from .formulate import Formula

class TooManySplits(Exception):
    """More splits were needed than the cap allows."""


def _node(op, kids):
    absorbing = 0.0 if op == "*" else 1.0
    out = []
    for kid in kids:
        if kid[0] == "c":
            if kid[1] == absorbing:
                return ("c", absorbing)
            continue
        if kid[0] == op:
            out.extend(kid[1])
        else:
            out.append(kid)
    if not out:
        return ("c", 1.0 - absorbing)
    if len(out) == 1:
        return out[0]
    return (op, tuple(out))


def _not(kid):
    if kid[0] == "c":
        return ("c", 1.0 - kid[1])
    if kid[0] == "!":
        return kid[1][0]
    return ("!", (kid,))


def _xor(a, b):
    if a[0] == "c":
        return b if a[1] == 0.0 else _not(b)
    if b[0] == "c":
        return a if b[1] == 0.0 else _not(a)
    return ("x", (a, b))


def _vote(k, kids):
    out = []
    for kid in kids:
        if kid[0] == "c":
            k -= int(kid[1])
        else:
            out.append(kid)
    if k <= 0:
        return ("c", 1.0)
    if k > len(out):
        return ("c", 0.0)
    if k == 1:
        return _node("+", out)
    if k == len(out):
        return _node("*", out)
    return ("k", tuple(out), k)


def _rebuild(node, kids):
    k = node[0]
    if k == "!":
        return _not(kids[0])
    if k == "x":
        return _xor(kids[0], kids[1])
    if k == "k":
        return _vote(node[2], kids)
    return _node(k, kids)


def _parse(t, index):
    """Formula parse tree -> node, or None if it holds something unexpected."""
    kind = t[0]
    if kind == "name":
        i = index.get(t[1])
        return None if i is None else ("v", i)
    if kind == "num":
        return ("c", t[1]) if t[1] in (0.0, 1.0) else None
    if kind == "paren":
        return _parse(t[1], index)
    if kind == "call":
        if t[1] == "vote":
            kids = [_parse(x, index) for x in t[3]]
            return None if None in kids or not isinstance(t[2], int) else _vote(t[2], kids)
        kids = [_parse(x, index) for x in t[2]]
        if None in kids:
            return None
        if t[1] == "not" and len(kids) == 1:
            return _not(kids[0])
        if t[1] == "xor" and len(kids) == 2:
            return _xor(*kids)
        return None
    if kind not in ("+", "*"):
        return None
    parts, cur = [], t
    while True:  # walk the left spine of a chain without one frame per link
        while cur[0] == "paren":
            cur = cur[1]
        if cur[0] == kind:
            parts.append(cur[2])
            cur = cur[1]
        else:
            break
    parts.append(cur)
    kids = []
    for part in reversed(parts):
        kid = _parse(part, index)
        if kid is None:
            return None
        kids.append(kid)
    return _node(kind, kids)


def _vars(node, acc):
    k = node[0]
    if k == "v":
        acc.append(node[1])
    elif k != "c":
        for kid in node[1]:
            _vars(kid, acc)
    return acc


def _assign(node, i, val):
    k = node[0]
    if k == "v":
        return ("c", val) if node[1] == i else node
    if k == "c":
        return node
    return _rebuild(node, [_assign(kid, i, val) for kid in node[1]])


def _combine(node, vals):
    op = node[0]
    if op == "*":
        out = vals[0]
        for v in vals[1:]:
            out = out * v
        return out
    if op == "+":  # w + b(1 - w) keeps the precision of tiny probabilities
        out = vals[0]
        for v in vals[1:]:
            out = out + v * (1.0 - out)
        return out
    if op == "!":
        return 1.0 - vals[0]
    if op == "x":
        return vals[0] * (1.0 - vals[1]) + (1.0 - vals[0]) * vals[1]
    k = node[2]  # at least k of the inputs: a running table, entry j = j so far
    table = [np.ones_like(vals[0])] + [np.zeros_like(vals[0]) for _ in range(k)]
    for p in vals:
        table[k] = table[k] + table[k - 1] * p
        for j in range(k - 1, 0, -1):
            table[j] = table[j] * (1.0 - p) + table[j - 1] * p
        table[0] = table[0] * (1.0 - p)
    return table[k]


def _eval(node, P):
    k = node[0]
    if k == "v":
        return P[:, node[1]]
    if k == "c":
        return np.full(P.shape[0], node[1])
    return _combine(node, [_eval(kid, P) for kid in node[1]])


def _prob(node, P, state):
    if node[0] == "c":
        return np.full(P.shape[0], node[1])
    vs = _vars(node, [])
    if len(set(vs)) == len(vs):
        return _eval(node, P)
    hit = state["cache"].get(node)
    if hit is not None:
        return hit
    shared = Counter()
    for kid in node[1]:
        shared.update(set(_vars(kid, [])))
    shared = {i: n for i, n in shared.items() if n > 1}
    if not shared:
        out = _combine(node, [_prob(kid, P, state) for kid in node[1]])
    else:
        total = Counter(vs)
        i = min(shared, key=lambda e: (-shared[e], -total[e], e))
        state["splits"] += 1
        if state["splits"] > state["max_splits"]:
            raise TooManySplits()
        p = P[:, i]
        hi = _prob(_assign(node, i, 1.0), P, state)
        lo = _prob(_assign(node, i, 0.0), P, state)
        out = p * hi + (1.0 - p) * lo
    state["cache"][node] = out
    return out


TooManyNodes = _dd.TooManyNodes


def _prob_direct_py(f, fargs, P, max_splits=None, engine="split", max_nodes=None):
    """The pure-Python engine of ``prob_direct``. Probability per row of ``P`` (scenarios x events, columns in ``fargs``
    order), or None when ``f`` is not a formulate() formula. With ``engine="split"``
    (default) the formula is split on repeated events and TooManySplits is raised
    past ``max_splits`` (default ``options["max_splits"]``); a compact function gives None. With
    ``engine="table"`` a binary decision diagram is built, for compact functions
    too, and TooManyNodes is raised past ``max_nodes`` rows (default
    ``options["max_nodes"]``)."""
    if engine not in ("split", "table"):
        raise ValueError('engine must be "split" or "table".')
    if not isinstance(f, Formula):
        return None
    P = np.asarray(P, dtype=float)
    if engine == "table":
        with np.errstate(invalid="ignore"):
            out = _dd.prob_table(f, list(fargs), P, options["max_nodes"] if max_nodes is None else max_nodes)
        if out is None:
            return None
        out = np.array(out, dtype=float)
    else:
        if f.parts:
            return None  # a compact function goes to the truth table
        tree = _parse(f._tree, {a: i for i, a in enumerate(fargs)})
        if tree is None:
            return None
        state = {"splits": 0, "max_splits": options["max_splits"] if max_splits is None else max_splits, "cache": {}}
        with np.errstate(invalid="ignore"):
            out = np.array(_prob(tree, P, state), dtype=float)
    out[np.isnan(P).any(axis=1)] = np.nan
    return out


def prob_direct(f, fargs, P, max_splits=None, engine="split", max_nodes=None):
    """Probability per row of ``P`` (scenarios x events, columns in ``fargs``
    order), or None when ``f`` is not a formulate() formula. With ``engine="split"``
    (default) the formula is split on repeated events and TooManySplits is raised
    past ``max_splits`` (default ``options["max_splits"]``). With
    ``engine="table"`` a binary decision diagram is built, for compact functions
    too, and TooManyNodes is raised past ``max_nodes`` rows (default
    ``options["max_nodes"]``). Rows of ``P`` with a missing value give NaN.

    The compiled engine (``tidyfault._core``) runs when it is available, the
    same one R uses; otherwise ``_prob_direct_py`` does. Two things follow from
    that: the split engine counts splits as R does, so the point where "auto"
    switches to the diagram is R's; and a compact function (``f.parts``) under
    ``engine="split"`` is solved, where the pure-Python engine returns None."""
    if engine not in ("split", "table"):
        raise ValueError('engine must be "split" or "table".')
    if not isinstance(f, Formula):
        return None
    c = _engine.core()
    if c is None:
        return _prob_direct_py(f, fargs, P, max_splits=max_splits, engine=engine, max_nodes=max_nodes)
    arrays = _engine.formula_arrays(f, fargs)
    if arrays is None:
        return None
    P = np.asarray(P, dtype=float)
    res = c.prob_direct(
        *arrays, len(fargs), P,
        max_splits=float(options["max_splits"] if max_splits is None else max_splits),
        engine=engine,
        max_nodes=float(options["max_nodes"] if max_nodes is None else max_nodes),
    )
    status = res["status"]
    if status == "too many splits":
        raise TooManySplits()
    if status == "too many nodes":
        raise TooManyNodes()
    if status != "ok":
        return None
    out = np.array(res["prob"], dtype=float)
    out[np.isnan(P).any(axis=1)] = np.nan
    return out
