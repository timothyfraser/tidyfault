"""Exact top-event probability from the tree's own formula, without a truth
table (internal; mirrors R's quantify_prob_direct()).

An AND gate multiplies its inputs' probabilities and an OR gate is one minus the
product of their complements. When a basic event feeds several inputs of one
gate, the formula is split on it (pivotal decomposition):
``P = p * P(event failed) + (1 - p) * P(event working)``, each half simplified
first. All arithmetic is numpy column arithmetic, one array entry per scenario.

Nodes are tuples: ``("v", i)`` a basic event (column ``i``), ``("c", v)`` the
constant 0 or 1, or ``("*" | "+", kids)`` with same-operator chains flattened.
"""

from __future__ import annotations

from collections import Counter

import numpy as np

from .formulate import Formula

MAX_SPLITS = 200000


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
    return _node(k, [_assign(kid, i, val) for kid in node[1]])


def _combine(op, vals):
    if op == "*":
        out = vals[0]
        for v in vals[1:]:
            out = out * v
        return out
    out = 1.0 - vals[0]
    for v in vals[1:]:
        out = out * (1.0 - v)
    return 1.0 - out


def _eval(node, P):
    k = node[0]
    if k == "v":
        return P[:, node[1]]
    if k == "c":
        return np.full(P.shape[0], node[1])
    return _combine(k, [_eval(kid, P) for kid in node[1]])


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
        out = _combine(node[0], [_prob(kid, P, state) for kid in node[1]])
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


def prob_direct(f, fargs, P, max_splits=None):
    """Probability per row of ``P`` (scenarios x events, columns in ``fargs``
    order), or None when ``f`` is not a formulate() formula. Raises
    TooManySplits past ``max_splits`` (default MAX_SPLITS)."""
    if not isinstance(f, Formula):
        return None
    tree = _parse(f._tree, {a: i for i, a in enumerate(fargs)})
    if tree is None:
        return None
    P = np.asarray(P, dtype=float)
    state = {"splits": 0, "max_splits": MAX_SPLITS if max_splits is None else max_splits, "cache": {}}
    with np.errstate(invalid="ignore"):
        out = np.array(_prob(tree, P, state), dtype=float)
    out[np.isnan(P).any(axis=1)] = np.nan
    return out
