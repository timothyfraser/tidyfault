"""R's concentrate(): the minimal cut sets of a fault tree, as strings like
``"A*B"``. Like R, it first rewrites NOT, XOR and voting gates and house events
into AND/OR gates (normal_form.as_and_or), then runs the chosen method and
minimises by absorption. With NOT or XOR gates a cut set can hold a negated event
(``"A*!B"``); products that need both ``A`` and ``!A`` are dropped."""

from __future__ import annotations

import warnings

from .formulate import r_sort
from .normal_form import TidyfaultMessage, TidyfaultSwitch, as_and_or, drop_contradictions
from .cutsets_bottomup import TooManySets, cutsets_bottomup, cutsets_dd
from .mocus import _mocus
from ._options import options

METHODS = ("auto", "bottomup", "bdd", "mocus_rcpp", "mocus_r", "mocus_original")


def _minimal(cutsets):
    """Drop duplicate and superset cut sets. Each set is a Python int used as a
    bit set (one bit per event); sets are visited fewest events first, and a
    candidate is tested only against kept sets that share one of its events
    (kept sets are indexed by their lowest event, and only smaller sets are tested)."""
    bit = {}
    masks = {}
    for cs in cutsets:
        m = 0
        for e in cs:
            m |= bit.setdefault(e, 1 << len(bit))
        masks[m] = None  # a dict drops duplicates, keeping first-seen order
    ordered = sorted(masks, key=int.bit_count)  # stable: ties stay in first-seen order
    holders = {}  # lowest event bit -> kept masks whose lowest event it is
    kept = []
    pending, size = [], -1  # kept sets of the current size, indexed once it ends
    for m in ordered + [None]:
        n = -1 if m is None else m.bit_count()
        if n != size:  # sets of equal size cannot absorb each other
            for k in pending:
                holders.setdefault(k & -k, []).append(k)
            pending, size = [], n
        if m is None:
            break
        t, absorbed = m, False
        while t and not absorbed:
            low = t & -t
            t ^= low
            for k in holders.get(low, ()):
                if k & ~m == 0:  # k is a subset of m
                    absorbed = True
                    break
        if not absorbed:
            kept.append(m)
            pending.append(m)
    names = {b: e for e, b in bit.items()}
    out = []
    for m in kept:
        evs, t = [], m
        while t:
            low = t & -t
            t ^= low
            evs.append(names[low])
        out.append(frozenset(evs))
    return out


def _inform_constant(constant):
    warnings.warn("The top event " + ("always happens" if constant else "can never happen")
                  + ", whatever the basic events do, so there are no cut sets to list.",
                  TidyfaultMessage, stacklevel=3)


def _auto(data, max_order):
    """Bottom-up, then the decision diagram when one gate passes the budget."""
    if data.attrs.get("coherent") is False:
        return cutsets_bottomup(data, max_order)
    budget = min(options["switch_sets"], options["max_sets"])
    try:
        return cutsets_bottomup(data, max_order, max_sets=budget)
    except TooManySets:
        warnings.warn(
            f"This tree is too large for the default method (a gate passed {budget:,.0f} "
            "candidate cut sets), so the minimal cut sets were found with a binary "
            "decision diagram. The list is the same. Choose with `method`.",
            TidyfaultSwitch, stacklevel=4)
        return cutsets_dd(data, max_order)


def concentrate(data, method="auto", max_order=None):
    """Minimal cut sets of the tree in ``data`` (the output of curate()).

    ``method`` is "auto" (default), "bottomup", "bdd", "mocus_rcpp", "mocus_r" or
    "mocus_original"; all return the same list. "auto" runs the bottom-up search and,
    when a gate passes ``options["switch_sets"]`` candidate cut sets, says so in one
    message and uses a decision diagram ("bdd") instead; trees with NOT or XOR gates
    stay on the bottom-up search, and "bdd" reads trees without them. ``max_order`` keeps only cut sets with at most
    that many events. Returns strings with events joined by ``*``, fewer events
    first, then by the events' positions in the sorted event list.
    """
    if method not in METHODS:
        raise ValueError("'method' should be one of " + ", ".join(repr(m) for m in METHODS))
    if max_order is not None and not (
            isinstance(max_order, (int, float)) and not isinstance(max_order, bool)
            and max_order >= 1 and max_order == int(max_order)):
        raise ValueError("`max_order` must be one whole number, 1 or more, or None for no limit.")
    # Every method reads AND and OR gates only
    data = as_and_or(data)
    constant = data.attrs.get("constant")
    if constant is not None:
        _inform_constant(constant)
        return []
    if method == "auto":
        out = _auto(data, max_order)
    elif method == "bottomup":
        out = cutsets_bottomup(data, max_order)
    elif method == "bdd":
        if data.attrs.get("coherent") is False:
            raise ValueError('concentrate(method = "bdd") reads trees without NOT or XOR gates. '
                             'Use method = "auto" or "bottomup".')
        out = cutsets_dd(data, max_order)
    else:
        cutsets = _mocus(data)
        names = r_sort(list(dict.fromkeys(e for cs in cutsets for e in cs)))
        pos = {n: i for i, n in enumerate(names)}
        keyed = [sorted(s, key=pos.__getitem__) for s in _minimal(cutsets)]
        keyed.sort(key=lambda s: (len(s), [pos[e] for e in s]))
        out = ["*".join(s) for s in keyed]
        if max_order is not None:
            out = [c for c in out if c.count("*") + 1 <= max_order]
    if data.attrs.get("coherent") is not False:
        return out
    out = drop_contradictions(out)
    if not out and max_order is None:
        _inform_constant(False)
    else:
        warnings.warn(
            "This tree has NOT or XOR gates, so its cut sets may hold negated events: "
            "`!A` means that A does not happen. The top event happens exactly when one "
            "of the tree's cut sets does, but a shorter list may exist.",
            TidyfaultMessage, stacklevel=2)
    return out
