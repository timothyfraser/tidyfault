"""R's quantify() (the dispatcher), quantify_binary(), quantify_binary_fast()
and quantify_prob_fast(). In R the "fast" variants are optimised code paths
with the same results; here each pair is one function, so the fast names are
aliases."""

from __future__ import annotations

import numpy as np
import pandas as pd

from .formulate import Formula, formal_args
from .quantify_prob import quantify_prob


def _as01(v):
    """R's as.integer(as.logical(x)): TRUE/nonzero -> 1, FALSE/0 -> 0."""
    a = np.asarray(v)
    if a.dtype == bool:
        return a.astype(int)
    return (np.asarray(a, dtype=float) != 0).astype(int)


def _bool_column(v):
    """(True/False array, missing mask) of one column of states."""
    a = pd.Series(np.asarray(v).ravel() if np.ndim(v) else [v])
    missing = a.isna().to_numpy()
    return (a.fillna(0).astype(float).to_numpy() != 0), missing


def _fail_bool(f, fargs, cols, n):
    """Does the top event occur, per scenario, by or/and on True/False arrays?"""
    out = f.evaluate_bool({a: c[0] for a, c in zip(fargs, cols)})
    return np.array(np.broadcast_to(out, (n,)), dtype=bool)


def quantify_binary(f, newdata):
    """Does the top event occur? ``newdata`` holds 0/1 (or True/False) states.

    A DataFrame (one column per basic event, extra columns ignored) -> numpy bool
    array, one value per row. One scenario (dict / Series, or a list in
    ``formal_args(f)`` order) -> a single bool. Failure means ``f(...) >= 1``.
    """
    fargs = formal_args(f)
    if isinstance(newdata, pd.DataFrame):
        missing = [a for a in fargs if a not in newdata.columns]
        if missing:
            raise ValueError("newdata must contain columns for all basic events. Missing: "
                             + ", ".join(missing))
        if isinstance(f, Formula):
            cols = [_bool_column(newdata[a].to_numpy()) for a in fargs]
            out = _fail_bool(f, fargs, cols, len(newdata))
            gone = np.any([m for _, m in cols], axis=0) if cols else np.zeros(len(newdata), dtype=bool)
            return pd.array(np.where(gone, None, out), dtype="boolean") if gone.any() else out
        args = {a: _as01(newdata[a].to_numpy()) for a in fargs}
        return np.asarray(f(**args) >= 1, dtype=bool)
    if isinstance(newdata, np.ndarray) and newdata.ndim == 2:
        raise ValueError("newdata must contain columns for all basic events: "
                         + ", ".join(fargs) + " (pass a DataFrame)")
    if isinstance(newdata, (dict, pd.Series)):
        nd = dict(newdata)
        if not all(a in nd for a in fargs):
            nd = None
    else:
        nd = None
    if nd is None:
        vals = list(newdata.values()) if isinstance(newdata, dict) else list(np.asarray(newdata).ravel())
        if len(vals) != len(fargs):
            raise ValueError(f"newdata length must match number of basic events ({len(fargs)}).")
        nd = dict(zip(fargs, vals))
    if isinstance(f, Formula):
        cols = [_bool_column(nd[a]) for a in fargs]
        if any(m.any() for _, m in cols):
            return pd.NA
        return bool(_fail_bool(f, fargs, cols, 1)[0])
    args = {a: int(_as01(nd[a])) for a in fargs}
    return bool(f(**args) >= 1)


quantify_binary_fast = quantify_binary
quantify_prob_fast = quantify_prob


def quantify(f, newdata, prob=False, fast=True, method="auto"):
    """R's quantify(): ``prob=False`` -> quantify_binary() (does the top event
    occur?), ``prob=True`` -> quantify_prob() (its probability). ``fast`` is
    accepted for R compatibility; both settings give identical results here.

    ``method`` chooses how the exact probability is found (``prob=True``):
    "auto" (default) uses pivotal decomposition and, for a very large tree,
    switches to a binary decision diagram with one message; "pivotal" never
    switches; "bdd" always uses the diagram. The answer is the same. The options
    ``switch_splits``, ``max_splits`` and ``max_nodes`` (``tidyfault.options``) set the limits; the message is a ``TidyfaultSwitch``."""
    if not isinstance(prob, (bool, np.bool_)):
        raise ValueError("prob must be a single TRUE/FALSE value.")
    if not isinstance(fast, (bool, np.bool_)):
        raise ValueError("fast must be a single TRUE/FALSE value.")
    if method not in ("auto", "pivotal", "bdd"):
        raise ValueError('method must be one of "auto", "pivotal" or "bdd".')
    if method != "auto" and not (prob and fast):
        raise ValueError("`method` chooses how the exact probability is found, so it needs "
                         "`prob = TRUE` and `fast = TRUE`.")
    if prob:
        if fast:
            return quantify_prob_fast(f, newdata=newdata, truth_table=None, method=method)
        return quantify_prob(f, newdata=newdata, truth_table=None)
    return (quantify_binary_fast if fast else quantify_binary)(f, newdata=newdata)
