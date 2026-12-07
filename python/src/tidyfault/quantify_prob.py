"""R's quantify_prob(): exact top-event probability from basic-event
probabilities (independent basic events). Without a ``truth_table`` the tree's
formula is evaluated directly (see ``_prob_direct``); with one, the failing rows
of calculate()'s truth table are summed."""

from __future__ import annotations

import warnings

import numpy as np
import pandas as pd

from . import _prob_direct
from .calculate import calculate
from ._options import options
from .formulate import Formula, formal_args
from .normal_form import TidyfaultSwitch


def _row_probs(tt_mat, P):
    # P: scenarios x events; tt_mat: truth rows x events -> truth rows x scenarios
    terms = np.where(tt_mat[:, None, :] == 1, P[None, :, :], 1 - P[None, :, :])
    return np.prod(terms, axis=2)


def _check_tt(truth_table, fargs):
    cols = [c for c in truth_table.columns if c != "outcome"]
    if not all(a in cols for a in fargs) or "outcome" not in truth_table.columns:
        raise ValueError("truth_table must contain columns for each basic event and 'outcome'.")
    return cols


def _switch(text):
    warnings.warn(text, TidyfaultSwitch, stacklevel=4)


def _pivotal(f, fargs, P, max_splits=None):
    try:
        return _prob_direct.prob_direct(f, fargs, P, max_splits=max_splits)
    except _prob_direct.TooManySplits:
        if max_splits is None and len(fargs) > 20:
            raise ValueError(
                "The tree has too many repeated basic events for the exact probability method: "
                f"more than {int(options['max_splits']):,} splits were needed for its {len(fargs)} basic "
                f"events, and the truth table would need 2^{len(fargs)} rows.") from None
        raise


def _diagram(f, fargs, P):
    try:
        return _prob_direct.prob_direct(f, fargs, P, engine="table")
    except _prob_direct.TooManyNodes:
        if len(fargs) <= 20:
            return None
        raise ValueError(
            "The decision diagram of this tree passed "
            f"{int(options['max_nodes']):,} rows. Raise the limit with "
            "tidyfault._options.options['max_nodes'] = ....") from None


def _direct(f, fargs, P, method="auto"):
    """Formula-based probabilities (one per row of P), or None to use the truth
    table. "pivotal" never switches; "bdd" always uses the diagram; "auto" starts
    with pivotal decomposition and switches, with one message, for a compact
    function or past ``options["switch_splits"]`` splits."""
    if method == "bdd":
        return _diagram(f, fargs, P)
    if method == "pivotal":
        try:
            return _pivotal(f, fargs, P)
        except _prob_direct.TooManySplits:
            return None
    if isinstance(f, Formula) and f.parts:
        _switch("The equation of this tree is in compact form (a very large tree), so the "
                "exact probability was found with a binary decision diagram. The answer is "
                "the same. Choose with `method`.")
        return _diagram(f, fargs, P)
    budget = options["switch_splits"]
    try:
        return _prob_direct.prob_direct(f, fargs, P, max_splits=budget)
    except _prob_direct.TooManySplits:
        _switch("This tree is too large for the default method (pivotal decomposition passed "
                f"{int(budget):,} splits), so the exact probability was found with a binary "
                "decision diagram. The answer is the same. Choose with `method`.")
        return _diagram(f, fargs, P)


def quantify_prob(f, newdata, truth_table=None, method="auto"):
    """Probability that the top event occurs.

    ``newdata`` is one scenario (dict / Series / list in ``formal_args(f)`` order /
    one-row DataFrame) -> returns a float; or several (DataFrame with one row per
    scenario and a column per event) -> returns a numpy array, one value per row.
    Pass ``truth_table`` (from calculate()) to skip recomputing it. ``method`` is
    "auto", "pivotal" or "bdd" as in quantify(); the answer is the same.
    """
    if method not in ("auto", "pivotal", "bdd"):
        raise ValueError('method must be one of "auto", "pivotal" or "bdd".')
    fargs = formal_args(f)
    multi = isinstance(newdata, pd.DataFrame) and len(newdata) > 1
    if isinstance(newdata, np.ndarray) and newdata.ndim == 2:
        if newdata.shape[0] > 1:
            raise ValueError("newdata matrix must have column names matching basic events: "
                             + ", ".join(fargs) + " (pass a DataFrame)")
        newdata = newdata[0]

    if not multi:
        if isinstance(newdata, pd.DataFrame):
            row = newdata.iloc[0]
            newdata = row[fargs] if all(a in newdata.columns for a in fargs) else list(row.to_numpy())
        if isinstance(newdata, dict):
            newdata = pd.Series(newdata, dtype=float)
        if isinstance(newdata, pd.Series):
            missing = [a for a in fargs if a not in newdata.index]
            if missing:
                raise ValueError("newdata must contain values for all basic events. Missing: "
                                 + ", ".join(missing))
            p = newdata.astype(float)
        else:
            vals = np.asarray(newdata, dtype=float).ravel()
            if len(vals) != len(fargs):
                raise ValueError(f"newdata length must match number of basic events ({len(fargs)}).")
            p = pd.Series(vals, index=fargs)
        if ((p < 0) | (p > 1)).any():
            warnings.warn("Some newdata values are outside [0, 1]; result may not be a valid probability.")
        if truth_table is None:
            direct = _direct(f, fargs, p.reindex(fargs).to_numpy(dtype=float)[None, :], method)
            if direct is not None:
                return float(direct[0])
            truth_table = calculate(f)
        cols = _check_tt(truth_table, fargs)
        P = p.reindex(cols).to_numpy(dtype=float)[None, :]
        rows = _row_probs(truth_table[cols].to_numpy(dtype=float), P)[:, 0]
        return float(np.sum(rows[truth_table["outcome"].to_numpy() >= 1]))

    missing = [a for a in fargs if a not in newdata.columns]
    if missing:
        raise ValueError("newdata must contain columns for all basic events. Missing: " + ", ".join(missing))
    P = newdata[fargs].to_numpy(dtype=float)
    if ((P < 0) | (P > 1)).any():
        warnings.warn("Some newdata values are outside [0, 1]; results may not be valid probabilities.")
    if truth_table is None:
        direct = _direct(f, fargs, P, method)
        if direct is not None:
            return direct
        truth_table = calculate(f)
    _check_tt(truth_table, fargs)
    rows = _row_probs(truth_table[fargs].to_numpy(dtype=float), P)
    return rows[truth_table["outcome"].to_numpy() >= 1].sum(axis=0)
