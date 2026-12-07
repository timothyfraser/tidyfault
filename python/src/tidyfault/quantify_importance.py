"""R's quantify_importance(): rank basic events by how much they matter to the
top event."""

from __future__ import annotations

import numpy as np
import pandas as pd

from . import _sim_engine
from ._event_spec import event_spec
from ._sim_engine import cell_probs, check_ci_args, evaluate
from ._values import signif

MEASURES = ("birnbaum", "criticality", "fussell_vesely", "raw", "rrw")


def _safe_ratio(num, den):
    """num / den, NaN where den is zero; den is one value per row, or an array."""
    den = np.broadcast_to(np.asarray(den, dtype=float).reshape(len(num), -1), num.shape)
    with np.errstate(divide="ignore", invalid="ignore"):
        return np.where(den == 0, np.nan, num / den)


def _importance_measures(f, P, cols, events):
    """The five measures for each row of ``P`` (one row of basic-event
    probabilities per draw), for the events in columns ``cols``: one
    rows x len(cols) array per measure. Each row becomes 2 * len(cols) + 1
    conditions (as is, each event certain, each event impossible), evaluated in
    blocks of rows."""
    n, m = P.shape[0], len(cols)
    conditions = 2 * m + 1
    per = max(1, int(_sim_engine.chunk_rows() // conditions))
    out = {name: np.full((n, m), np.nan) for name in MEASURES}
    for first in range(0, n, per):
        idx = np.arange(first, min(first + per, n))
        b = len(idx)
        stack = np.tile(P[idx], (conditions, 1))
        for i in range(m):
            stack[b * (i + 1):b * (i + 2), cols[i]] = 1
            stack[b * (m + i + 1):b * (m + i + 2), cols[i]] = 0
        pm = evaluate(f, stack, events).reshape(conditions, b).T
        base, p1, p0 = pm[:, 0], pm[:, 1:1 + m], pm[:, 1 + m:]
        out["birnbaum"][idx] = p1 - p0
        out["criticality"][idx] = _safe_ratio((p1 - p0) * P[idx][:, cols], base)
        out["fussell_vesely"][idx] = _safe_ratio(base[:, None] - p0, base)
        out["raw"][idx] = _safe_ratio(p1, base)
        out["rrw"][idx] = _safe_ratio(np.repeat(base[:, None], m, axis=1), p0)
    return out


def quantify_importance(f, data, time=None, events=None, ci=False, n=1000, cv=0.2, level=0.90,
                        seed=None):
    """Rank basic events by how much they matter to the top event.

    For each basic event five measures come from three top-event probabilities:
    ``P`` as things stand, ``P1`` if the event were certain to fail, ``P0`` if it
    could never fail; ``p`` is the event's own probability.

    ``birnbaum`` = ``P1 - P0``; ``criticality`` = ``(P1 - P0) * p / P``;
    ``fussell_vesely`` = ``(P - P0) / P``; ``raw`` = ``P1 / P``;
    ``rrw`` = ``P / P0``. A ratio whose denominator is zero is NaN, with no
    warning.

    Parameters
    ----------
    f : Formula
        From ``formulate()``.
    data : DataFrame, Series or dict
        One row of failure rates with ``time``, or one row of probabilities (no
        ``time``); or an event table (``event``, ``dist``, ``p1``, ``p2``), which
        needs ``time``.
    time : float or None
        A single positive number, in the units of the rates. None when ``data``
        holds probabilities or has its own ``time`` column.
    events : list of str or None
        The basic events to rank. Default None ranks all of them.
    ci : bool
        True adds ``<measure>_lower`` and ``<measure>_upper`` columns from
        uncertain rates. Needs ``time``.
    n, cv, level, seed
        Draws, coefficient of variation, interval coverage and seed for ``ci``.
        The draws come from numpy, not R's random stream.

    Returns
    -------
    DataFrame
        One row per event, sorted by ``birnbaum``, largest first (ties by event
        name): ``event``, ``p``, ``birnbaum``, ``criticality``,
        ``fussell_vesely``, ``raw``, ``rrw``, and with ``ci=True`` a ``_lower``
        and ``_upper`` column for each measure. The measures are at the point
        estimate; the interval comes from the draws.
    """
    if time is not None and (isinstance(time, (bool, np.bool_)) or not isinstance(
            time, (int, float, np.number)) or not np.isfinite(time) or time <= 0):
        raise ValueError("`time` must be a single positive number, or NULL when `data` holds "
                         "probabilities.")
    if not isinstance(ci, (bool, np.bool_)):
        raise ValueError("`ci` must be TRUE or FALSE.")
    spec = event_spec(f, data, time)
    if len(spec["row"]) != 1:
        raise ValueError("`data` must have exactly one row, evaluated at one `time`; it gives "
                         f"{len(spec['row'])}. Give quantify_importance() one row of values.")
    if ci and spec["kind"] != "rate":
        raise ValueError("`ci = TRUE` needs `time`: the uncertainty is on failure rates and "
                         "lives, not on probabilities. Give rates and a `time`, or an event table.")
    all_events = spec["events"]
    if events is None:
        events = list(all_events)
    else:
        if isinstance(events, str):
            events = [events]
        events = list(events)
        if len(events) == 0 or not all(isinstance(e, str) for e in events):
            raise ValueError("`events` must be a character vector of basic event names, or NULL "
                             "for all of them.")
        unknown = [e for e in events if e not in all_events]
        if unknown:
            raise ValueError("`events` names events that are not basic events of `f`: "
                             + ", ".join(unknown) + ". Choose from: " + ", ".join(all_events) + ".")
        dup = sorted({e for e in events if events.count(e) > 1}, key=events.index)
        if dup:
            raise ValueError("`events` must not repeat an event: " + ", ".join(dup) + ".")
    cols = [all_events.index(e) for e in events]

    k = len(all_events)
    point_P = cell_probs(spec, [0], np.ones((1, k)))
    point = _importance_measures(f, point_P, cols, all_events)
    out = pd.DataFrame({"event": events, "p": point_P[0, cols]})
    for m in MEASURES:
        out[m] = point[m][0]

    if ci:
        check_ci_args(n, cv, level, seed)
        n = int(n)
        rng = np.random.default_rng(seed)
        K = np.maximum(1 + cv * rng.standard_normal(size=(n, k)), 0)
        drawn = _importance_measures(f, cell_probs(spec, [0], K), cols, all_events)
        probs = np.round([(1 - level) / 2, (1 + level) / 2], 12)
        for m in MEASURES:
            lo, hi = np.full(len(cols), np.nan), np.full(len(cols), np.nan)
            for j in range(len(cols)):
                x = drawn[m][:, j]
                x = x[~np.isnan(x)]
                if x.size:
                    lo[j], hi[j] = np.quantile(x, probs[0]), np.quantile(x, probs[1])
            out[m + "_lower"], out[m + "_upper"] = lo, hi
    order = np.lexsort((out["event"].to_numpy(dtype=object), -signif(out["birnbaum"], 10)))
    return out.iloc[order].reset_index(drop=True)
