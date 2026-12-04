"""The engine behind quantify_ci(), quantify_sim(), quantify_when() and
quantify_if(): R's sim_engine(), cell_probs(), spec_point() and run_draws().

Every cell (a scenario and a time) is evaluated for every draw, in blocks of
whole cells, so a large run never holds all of its probabilities at once. The
block size changes memory use, never the numbers."""

from __future__ import annotations

import warnings

import numpy as np
import pandas as pd

from ._life import life_prob
from .quantify import quantify

# Rows (cells x draws) per block. Set it to a smaller number to test chunking.
CHUNK_ROWS = 100_000
# quantify() checks every possible state of the tree for every row; with many
# events that is a large array, so it gets at most this many rows at once.
_EVAL_ROWS = 1000

_session_flags: dict = {}


def reset_session_flags():
    """Forget which one-time warnings have been given (for tests)."""
    _session_flags.clear()


def warn_no_time():
    """One FutureWarning per process: uncertainty on probabilities is going away."""
    if _session_flags.get("no_time"):
        return
    _session_flags["no_time"] = True
    warnings.warn("Uncertainty on probabilities with no `time` will be removed in a later release. "
                  "Give failure rates, or an event table, and a `time` instead. "
                  "This warning is shown once per process.", FutureWarning, stacklevel=4)


def _is_number(x):
    return not isinstance(x, (bool, np.bool_)) and isinstance(x, (int, float, np.number))


def check_ci_args(n, cv, level=0.90, seed=None):
    """The uncertainty arguments shared by quantify_ci(), quantify_sim(),
    quantify_if() and quantify_when(); only checks."""
    if not _is_number(n) or not np.isfinite(n) or n < 1 or n != round(n):
        raise ValueError("`n` must be a single whole number >= 1, the number of draws.")
    if not _is_number(cv) or not np.isfinite(cv) or cv < 0:
        raise ValueError("`cv` must be a single non-negative number (0.2 means +/- 20%).")
    if not _is_number(level) or not np.isfinite(level) or level <= 0 or level >= 1:
        raise ValueError("`level` must be a single number in (0, 1), the coverage of the interval "
                         "(0.90 gives the 5th to 95th percentiles).")
    if seed is not None and not isinstance(seed, np.random.Generator) and (
            not _is_number(seed) or not np.isfinite(seed)):
        raise ValueError("`seed` must be a single number, or NULL.")
    if cv > 1 / 3:
        warnings.warn("`cv` above about 1/3 makes the Normal draw negative rates, which are set "
                      "to zero; the interval will be biased.", UserWarning, stacklevel=3)


def evaluate(f, big, events):
    """P(top) for every row of the matrix ``big`` (columns = events), in chunks."""
    out = [np.atleast_1d(quantify(f, newdata=pd.DataFrame(big[i:i + _EVAL_ROWS], columns=events),
                                  prob=True)).astype(float)
           for i in range(0, big.shape[0], _EVAL_ROWS)]
    return np.concatenate(out)


def cell_probs(spec, idx, K):
    """The probability of each basic event (column) for every draw of the cells
    ``idx`` (rows: cell by cell, draws 1 to n within a cell)."""
    n = K.shape[0]
    idx = np.asarray(idx)
    row = np.repeat(spec["row"][idx], n)
    rate = spec["kind"] == "rate"
    time = np.repeat(spec["time"][idx], n) if rate else None
    P = np.zeros((len(row), len(spec["events"])))
    for j in range(len(spec["events"])):
        kj = np.tile(K[:, j], len(idx))   # K[:, j] has n values, recycled over the cells
        if rate:
            P[:, j] = life_prob(spec["dist"][j], time, p1=spec["p1"][row, j], p2=spec["p2"][j],
                                mult=spec["mult"][row, j], K=kj)
        else:
            P[:, j] = np.minimum(kj * (spec["p1"][row, j] * spec["mult"][row, j]), 1)
    return P


def sim_engine(f, spec, K, u=None, keep_events=False, summarise=False, level=0.90):
    """Evaluate the top event for every cell of ``spec`` and every draw.

    ``K`` is an n x k array of rate factors (one row per draw), reused by every
    cell: common random numbers. ``u``, if given, is an n x k array of uniform
    numbers, also reused: then each event has failed or has not. ``summarise``
    keeps each cell's median and central ``level`` interval and drops the draws
    (not with ``u``). Returns a DataFrame ordered by cell, then draw: the keys,
    then ``p_top``, ``lower``, ``upper`` (summarise); or ``sim`` and ``p_top``;
    or, with ``u``, ``sim``, ``top`` and, with ``keep_events``, one 0/1 column
    per basic event."""
    n = K.shape[0]
    cells = len(spec["row"])
    events = spec["events"]
    binomial = u is not None
    per = max(1, min(cells, int(CHUNK_ROWS // n)))
    probs = np.round([(1 - level) / 2, (1 + level) / 2], 12)

    if summarise:
        p_top = np.zeros(cells)
        lower = np.zeros(cells)
        upper = np.zeros(cells)
    else:
        top = np.zeros(cells * n, dtype=bool if binomial else float)
        failed = np.zeros((cells * n, len(events)), dtype="int64") if keep_events else None

    for first in range(0, cells, per):
        idx = np.arange(first, min(first + per, cells))
        at = slice(first * n, (idx[-1] + 1) * n)
        p = np.zeros(len(idx) * n, dtype=bool if binomial else float)
        # A cell with more draws than a block is worked through in slices of its draws.
        for start in range(0, n, CHUNK_ROWS):
            draws = slice(start, min(start + CHUNK_ROWS, n))
            rows = slice(None) if draws.stop - start == n else draws  # a slice is of one cell
            P = cell_probs(spec, idx, K[draws])
            if not binomial:
                p[rows] = evaluate(f, P, events)
                continue
            X = (np.tile(u[draws], (len(idx), 1)) < P).astype("int64")
            p[rows] = np.concatenate([
                np.atleast_1d(quantify(f, newdata=pd.DataFrame(X[i:i + _EVAL_ROWS], columns=events),
                                       prob=False)).astype(bool)
                for i in range(0, X.shape[0], _EVAL_ROWS)])
            if keep_events:
                failed[at, :][rows, :] = X
        if not summarise:
            top[at] = p
            continue
        pm = p.reshape(len(idx), n)
        p_top[idx] = np.median(pm, axis=1)
        lower[idx] = np.quantile(pm, probs[0], axis=1)
        upper[idx] = np.quantile(pm, probs[1], axis=1)

    keys = spec["keys"]
    if summarise:
        out = keys.copy().reset_index(drop=True)
        out["p_top"], out["lower"], out["upper"] = p_top, lower, upper
        return out
    out = keys.iloc[np.repeat(np.arange(cells), n)].reset_index(drop=True)
    out["sim"] = np.tile(np.arange(1, n + 1, dtype="int64"), cells)
    out["top" if binomial else "p_top"] = top
    if keep_events:
        for j, e in enumerate(events):
            out[e] = failed[:, j]
    return out


def spec_point(f, spec):
    """The exact top-event probability of every cell, with no uncertainty."""
    return sim_engine(f, spec, K=np.ones((1, len(spec["events"]))), summarise=True)["p_top"].to_numpy()


def run_draws(f, spec, n, cv, seed, binomial=False, keep_events=False, summarise=False,
              level=0.90):
    """Draw the random numbers and run the engine: the one place where the
    uncertainty functions draw. The order is a contract: the seed, then ``z``
    (standard Normal), then, only with ``binomial``, ``u`` (uniform). Each is an
    ``(n, k)`` array, events in the order of ``spec["events"]``."""
    if spec["kind"] == "probability":
        warn_no_time()
    n = int(n)
    k = len(spec["events"])
    rng = np.random.default_rng(seed)
    z = rng.standard_normal(size=(n, k))
    u = rng.random(size=(n, k)) if binomial else None
    # Without uncertainty every draw is the same, so a summary needs only one.
    if summarise and cv == 0:
        K = np.ones((1, k))
    else:  # in place: this and ``u`` are the largest objects of a run
        z *= cv
        z += 1
        K = np.maximum(z, 0, out=z)
    return sim_engine(f, spec, K=K, u=u, keep_events=keep_events, summarise=summarise, level=level)
