"""The engine behind quantify_ci(), quantify_sim(), quantify_when() and
quantify_if(): R's sim_engine(), cell_probs(), spec_point() and run_draws().

Every cell (a scenario and a time) is evaluated for every draw, in blocks of
draws and, within a block, of whole cells, so a large run never holds all of
its random numbers or probabilities at once. The block size changes memory
use, never the numbers."""

from __future__ import annotations

import warnings

import numpy as np
import pandas as pd

from ._life import life_prob
from ._options import options
from .quantify import quantify


def chunk_rows():
    """Rows (cells x draws) per block: options["chunk_rows"], as R's
    tidyfault.chunk_rows. Memory use changes with it, never the numbers."""
    return max(1, int(options["chunk_rows"]))


def _draw_block(n, k):
    """Draws made at once: within DRAW_BLOCK, chunk_rows, and the draw_bytes
    budget (16 bytes per draw and event: one Normal, one uniform)."""
    by_bytes = int(options["draw_bytes"] // (16 * max(1, k)))
    return max(1, min(n, DRAW_BLOCK, chunk_rows(), by_bytes))

# Draws (rows of the n x k Normal and uniform numbers) made and evaluated at once.
DRAW_BLOCK = 20_000
# quantify() checks every possible state of the tree for every row; with many
# events that is a large array, so it gets at most this many rows at once.
_EVAL_ROWS = 20_000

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


class _ArrayDraws:
    """Draws that are already in memory: ``K`` and, optionally, ``u`` (n x k)."""

    def __init__(self, K, u=None):
        self.n, self.binomial, self._K, self._u, self._at = K.shape[0], u is not None, K, u, 0

    def take(self, m):
        at, self._at = self._at, self._at + m
        return self._K[at:at + m], None if self._u is None else self._u[at:at + m]


class _StreamDraws:
    """Draws made a block at a time. ``z_rng`` stands at the start of the Normal
    numbers and ``u_rng`` (with ``binomial``) at the start of the uniform ones,
    so the blocks are the very numbers one call for all n rows would give."""

    def __init__(self, n, k, cv, z_rng, u_rng=None):
        self.n, self.k, self.cv, self.binomial = n, k, cv, u_rng is not None
        self._z, self._u = z_rng, u_rng

    def take(self, m):
        z = self._z.standard_normal(size=(m, self.k))
        z *= self.cv
        z += 1
        K = np.maximum(z, 0, out=z)
        return K, (self._u.random(size=(m, self.k)) if self.binomial else None)


def sim_engine(f, spec, K=None, u=None, keep_events=False, summarise=False, level=0.90, draws=None):
    """Evaluate the top event for every cell of ``spec`` and every draw.

    ``K`` is an n x k array of rate factors (one row per draw), reused by every
    cell: common random numbers. ``u``, if given, is an n x k array of uniform
    numbers, also reused: then each event has failed or has not. ``draws``
    instead makes them a block of rows at a time (see ``run_draws``).
    ``summarise`` keeps each cell's median and central ``level`` interval and
    drops the draws (not with ``u``). Returns a DataFrame ordered by cell, then
    draw: the keys, then ``p_top``, ``lower``, ``upper`` (summarise); or ``sim``
    and ``p_top``; or, with ``u``, ``sim``, ``top`` and, with ``keep_events``,
    one 0/1 column per basic event."""
    if draws is None:
        draws = _ArrayDraws(K, u)
    n = draws.n
    cells = len(spec["row"])
    events = spec["events"]
    binomial = draws.binomial
    m = _draw_block(n, len(events))
    probs = np.round([(1 - level) / 2, (1 + level) / 2], 12)

    top = np.zeros((cells, n), dtype=bool if binomial else float)
    failed = np.zeros((cells, n, len(events)), dtype="int64") if keep_events else None

    for start in range(0, n, m):
        mm = min(m, n - start)
        Kb, ub = draws.take(mm)
        per = max(1, chunk_rows() // mm)
        for first in range(0, cells, per):
            idx = np.arange(first, min(first + per, cells))
            P = cell_probs(spec, idx, Kb)
            if not binomial:
                top[idx, start:start + mm] = evaluate(f, P, events).reshape(len(idx), mm)
                continue
            X = (np.tile(ub, (len(idx), 1)) < P).astype("int64")
            del P
            top[idx, start:start + mm] = np.concatenate([
                np.atleast_1d(quantify(f, newdata=pd.DataFrame(X[i:i + _EVAL_ROWS], columns=events),
                                       prob=False)).astype(bool)
                for i in range(0, X.shape[0], _EVAL_ROWS)]).reshape(len(idx), mm)
            if keep_events:
                failed[idx, start:start + mm, :] = X.reshape(len(idx), mm, len(events))

    keys = spec["keys"]
    if summarise:
        out = keys.copy().reset_index(drop=True)
        out["p_top"] = np.median(top, axis=1)
        out["lower"] = np.quantile(top, probs[0], axis=1)
        out["upper"] = np.quantile(top, probs[1], axis=1)
        return out
    out = keys.iloc[np.repeat(np.arange(cells), n)].reset_index(drop=True)
    out["sim"] = np.tile(np.arange(1, n + 1, dtype="int64"), cells)
    out["top" if binomial else "p_top"] = top.reshape(-1)
    if keep_events:
        failed = failed.reshape(cells * n, len(events))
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
    block = _draw_block(n, k)
    if binomial:
        # The uniforms come after all n x k Normals: a second generator, copied
        # from the first, is moved past them (the Normals are made and dropped).
        z_rng = np.random.Generator(type(rng.bit_generator)())
        z_rng.bit_generator.state = rng.bit_generator.state
        for start in range(0, n, block):
            rng.standard_normal(size=(min(block, n - start), k))
        u_rng = rng
    else:
        z_rng, u_rng = rng, None
    # Without uncertainty every draw is the same, so a summary needs only one.
    if summarise and cv == 0:
        return sim_engine(f, spec, K=np.ones((1, k)), summarise=True, level=level)
    draws = _StreamDraws(n, k, cv, z_rng, u_rng)
    return sim_engine(f, spec, keep_events=keep_events, summarise=summarise, level=level, draws=draws)
