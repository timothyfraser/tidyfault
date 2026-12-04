"""One internal form for wide data and for an event table: R's event_spec(),
read_event_table(), check_life() and spec_scenarios()."""

from __future__ import annotations

import warnings

import numpy as np
import pandas as pd

from ._life import LIFE_DISTS
from .formulate import formal_args


def is_event_table(data):
    return isinstance(data, pd.DataFrame) and all(c in data.columns for c in ("event", "dist", "p1"))


def valid_times(x):
    a = np.atleast_1d(np.asarray(x))
    if a.size == 0 or a.dtype == bool or not np.issubdtype(a.dtype, np.number):
        return False
    a = a.astype(float)
    return bool(np.all(np.isfinite(a)) and np.all(a >= 0))


def _number_column(x, name):
    ok = pd.api.types.is_numeric_dtype(x) or pd.api.types.is_bool_dtype(x) or x.isna().all()
    if isinstance(x.dtype, pd.CategoricalDtype) or not ok:
        raise ValueError(f"`{name}` must be a numeric column.")
    return x.to_numpy(dtype=float, na_value=np.nan)


def read_event_table(data, f):
    """The rows of an event table for the basic events of ``f``, in the order of
    the rows: ``(events, dist, p1, p2)``; ``p2`` is NaN where not used."""
    fargs = formal_args(f)
    event = data["event"].astype(str)
    absent = [a for a in fargs if a not in set(event)]
    if absent:
        raise ValueError("The event table has no row for these basic events: "
                         + ", ".join(absent) + ". Add one row for each.")
    data = data[event.isin(fargs).to_numpy()].reset_index(drop=True)
    event = data["event"].astype(str)
    twice = list(dict.fromkeys(event[event.duplicated()]))
    if twice:
        raise ValueError("The event table has more than one row for these basic events: "
                         + ", ".join(twice) + ". Keep one row for each.")
    events = event.to_numpy()
    dist = data["dist"].astype(object).map(
        lambda s: s.strip().lower() if isinstance(s, str) else None)
    bad = (dist.isna() | ~dist.isin(LIFE_DISTS)).to_numpy()
    if bad.any():
        raise ValueError("Unknown `dist` for: " + ", ".join(events[bad]) + ". Use one of "
                         + ", ".join(f'"{d}"' for d in LIFE_DISTS) + ".")
    dist = dist.to_numpy(dtype=object)

    p1 = _number_column(data["p1"], "p1")
    life = np.isin(dist, ("weibull", "lognormal", "normal"))
    with np.errstate(invalid="ignore"):
        bad = ~np.isfinite(p1) | (p1 < 0) | (life & (p1 == 0))
    if bad.any():
        raise ValueError("`p1` must be finite and not negative, and above zero for a life "
                         "(weibull, lognormal, normal). Fix it for: " + ", ".join(events[bad]) + ".")
    p2 = _number_column(data["p2"], "p2") if "p2" in data.columns else np.full(len(events), np.nan)
    need = dist != "exponential"
    with np.errstate(invalid="ignore"):
        bad = need & (~np.isfinite(p2) | (p2 <= 0))
    if bad.any():
        raise ValueError('`p2` must be finite and above zero for every distribution except '
                         '"exponential" (a shape or a standard deviation). Fix it for: '
                         + ", ".join(events[bad]) + ".")
    p2 = np.where(need, p2, np.nan)
    return list(events), dist, p1, p2


def check_life(events, dist, p1, p2):
    """Warn about a Normal life with mean / sd below 3."""
    events = np.asarray(events)
    with np.errstate(invalid="ignore", divide="ignore"):
        low = (dist == "normal") & np.isfinite(p1) & np.isfinite(p2) & (p1 / p2 < 3)
    if low.any():
        warnings.warn("Normal life distribution with mean / sd below 3 for "
                      + ", ".join(events[low]) + ": more than 0.13% of the distribution lies "
                      "before time zero.", UserWarning, stacklevel=3)


def event_spec(f, data, time=None):
    """Check ``data`` and ``time`` and return one dict (as R's event_spec()):
    ``events``, ``kind`` ("rate" or "probability"), ``dist``, ``p2`` (one per
    event), ``p1`` and ``mult`` (rows x k), ``row`` and ``time`` (one per cell),
    ``keys`` (a DataFrame, one row per cell)."""
    if not callable(f):
        raise ValueError("`f` must be a function from formulate().")
    fargs = formal_args(f)
    if isinstance(data, (pd.Series, dict)):
        data = pd.DataFrame([dict(data)])
    if not isinstance(data, pd.DataFrame):
        raise ValueError("`data` must be a data frame (one row per scenario) or a named numeric "
                         "vector, one value per basic event; or an event table with columns "
                         "`event`, `dist`, `p1` and `p2`.")
    if len(data) == 0:
        raise ValueError("`data` has no rows.")

    if is_event_table(data):
        if time is None:
            raise ValueError("An event table needs `time`, in the units of its parameters.")
        if not valid_times(time):
            raise ValueError("`time` must be one or more finite, non-negative numbers (hours, "
                             "by default).")
        events, dist, p1, p2 = read_event_table(data, f)
        check_life(events, dist, p1, p2)
        k = len(events)
        tt = np.atleast_1d(np.asarray(time, dtype=float))
        return dict(events=events, kind="rate", dist=dist, p1=p1.reshape(1, k), p2=p2,
                    mult=np.ones((1, k)), row=np.zeros(len(tt), dtype=int), time=tt,
                    keys=pd.DataFrame({"time": tt}))

    missing = [a for a in fargs if a not in data.columns]
    if missing:
        raise ValueError("`data` must have a column for every basic event of `f`. Missing: "
                         + ", ".join(missing) + ".")
    # The events in the order their columns appear in `data`.
    events = [c for c in data.columns if c in fargs]
    not_num = [str(c) for c in events if not pd.api.types.is_numeric_dtype(data[c])
               or pd.api.types.is_bool_dtype(data[c])]
    if not_num:
        raise ValueError("`data` event columns must be numeric. Not numeric: "
                         + ", ".join(not_num) + ".")
    values = data[events].to_numpy(dtype=float)
    if not np.all(np.isfinite(values)) or np.any(values < 0):
        raise ValueError("`data` values must be finite and non-negative.")

    has_time = "time" in data.columns and "time" not in fargs
    if has_time and time is not None:
        raise ValueError("`data` already has a `time` column; leave `time` NULL, or drop the column.")
    if time is not None and not valid_times(time):
        raise ValueError("`time` must be one or more finite, non-negative numbers (hours, by "
                         "default), or NULL when `data` holds probabilities.")
    if has_time and not valid_times(data["time"].to_numpy()):
        raise ValueError("The `time` column of `data` must hold finite, non-negative numbers.")
    rates = has_time or time is not None
    if not rates and np.any(values > 1):
        above = [e for j, e in enumerate(events) if np.any(values[:, j] > 1)]
        raise ValueError("Without `time`, `data` must hold probabilities in [0, 1]. Above 1: "
                         + ", ".join(above) + ". If these are failure rates, pass `time`.")

    if time is not None:
        tt = np.atleast_1d(np.asarray(time, dtype=float))
        row = np.repeat(np.arange(len(data)), len(tt))
        cell_time = np.tile(tt, len(data))
    else:
        row = np.arange(len(data))
        cell_time = data["time"].to_numpy(dtype=float) if has_time else None
    keys = pd.DataFrame(index=range(len(row)))
    if "scenario" in data.columns:
        keys["scenario"] = data["scenario"].iloc[row].reset_index(drop=True)
    if rates:
        keys["time"] = cell_time
    k = len(events)
    return dict(events=events, kind="rate" if rates else "probability",
                dist=np.array(["exponential"] * k, dtype=object), p1=values,
                p2=np.full(k, np.nan), mult=np.ones(values.shape), row=row,
                time=cell_time, keys=keys)


def spec_scenarios(spec, mult, scenario=None):
    """A spec with one row of parameters, as one row per scenario: ``mult`` is
    scenarios x k, columns in the order of ``spec["events"]``."""
    mult = np.asarray(mult, dtype=float)
    s = mult.shape[0]
    out = dict(spec)
    out["row"] = np.repeat(np.arange(s), len(spec["time"]))
    out["time"] = np.tile(spec["time"], s)
    out["p1"] = np.repeat(spec["p1"][:1], s, axis=0)
    out["mult"] = mult
    keys = pd.DataFrame(index=range(len(out["row"])))
    if scenario is not None:
        keys["scenario"] = pd.Series(scenario).iloc[out["row"]].reset_index(drop=True)
    keys["time"] = out["time"]
    out["keys"] = keys
    return out
