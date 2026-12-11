"""R's quantify_sim(): the simulated draws behind quantify_ci(), one row per draw,
scenario and time."""

from __future__ import annotations

import numpy as np

from ._event_spec import event_spec, is_event_table
from ._sim_engine import check_ci_args, run_draws
import pandas as pd


def quantify_sim(f, data, time=None, n=1000, cv=0.2, seed=None, binomial=False, keep_events=False):
    """Simulate the top event, draw by draw.

    Each draw is one plausible set of failure rates or lives. By default you get
    the exact probability of the top event for that draw (``p_top``); with
    ``binomial=True`` each draw is one simulated system whose basic events have
    failed by each time or have not, and the tree says whether the top event has
    happened (``top``). Count the systems; never take percentiles of ``top``.

    Parameters
    ----------
    f, data, n, cv, seed
        As in ``quantify_ci()``. ``data`` may be an event table.
    time : float or list
        One or more non-negative times, in the units of ``data``. Required,
        unless wide ``data`` has its own ``time`` column.
    binomial : bool
        One random number per event, used at every time, so a failed event stays
        failed; the same system is used in every scenario.
    keep_events : bool
        With ``binomial=True``, also return one 0/1 column per basic event.

    Returns
    -------
    DataFrame
        ``n`` rows per scenario and time, in that order: ``scenario`` (if
        ``data`` has it), ``time``, ``sim`` (1 to ``n``), then ``p_top`` or
        ``top``, then the basic events if ``keep_events``. The draws come from
        numpy, not R's random stream: the same seed gives different draws.

    Notes
    -----
    Draws are evaluated in blocks of ``options["chunk_rows"]`` rows (default
    1e5), so memory does not grow with ``n``, and the random numbers are made
    in blocks that stay within ``options["draw_bytes"]`` (default 256e6) bytes.
    The results are the same either way.
    """
    if time is None and (is_event_table(data) or not (
            isinstance(data, pd.DataFrame) and "time" in data.columns)):
        raise ValueError("quantify_sim() needs `time`: one or more times, in the units of `data`.")
    spec = event_spec(f, data, time)
    check_ci_args(n, cv, seed=seed)
    if not isinstance(binomial, (bool, np.bool_)):
        raise ValueError("`binomial` must be TRUE or FALSE.")
    if not isinstance(keep_events, (bool, np.bool_)):
        raise ValueError("`keep_events` must be TRUE or FALSE.")
    if keep_events and not binomial:
        raise ValueError("`keep_events = TRUE` needs `binomial = TRUE`.")
    return run_draws(f, spec, n=n, cv=cv, seed=seed, binomial=binomial, keep_events=keep_events)
