"""R's quantify_ci(): an uncertainty interval around the probability of the top
event, with common random numbers across every row (scenario, time)."""

from __future__ import annotations

import numpy as np

from ._event_spec import event_spec, valid_times as _valid_times  # noqa: F401
from ._sim_engine import check_ci_args, evaluate as _evaluate, run_draws  # noqa: F401


def quantify_ci(f, data, n=1000, cv=0.2, time=None, level=0.90, seed=None, draws=False):
    """An uncertainty interval around the probability of the top event.

    We rarely know a failure rate exactly, so ``quantify_ci()`` draws ``n``
    plausible values for each basic event from a Normal centred on its
    estimate (standard deviation ``cv`` times the estimate, floored at zero),
    evaluates the top event for every draw, and reports the median and the
    central ``level`` interval. It is the uncertainty engine behind
    ``quantify_if(ci=True)`` and ``quantify_when(ci=True)``.

    Parameters
    ----------
    f : Formula
        From ``formulate()``, with one argument per basic event.
    data : DataFrame, Series or dict
        One or more rows of values, one column per basic event of ``f`` (a
        Series or dict is one row). With ``time`` (or a ``time`` column) the
        values are failure rates (events per hour, by default); without it,
        failure probabilities. An optional ``scenario`` column and an optional
        ``time`` column pass through to the result; other extra columns are
        ignored. Or an event table, a DataFrame with one row per basic event and
        columns ``event``, ``dist`` (``"exponential"``, ``"weibull"``,
        ``"gamma"``, ``"lognormal"`` or ``"normal"``), ``p1`` and ``p2``, in the
        units of ``time`` (R's table: ``p1`` is lambda, the characteristic life,
        lambda, the median life, the mean life; ``p2`` the shape or sd). An event
        table needs ``time``.
    n : int
        The number of draws (simulated worlds) per row. Default 1000.
    cv : float
        The coefficient of variation: each draw's standard deviation as a share
        of its value. Default 0.2 (+/- 20%). Use 0 for no uncertainty.
    time : float, list or None
        One or more non-negative times, in the unit of the rates (hours, the
        reliability-engineering convention; 8,760 hours is one year). If given,
        ``data`` holds failure rates, every row is evaluated at every time, and
        each drawn rate becomes ``1 - exp(-rate * time)`` (R's
        ``pexp(time, rate)``). Leave it None when ``data`` already has a
        ``time`` column, or holds probabilities.
    level : float
        The coverage of the interval, in (0, 1). Default 0.90: ``lower`` and
        ``upper`` are the 5th and 95th percentiles of the draws.
    seed : int, numpy Generator or None
        Passed to ``numpy.random.default_rng()``, so an int makes the draws
        reproducible and a Generator continues its own stream. Default None.
        The draws come from numpy, not R's random stream, so the same seed gives
        different (but equally distributed) draws in R and Python.
    draws : bool
        False (default) returns one summary row per input row (and time). True
        returns every draw instead.

    Returns
    -------
    DataFrame
        With ``draws=False``, one row per row of ``data`` (times each value of
        ``time``), in that order: ``scenario`` (if ``data`` has it; a
        Categorical stays one), ``time`` (when the values are rates), ``p_top``
        (the median across the draws), ``lower`` and ``upper`` (the central
        ``level`` interval; numpy's linear quantile, R's type 7). With
        ``draws=True``, ``n`` rows per input row: ``scenario`` and ``time`` as
        above, ``sim`` (1 to ``n``) and ``p_top`` for that draw.

    Notes
    -----
    For each event and draw one standard Normal value ``z`` gives the noise
    factor ``max(1 + cv * z, 0)``; each value is multiplied by it. Drawn
    probabilities are capped at 1; drawn rates need no cap.

    Common random numbers: the ``n`` by events noise matrix is drawn once, and
    every row of ``data`` (every scenario, every time) reuses it, so the
    differences between rows come only from the rows themselves. The noise is
    drawn as one ``(n, events)`` array, events in the order their columns
    appear in ``data`` (or the rows of an event table).

    Three layers: the numbers are uncertain (``cv``, optional); each event's
    parameters give its probability of having failed by ``time`` (always); each
    event has failed by then or has not (``quantify_sim(binomial=True)``,
    optional). A what-if multiplier, a cut and a noise draw are all one rate
    factor: it multiplies a rate and divides a life; time is never changed. A
    factor of 0 means the event never fails. Every basic event shares the same
    ``time``. Large runs go through in blocks of rows, which changes memory use
    but never the numbers.

    Examples
    --------
    >>> import tidyfault as tf
    >>> f = tf.formulate(tf.equate(tf.curate(tf.data.it_security_nodes, tf.data.it_security_edges)))
    >>> r = tf.data.it_security_outcomes_rates
    >>> rates = dict(zip(r["event"], r["lambda"]))
    >>> tf.quantify_ci(f, rates, time=8760, seed=1)                        # doctest: +SKIP
    >>> tf.quantify_ci(f, rates, time=[8760, 17520, 43800], seed=1)        # doctest: +SKIP
    >>> tf.quantify_ci(f, rates, time=8760, n=200, seed=1, draws=True)     # doctest: +SKIP
    """
    spec = event_spec(f, data, time)
    check_ci_args(n, cv, level, seed)
    if not isinstance(draws, (bool, np.bool_)):
        raise ValueError("`draws` must be TRUE or FALSE.")
    return run_draws(f, spec, n=n, cv=cv, seed=seed, summarise=not draws, level=level)
