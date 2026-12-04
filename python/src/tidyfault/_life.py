"""Life distributions of an event table: R's life_cdf() and life_prob().

Every basic event shares the same time. A rate factor (a what-if multiplier, a
cut and an uncertainty draw, multiplied together) multiplies a rate and divides
a life; time is never changed."""

from __future__ import annotations

import numpy as np
from scipy.special import gammainc, ndtr

LIFE_DISTS = ("exponential", "weibull", "gamma", "lognormal", "normal")


def life_cdf(dist, time, a, p1, p2):
    """Probability of failing by ``time`` for one event that is not exponential.

    ``a`` holds rate factors, finite and above 0 (``life_prob`` handles 0).
    ``time``, ``a`` and ``p1`` share one length or have length 1; ``p2`` is one
    number. Returns a float array of the common length."""
    time, a, p1 = (np.asarray(x, dtype=float) for x in (time, a, p1))
    with np.errstate(divide="ignore", invalid="ignore", over="ignore"):
        if dist == "weibull":
            p = -np.expm1(-((time / (p1 / a)) ** p2))
        elif dist == "gamma":
            p = gammainc(p2, a * p1 * time)
        elif dist == "lognormal":
            p = ndtr((np.log(time) - (np.log(p1) - np.log(a))) / p2)
        elif dist == "normal":
            p = ndtr((time - p1 / a) / (p2 / a))
        else:
            raise ValueError(f'The "{dist}" distribution is not available.')
    n = max(time.size, a.size, p1.size)
    p = np.asarray(p, dtype=float).reshape(-1)
    if p.size < n:
        p = np.broadcast_to(p, (n,)).copy()
    return p


def life_prob(dist, time, p1, p2=np.nan, mult=1.0, K=1.0):
    """Probability that one basic event has failed by ``time``.

    ``time``, ``p1``, ``mult`` and ``K`` share one length or are recycled to it.
    Their product is the rate factor. ``p2`` is one number (not used for the
    exponential). Returns a float array."""
    time, p1, mult, K = (np.asarray(x, dtype=float) for x in (time, p1, mult, K))
    if dist == "exponential":
        # This order of multiplication keeps seeded results the same to the last bit.
        return -np.expm1(-((K * (p1 * mult)) * time))
    a = K * mult
    never = a == 0   # a factor of 0: the event never fails
    a = np.where(never, 1.0, a)
    p = life_cdf(dist, time, a, p1, p2)
    if np.any(never):
        p = np.where(np.broadcast_to(never, p.shape), 0.0, p)
    return p
