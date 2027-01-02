"""
DNV RP F105 Section 3.3 — Weibull current profile fitting.

Fits a piecewise Weibull distribution to current speed vs exceedance
probability data, then extrapolates to arbitrary return periods.

The method fits two Weibull tails (upper and lower) from the provided
current–exceedance pairs and uses monotonic piecewise cubic interpolation
(PCHIP) for intermediate probabilities.

Weibull exceedance model:
    P(U > u) = exp(−(u/a)^k)
    → k = ln(ln(P2)/ln(P1)) / ln(U2/U1)
    → U(P) = U_ref × (ln(P) / ln(P_ref))^(1/k)

where P is the exceedance probability and U is the current speed.

Reference: DNV-RP-F105, Free Spanning Pipelines, Section 3.3 (2006/2017).
"""
from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Sequence

import numpy as np
from scipy.interpolate import PchipInterpolator


@dataclass
class WeibullFitResult:
    """Output of ``fit_weibull_current``.

    Attributes
    ----------
    k_upper : float
        Weibull shape parameter fitted to the two highest current speeds.
    k_lower : float
        Weibull shape parameter fitted to the two lowest current speeds.
    current_speeds : list[float]
        Input current speeds [m/s].
    exceedance_probs : list[float]
        Input exceedance probabilities.
    """
    k_upper: float
    k_lower: float
    current_speeds: list[float]
    exceedance_probs: list[float]


def fit_weibull_current(
    exceedance_probs: Sequence[float],
    current_speeds: Sequence[float],
) -> WeibullFitResult:
    """Fit piecewise Weibull to current speed vs exceedance probability.

    Parameters
    ----------
    exceedance_probs
        Exceedance probabilities corresponding to each current speed.
        P(U > u_i) — nonzero values must be finite and strictly between 0 and 1.
        Zero-exceedance rows are excluded from the fit.
    current_speeds
        Current speeds [m/s] at each probability level.

    Returns
    -------
    WeibullFitResult
        Fitted Weibull parameters for upper and lower tails.

    Raises
    ------
    ValueError
        If fewer than 2 positive-exceedance data points remain, lengths differ,
        nonzero probabilities are outside (0, 1), or either tail has tied probabilities.
    """
    probs = list(exceedance_probs)
    speeds = list(current_speeds)

    if len(probs) != len(speeds):
        raise ValueError(
            f"Length mismatch: {len(probs)} probabilities vs "
            f"{len(speeds)} current speeds."
        )

    # Zero exceedance can result from rounding 1 - cumulative occurrence.
    # Preserve its exclusion while rejecting invalid nonzero observations.
    if any(p != 0 and (not math.isfinite(p) or not 0 < p < 1) for p in probs):
        raise ValueError("Nonzero exceedance probabilities must be finite and in (0, 1).")

    if any(not math.isfinite(s) or s <= 0 for s in speeds):
        raise ValueError("Current speeds must be finite and positive")
    valid = sorted((s, p) for s, p in zip(speeds, probs) if p > 0)
    if len(valid) < 2:
        raise ValueError("At least 2 data points with P > 0 required for Weibull fit.")
    for (s1, p1), (s2, p2) in zip(valid, valid[1:]):
        if s1 == s2 or p2 > p1:
            raise ValueError("Distinct speeds require nonincreasing exceedance probabilities")
    speeds = [v[0] for v in valid]
    probs = [v[1] for v in valid]

    # Upper tail: two highest current speeds
    idx_max = int(np.argmax(speeds))
    u_max = speeds[idx_max]
    p_max = probs[idx_max]

    remaining = [(s, p) for i, (s, p) in enumerate(zip(speeds, probs))
                 if i != idx_max]
    u_max2, p_max2 = max(remaining, key=lambda x: x[0])

    if p_max == p_max2:
        raise ValueError("Upper tail requires distinct exceedance probabilities.")

    k_upper = (
        math.log(math.log(p_max2) / math.log(p_max))
        / math.log(u_max2 / u_max)
    )

    # Lower tail: two lowest current speeds
    idx_min = int(np.argmin(speeds))
    u_min = speeds[idx_min]
    p_min = probs[idx_min]

    remaining2 = [(s, p) for i, (s, p) in enumerate(zip(speeds, probs))
                  if i != idx_min]
    u_min2, p_min2 = min(remaining2, key=lambda x: x[0])

    if p_min == p_min2:
        raise ValueError("Lower tail requires distinct exceedance probabilities.")

    k_lower = (
        math.log(math.log(p_min2) / math.log(p_min))
        / math.log(u_min2 / u_min)
    )

    return WeibullFitResult(
        k_upper=k_upper,
        k_lower=k_lower,
        current_speeds=speeds,
        exceedance_probs=probs,
    )


def extrapolate_current(
    exceedance_probs: Sequence[float],
    current_speeds: Sequence[float],
    target_probs: float | Sequence[float],
) -> float | list[float]:
    """Extrapolate current speed(s) at target exceedance probability(ies).

    Uses a piecewise Weibull fit:
    - Upper tail (beyond max current): Weibull extrapolation from 2 highest points
    - Lower tail (beyond min current): Weibull extrapolation from 2 lowest points
    - Intermediate: PCHIP monotonic interpolation in log-probability space

    An exact match returns the observed speed. If a probability occurs more
    than once, its highest speed is used for exact matches and as its PCHIP knot.
    This deliberate design-side convention retains the upper speed of a flat
    exceedance segment to avoid understating current at that probability;
    it differs from the usual lowest-speed generalized-inverse quantile.
    Repeated probabilities at either fitted tail are rejected because two
    equal exceedances cannot identify a nonzero Weibull shape.

    Parameters
    ----------
    exceedance_probs
        Exceedance probabilities at known current speeds.
    current_speeds
        Known current speeds [m/s].
    target_probs
        Exceedance probability(ies) at which to evaluate current speed.
        Single float or array-like.

    Returns
    -------
    float or list[float]
        Extrapolated current speed(s) [m/s].

    Example
    -------
    100-year return period current from hourly occurrence data::

        # Currents with cumulative probabilities (not exceedance)
        cum_probs = [0.80, 0.90, 0.95, 0.99, 1.00]
        speeds = [0.04, 0.20, 0.40, 0.60, 1.00]
        # Exceedance = 1 - cumulative
        exc_probs = [1 - p for p in cum_probs]

        # 100-year exceedance for 24-hr duration:
        p_100yr = 24 / (24 * 365.25 * 100)
        u_100yr = extrapolate_current(exc_probs, speeds, p_100yr)
    """
    probs = list(exceedance_probs)
    speeds = list(current_speeds)

    scalar_input = isinstance(target_probs, (int, float))
    if scalar_input:
        targets = [float(target_probs)]
    else:
        targets = [float(t) for t in target_probs]

    # Validate target probabilities before any computation
    for p_target in targets:
        if not 0 < p_target < 1:
            raise ValueError(
                f"Target probability {p_target} must be in (0, 1)."
            )

    # Validate and fit before filtering so invalid observations are not hidden.
    fit = fit_weibull_current(probs, speeds)

    # Filter out zero-exceedance entries (same as fit_weibull_current)
    valid = [(s, p) for s, p in zip(speeds, probs) if p > 0]
    if len(valid) < 2:
        raise ValueError("At least 2 data points with P > 0 required.")
    speeds = [v[0] for v in valid]
    probs = [v[1] for v in valid]

    # Identify upper and lower reference points
    idx_max = int(np.argmax(speeds))
    u_max = speeds[idx_max]
    p_max = probs[idx_max]

    remaining = [(s, p) for i, (s, p) in enumerate(zip(speeds, probs))
                 if i != idx_max]
    _, p_max2 = max(remaining, key=lambda x: x[0])

    idx_min = int(np.argmin(speeds))
    u_min = speeds[idx_min]
    p_min = probs[idx_min]

    remaining2 = [(s, p) for i, (s, p) in enumerate(zip(speeds, probs))
                  if i != idx_min]
    _, p_min2 = min(remaining2, key=lambda x: x[0])

    observed = {}
    for speed, prob in valid:
        observed[prob] = max(speed, observed.get(prob, speed))

    # Two or three observations are fully covered by the two Weibull tails.
    interp = None
    if len(speeds) > 3 and any(
        p_max2 < p < p_min2 and p not in observed for p in targets
    ):
        interior = sorted(p for p in observed if p_max2 <= p <= p_min2)
        interp = PchipInterpolator(
            [math.log(p) for p in interior], [observed[p] for p in interior]
        )

    results = []
    for p_target in targets:
        if p_target in observed:
            u = float(observed[p_target])
        elif p_target <= p_max2:
            # Upper tail: extrapolate using Weibull from highest 2 points
            u = u_max * (math.log(p_target) / math.log(p_max)) ** (
                1.0 / fit.k_upper
            )
        elif interp is not None and p_target < p_min2:
            u = float(interp(math.log(p_target)))
        else:
            # Lower tail: extrapolate using Weibull from lowest 2 points
            u = u_min * (math.log(p_target) / math.log(p_min)) ** (
                1.0 / fit.k_lower
            )
        results.append(u)

    if scalar_input:
        return results[0]
    return results
