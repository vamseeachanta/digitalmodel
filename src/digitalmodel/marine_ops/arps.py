# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Shared scalar Arps equations for reservoir fits and field profiles.

Arps, Analysis of Decline Curves (1945), https://doi.org/10.2118/945228-G
Time is in days, nominal initial decline D in 1/day and b in [0, 1].
Rates and volumes use the caller's consistent surface units. Callers validate
inputs. Write x = log(qi/q) to evaluate the rate and its integral continuously
at the exponential (b=0) and harmonic (b=1) limits.
"""

import math
from digitalmodel.marine_ops._checks import non_negative


def _log_decline(days: float, decline: float, b: float) -> float:
    if decline == 0:
        return 0.0
    dt = float(decline) * float(days)
    return dt if b == 0 or b * dt == 0 else math.log1p(b * dt) / b


def arps_rate(qi: float, decline: float, b: float, days: float) -> float:
    """Instantaneous rate qi * exp(-x)."""
    non_negative(qi=qi)
    return qi * math.exp(-_log_decline(days, decline, b))


def arps_cumulative(
    qi: float, decline: float, b: float, days: float, limit: float = 0.0
) -> float:
    """Integrate until elapsed days or the terminal rate, whichever comes first.

    Substituting q = qi * exp(-x) gives dN/dx = qi/D * exp(-(1-b)*x).
    A positive limit caps x without requiring an inverse time calculation.
    A limit at or above qi is reached at t = 0, so the volume is zero (#5980).
    """
    non_negative(qi=qi, limit=limit)
    if qi == 0 or (limit and qi <= limit):
        return 0.0
    x = _log_decline(days, decline, b)
    if x == 0:
        return qi * days
    if limit:
        x = min(x, math.log(qi / limit))
    integral = x if b == 1 else -math.expm1(-(1 - b) * x) / (1 - b)
    return qi * (integral / decline)
