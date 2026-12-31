# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Frequency-grid-independent JONSWAP energy normalisation.

Shape coefficients: SIMA public documentation, SIMO / Modelling / Environment /
Waves / JONSWAP Spectra, section 1 (accessed 2026-10-22):
https://simasite.azurewebsites.net/docs/latest/simo/modelling/environment/waves/Jonswap.html

Derivation and numerical bounds: docs/domains/installation/jonswap-normalisation.md.
"""

from functools import lru_cache
import math

import numpy as np

from digitalmodel.common.validate import positive

_trapezoid = getattr(np, "trapezoid", None) or np.trapz


@lru_cache(typed=True)
def normalising_factor(gamma: float) -> float:
    """Return the multiplier that preserves Hs²/16 for the full spectrum.

    For x=omega/wp, q(x)=5*x^-5*exp(-5/(4*x^4)) has integral 1.
    Hence C_gamma = 1 / (1 + integral(q*(gamma**a-1))). Integrating
    only the enhancement excess preserves the analytical unenhanced tail exactly.
    The caller's frequency grid is never used to normalise the spectrum.

    Numerical qualification covers 1 <= gamma <= 7 (issue #2543).
    """
    gamma = positive("gamma", gamma)
    # Numerical mesh: step=1/2048, with the sigma transition at a node.
    # On [0.5, 2], discarded enhancement is below 2e-11 for gamma<=7;
    # see the derivation and independent Simpson check in the basis document.
    x = np.linspace(0.5, 2.0, 3073)
    # SIMA section 1: sigma_a=0.07, sigma_b=0.09, beta=5/4.
    sigma = np.where(x <= 1.0, 0.07, 0.09)
    a = np.exp(-0.5 * ((x - 1.0) / sigma) ** 2)
    q = 5.0 * x**-5 * np.exp(-1.25 / x**4)
    excess = q * np.expm1(math.log(gamma) * a)
    return float(1.0 / (1.0 + _trapezoid(excess, x)))


# Pierson-Moskowitz limit (gamma=1): for q(x) above, integral(q) = 1 and
# integral(x**2*q) = sqrt(5*pi)/2, so Tz/Tp = sqrt(1/(sqrt(5*pi)/2))
# = (5*pi/4)**(-1/4) = 0.710371 with Tz = 2*pi*sqrt(m0/m2) (angular moments).
PM_TZ_TO_TP = (5.0 * math.pi / 4.0) ** -0.25


@lru_cache
def zero_crossing_to_peak_period(gamma: float) -> float:
    """Return Tz/Tp of the full JONSWAP shape (SIMA section 1, sigma 0.07/0.09).

    Tz = 2*pi*sqrt(m0/m2) with angular moments, so with x = omega/wp,
    Tz/Tp = sqrt(M0/M2), M_n = integral(x**n*q(x)*gamma**a(x), x=0..inf).
    The unenhanced parts are analytical (1 and sqrt(5*pi)/2); only the
    enhancement excess is integrated, adaptively, split at the peak.
    The ratio does not depend on Hs or on the energy normalisation.
    """
    from scipy.integrate import quad

    if not (math.isfinite(gamma) and gamma > 0):
        raise ValueError("gamma must be finite and positive")
    log_gamma = math.log(gamma)

    def excess(x: float, order: int) -> float:
        if x <= 0.0:
            return 0.0
        sigma = 0.07 if x <= 1.0 else 0.09
        a = math.exp(-0.5 * ((x - 1.0) / sigma) ** 2)
        return x ** (order - 5) * 5.0 * math.exp(-1.25 / x**4) * math.expm1(log_gamma * a)

    def integral(order: int) -> float:
        options = dict(args=(order,), limit=200, epsabs=0.0, epsrel=1e-12)
        return quad(excess, 0.0, 1.0, **options)[0] + quad(excess, 1.0, math.inf, **options)[0]

    m0 = 1.0 + integral(0)
    m2 = math.sqrt(5.0 * math.pi) / 2.0 + integral(2)
    return math.sqrt(m0 / m2)
