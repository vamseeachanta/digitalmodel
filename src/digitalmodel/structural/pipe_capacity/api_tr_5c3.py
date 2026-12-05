"""API TR 5C3 minimum collapse pressure of the pipe body, by D/t regime.

Source: API TR 5C3, 1st edition (2008), identical to ISO/TR 10400:2007,
clause 8.4: yield strength collapse Equations (35) and (36), plastic (37) and
(38), transition (39) and (40), elastic (41), with the D/t ranges of
Tables 5 to 8. The factor polynomials are the unrounded US customary forms of
Annex E, Equations (E.21) to (E.23) and (E.26), with Gc = Fc Bc/Ac, so the
four regimes meet at their boundaries. Clause 8.1 states the equations are
valid in US customary units only: D/t is dimensionless and the specified
minimum yield strength and the result are in psi. The polynomials are
tabulated in Tables 5 to 8 for grades from H40 to 180 ksi, so a yield
strength outside 40,000 to 180,000 psi is refused rather than extrapolated;
the same check catches a strength entered in MPa.

The pipe-capacity classes name the 2018 second edition. That edition is not
held, so its clause numbers are not confirmed here; the numbers above are
from the 2007/2008 text.
"""

import math
from numbers import Real
from typing import NamedTuple


FYMN_MIN_PSI = 40_000.0
FYMN_MAX_PSI = 180_000.0


class CollapseFactors(NamedTuple):
    A: float
    B: float
    C: float
    F: float
    G: float
    d_over_t_yp: float
    d_over_t_pt: float
    d_over_t_te: float


class CollapseResult(NamedTuple):
    regime: str
    pressure: float


def _positive_finite(name, value):
    if isinstance(value, bool) or not isinstance(value, Real) or not math.isfinite(value) or value <= 0:
        raise ValueError(f"{name} must be a positive finite number, got {value!r}")
    return float(value)


def collapse_factors(fymn):
    """Return Ac, Bc, Cc, Fc, Gc and the three D/t limits for ``fymn`` in psi."""
    y = _positive_finite("specified minimum yield strength (psi)", fymn)
    if not FYMN_MIN_PSI <= y <= FYMN_MAX_PSI:
        raise ValueError(
            "specified minimum yield strength must be 40,000 to 180,000 psi "
            f"(the grades of Tables 5 to 8, US customary units per clause 8.1), got {fymn!r}"
        )
    a = 2.8762 + 0.10679e-5 * y + 0.21301e-10 * y**2 - 0.53132e-16 * y**3  # (E.21)
    b = 0.026233 + 0.50609e-6 * y  # (E.22)
    c = -465.93 + 0.030867 * y - 0.10483e-7 * y**2 + 0.36989e-13 * y**3  # (E.23)
    ratio = b / a
    q = 3 * ratio / (2 + ratio)
    f = 46.95e6 * q**3 / (y * (q - ratio) * (1 - q) ** 2)  # (E.26)
    g = f * ratio
    b_c = b + c / y
    x_yp = (math.sqrt((a - 2) ** 2 + 8 * b_c) + (a - 2)) / (2 * b_c)  # (36)
    x_pt = y * (a - f) / (c + y * (b - g))  # (38)
    x_te = (2 + ratio) / (3 * ratio)  # (40)
    return CollapseFactors(a, b, c, f, g, x_yp, x_pt, x_te)


def collapse_pressure(d_over_t, fymn):
    """Minimum collapse pressure (psi) and its regime for D/t and ``fymn`` (psi).

    A D/t on a boundary takes the lower regime; the regimes are continuous there.
    """
    x = _positive_finite("D/t", d_over_t)
    if x <= 1:
        raise ValueError(f"D/t must exceed 1, got {d_over_t!r}")
    k = collapse_factors(fymn)
    y = float(fymn)
    if x <= k.d_over_t_yp:
        return CollapseResult("yield", 2 * y * (x - 1) / x**2)  # (35)
    if x <= k.d_over_t_pt:
        return CollapseResult("plastic", y * (k.A / x - k.B) - k.C)  # (37)
    if x <= k.d_over_t_te:
        return CollapseResult("transition", y * (k.F / x - k.G))  # (39)
    return CollapseResult("elastic", 46.95e6 / (x * (x - 1) ** 2))  # (41)


def smys_from_cfg(cfg, pipe_flag):
    """Specified minimum yield strength (psi) from a pipe-capacity configuration."""
    try:
        return cfg[pipe_flag]["Material"]["SMYS"]
    except (KeyError, TypeError):
        raise ValueError(
            f"API TR 5C3 collapse needs {pipe_flag} Material SMYS in psi"
        ) from None
