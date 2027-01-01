# ABOUTME: Closed-form burst limits (API, Barlow, Lame, Tresca, von Mises, Hill)
# ABOUTME: side by side, and ovality collapse by Timoshenko and Tamano.
"""Alternative tubular burst limits and ovality collapse (screening).

:func:`burst_limits` sets the API internal-yield rating beside thin-wall,
thick-wall first-yield and full-plastic (limit-load) burst pressures, each
with its basis label. :func:`timoshenko_collapse` and :func:`tamano_collapse`
give collapse with initial ovality, eccentricity and residual stress.

Units: pressures and stresses in psi, lengths in inches, forces in lbf. The
inputs are taken in psi and lbf only; the legacy workbook's unit guessing
(values under 1000 read as ksi or kips) is not ported, because it breaks for
a negative residual stress in psi.

Axial load enters collapse once, through the API axial-stress-equivalent
yield ``Ypa`` (assumed API Bulletin 5C3, 6th edition (1994), Formula 8,
:func:`~digitalmodel.well.tubulars.api_5c3_collapse.axial_stress_equivalent_yield`):
pass ``Ypa`` as ``yield_psi``. The legacy Timoshenko macro misspelt its axial
argument, so its axial correction never ran; that defect is not ported.

Empirical vendor and operator collapse correlations in the legacy workbook
are out of scope; their sources are not established.

References (editions and coefficients not confirmed against the publications):

* Timoshenko, S.P. and Gere, J.M., *Theory of Elastic Stability*, 2nd ed.
  (1961): ring with initial ovality.
* Hill, R., *The Mathematical Theory of Plasticity* (1950): thick-cylinder
  limit pressure.
* Lame thick-cylinder solution, e.g. Timoshenko, *Strength of Materials*,
  part II.
* Tamano et al., Nippon Steel Technical Report No. 26 (July 1985), as
  reported by DEA-130, Sec. 8.2.7.4 and reference 7 (coefficients 1.47,
  0.0808, 0.00114, 0.1412).
* API TR 5C3 / ISO 10400: API burst row.
"""
from __future__ import annotations

import math

from digitalmodel.common.validate import finite, in_range, non_negative, positive
from digitalmodel.well.tubulars.casing import internal_yield_pressure

E_PSI = 30.0e6
POISSON = 0.3


def _check_pipe(od: float, wt: float, yield_psi: float) -> None:
    positive("od", od)
    positive("wt", wt)
    positive("yield_psi", yield_psi)
    if not od > 2.0 * wt:
        raise ValueError(f"od must exceed 2*wt, got od={od!r}, wt={wt!r}")


def axial_wall_stress(od: float, wt: float, axial_lbf: float) -> float:
    """Axial wall stress ``Fa / [pi/4 (D^2 - (D - 2t)^2)]``, psi."""
    _check_pipe(od, wt, 1.0)
    finite("axial_lbf", axial_lbf)
    return axial_lbf / (math.pi / 4.0 * (od ** 2 - (od - 2.0 * wt) ** 2))


def burst_limits(
    od: float,
    wt: float,
    yield_psi: float,
    uts_psi: float | None = None,
    axial_lbf: float = 0.0,
) -> dict[str, dict[str, object]]:
    """Burst pressures by eleven closed-form limits, psi, with basis labels.

    With ``x = D/t``, ``ro = D/2``, ``ri = ro - t`` and ``k = ro/ri``. Returns
    ``{row: {"pressure_psi": float, "basis": str}}``. ``uts_psi`` defaults to
    ``yield_psi`` in the thin-wall rupture row. ``axial_lbf`` (tension
    positive) is used by the plastic-failure row only. A single upper pressure
    limit requires the wall to be within yield at zero pressure.
    """
    _check_pipe(od, wt, yield_psi)
    finite("axial_lbf", axial_lbf)
    su = yield_psi if uts_psi is None else uts_psi
    positive("uts_psi", su)
    if su < yield_psi:
        raise ValueError(f"uts_psi must be >= yield_psi, got {su!r} < {yield_psi!r}")
    sy = float(yield_psi)
    x = od / wt
    ro = od / 2.0
    ri = ro - wt
    k = ro / ri
    area = math.pi * (ro ** 2 - ri ** 2)
    if abs(axial_lbf) > area * sy:
        raise ValueError("axial load exceeds the plastic capacity of the wall")
    beta = ri ** 2 * math.log(ri / ro) / (ro ** 2 - ri ** 2)
    a = beta ** 2 + 0.75
    b = 2.0 * axial_lbf * beta / area
    c = (axial_lbf / area) ** 2 - sy ** 2
    disc = b ** 2 - 4.0 * a * c
    plastic_axial = (-b + math.sqrt(disc)) * math.log(ri / ro) / (-2.0 * a)

    rows = {
        "api": (internal_yield_pressure(od, wt, sy),
                "API 5C3 internal yield, 0.875 wall tolerance"),
        "barlow_od": (2.0 * sy * wt / od, "Barlow thin wall on OD, membrane"),
        "thin_wall_id": (2.0 * sy * wt / (od - 2.0 * wt), "thin wall on ID, membrane"),
        "thin_wall_rupture": (2.0 * su * wt / (od - 2.0 * wt),
                              "thin wall on ID at ultimate strength"),
        "lame_hoop_first_yield": (2.0 * sy * (x - 1.0) / (x ** 2 - 2.0 * x + 2.0),
                                  "Lame thick wall, max hoop = yield"),
        "tresca_first_yield": (2.0 * sy * (x - 1.0) / x ** 2,
                               "Tresca thick wall, first yield at bore"),
        "von_mises_capped_end": (4.0 / math.sqrt(3.0) * sy * (x - 1.0) / x ** 2,
                                 "von Mises thick wall first yield, capped end"),
        "von_mises_open_end": (sy * (k ** 2 - 1.0) / math.sqrt(3.0 * k ** 4 + 1.0),
                               "von Mises thick wall first yield, open end"),
        "tresca_full_plastic": (sy * math.log(k), "Tresca full plastic, limit load"),
        "hill_full_plastic": (2.0 / math.sqrt(3.0) * sy * math.log(k),
                              "Hill von Mises full plastic, closed end"),
        "plastic_failure_axial": (plastic_axial,
                                  "von Mises full plastic with axial load"),
    }
    return {name: {"pressure_psi": p, "basis": basis} for name, (p, basis) in rows.items()}


def _check_collapse(
    d_over_t: float, yield_psi: float, ovality_pct: float, nu: float,
) -> tuple[float, float, float, float]:
    """Require D/t > 2, positive yield, nonnegative ovality and -1 < nu < 0.5."""
    ovality_pct = non_negative("ovality_pct", ovality_pct)
    nu = in_range("nu", nu, -1.0, 0.5, low_inclusive=False, high_inclusive=False)
    yield_psi = positive("yield_psi", yield_psi)
    d_over_t = finite("d_over_t", d_over_t)
    if not d_over_t > 2.0:
        raise ValueError(f"d_over_t must exceed 2, got {d_over_t!r}")
    return d_over_t, yield_psi, ovality_pct, nu


def timoshenko_collapse(
    d_over_t: float,
    yield_psi: float,
    ovality_pct: float,
    E: float = E_PSI,
    nu: float = POISSON,
) -> float:
    """Timoshenko ring collapse with initial ovality, psi.

    ``Py = 2 Ypa / x`` and ``Pe = 2E / ((1 - nu^2) x^3)`` with ``x = D/t``;
    ``P = (r - sqrt(r^2 - 4 Py Pe)) / 2`` with
    ``r = Py + Pe (1 + 1.5 (ovality_pct/100) x)``, the smaller root of
    ``P^2 - r P + Py Pe = 0``. ``ovality_pct`` is ``(Dmax - Dmin)/Dmean`` in %.
    ``yield_psi`` is the axial-stress-equivalent yield ``Ypa``.
    """
    x, yield_psi, ovality_pct, nu = _check_collapse(d_over_t, yield_psi, ovality_pct, nu)
    E = positive("E", E)
    py = 2.0 * yield_psi / x
    pe = 2.0 * E / ((1.0 - nu ** 2) * x ** 3)
    if ovality_pct == 0:
        return min(py, pe)
    r = py + pe * (1.0 + 1.5 * ovality_pct / 100.0 * x)
    return 0.5 * (r - math.sqrt(r ** 2 - 4.0 * py * pe))


def tamano_collapse(
    d_over_t: float,
    yield_psi: float,
    ovality_pct: float,
    eccentricity_pct: float,
    residual_stress_psi: float,
    E: float = E_PSI,
    nu: float = POISSON,
) -> float:
    """Tamano empirical collapse with ovality, eccentricity and residual stress, psi.

    ``Peo = 2E / ((1 - nu^2) x (x - 1)^2)``,
    ``Pgo = 2 Ypa (x - 1)/x^2 (1 + 1.47/(x - 1))``,
    ``H = 0.0808 ovality + 0.00114 eccentricity - 0.1412 sr/Ypa`` (percent
    inputs; ``sr`` negative in compression), and
    ``P = (Peo + Pgo)/2 - sqrt((Peo - Pgo)^2/4 + Peo Pgo H)``.
    ``yield_psi`` is the axial-stress-equivalent yield ``Ypa``.
    A real, nonnegative pressure requires a nonnegative radicand and H <= 1.
    """
    x, yield_psi, ovality_pct, nu = _check_collapse(d_over_t, yield_psi, ovality_pct, nu)
    eccentricity_pct = non_negative("eccentricity_pct", eccentricity_pct)
    residual_stress_psi = finite("residual_stress_psi", residual_stress_psi)
    E = positive("E", E)
    peo = 2.0 * E / ((1.0 - nu ** 2) * x * (x - 1.0) ** 2)
    pgo = 2.0 * yield_psi * (x - 1.0) / x ** 2 * (1.0 + 1.47 / (x - 1.0))
    h = (0.0808 * ovality_pct + 0.00114 * eccentricity_pct
         - 0.1412 * residual_stress_psi / yield_psi)
    radicand = 0.25 * (peo - pgo) ** 2 + peo * pgo * h
    if radicand < 0 or h > 1:
        raise ValueError("Tamano inputs give no real nonnegative collapse pressure")
    # Rationalize the smaller root to retain zero capacity at H = 1.
    return peo * pgo * (1 - h) / (0.5 * (peo + pgo) + math.sqrt(radicand))
