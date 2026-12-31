# ABOUTME: API Bulletin 5C3 collapse building blocks: formula factors, regime
# ABOUTME: pressures and limits, axial-stress-equivalent yield, burst with tolerance.
"""API Bulletin 5C3 (6th edition, 1994) collapse and burst, one equation per function.

:func:`digitalmodel.well.tubulars.casing.collapse_pressure` gives the API 5C3
collapse rating of a pipe in one call. This module exposes the separate steps,
so that a design check can show each one and so that tabulated formula factors
(Bulletin 5C3 Tables 1 to 4) can be used in place of the computed ones:

* formula factors A, B, C (Formulas 21 to 23) and F, G (Formulas 26, 27);
* the four regime pressures, yield, plastic, transition and elastic
  (Formulas 1, 3, 5, 7), and the D/t limits between them (Formulas 2, 4, 6);
* collapse under axial stress: the axial-stress-equivalent yield (Formula 8)
  and the equivalent external pressure with internal pressure (Formula 9);
* the axial wall stress from an effective tension;
* internal yield (burst) pressure with a stated wall tolerance (Formula 31).

Units follow the Bulletin: pressures and stresses in psi, lengths in inches,
forces in lbf. The empirical constants of Formulas 7 and 21 to 27 are in psi
and are valid only in psi. The formula factors are computed from the yield
strength given; to reproduce a rating with collapse under axial stress, pass
the axial-stress-equivalent yield ``Ypa`` instead of ``Yp``.

Exception: :func:`fluid_column_pressure` is unit-neutral and returns Pa for
SI input (kg/m3, m, m/s2); divide by 6894.757 for psi before comparing it
with the collapse and burst pressures here, which are in psi.

Conformity is assumed: the formulas, constants and formula numbers were not
checked against the licensed Bulletin or its successor, API TR 5C3, 7th
edition (June 2018).
"""
from __future__ import annotations

import math

from digitalmodel.common import validate as _v
from digitalmodel.well.tubulars.casing import _ELASTIC_K, _collapse_constants, _regime_limits

CODE_REFERENCE = "API Bulletin 5C3, 6th edition (1994)"

__all__ = [
    "formula_factors",
    "transition_factors",
    "yield_collapse_pressure",
    "plastic_collapse_pressure",
    "transition_collapse_pressure",
    "elastic_collapse_pressure",
    "collapse_regime_limits",
    "collapse_pressure_from_factors",
    "pipe_end_areas",
    "axial_stress_from_effective_tension",
    "axial_stress_equivalent_yield",
    "equivalent_external_pressure",
    "burst_pressure",
    "fluid_column_pressure",
]


def formula_factors(yield_psi: float) -> tuple[float, float, float]:
    """Formula factors A, B, C for collapse, API Bulletin 5C3 Formulas (21) to (23).

    ``A = 2.8762 + 0.10679e-5 Yp + 0.21301e-10 Yp^2 - 0.53132e-16 Yp^3``,
    ``B = 0.026233 + 0.50609e-6 Yp``,
    ``C = -465.93 + 0.030867 Yp - 0.10483e-7 Yp^2 + 0.36989e-13 Yp^3``.

    Args:
        yield_psi: Yield strength Yp (or Ypa under axial stress) [psi].

    Returns:
        Tuple (A, B, C); A and B dimensionless, C in psi.
    """
    yield_psi = _v.positive("yield_psi", yield_psi)
    a, b, c, _f, _g = _collapse_constants(yield_psi)
    return a, b, c


def transition_factors(yield_psi: float, a: float, b: float) -> tuple[float, float]:
    """Factors F and G for transition collapse, API Bulletin 5C3 Formulas (26) and (27).

    With ``r = 3(B/A) / (2 + B/A)``::

        F = 46.95e6 r^3 / (Yp (r - B/A) (1 - r)^2)
        G = F B/A

    Args:
        yield_psi: Yield strength used for A and B [psi].
        a:         Formula factor A [-].
        b:         Formula factor B [-].

    Returns:
        Tuple (F, G), both dimensionless.
    """
    _v.positive("yield_psi", yield_psi)
    _v.positive("a", a)
    _v.positive("b", b)
    ba = b / a
    r = 3.0 * ba / (2.0 + ba)
    f = _ELASTIC_K * r ** 3 / (yield_psi * (r - ba) * (1.0 - r) ** 2)
    return f, f * ba


def _dt(d_over_t: float) -> float:
    d_over_t = _v.finite("d_over_t", d_over_t)
    if d_over_t <= 2.0:
        raise ValueError(f"d_over_t must be greater than 2, got {d_over_t}")
    return d_over_t


def yield_collapse_pressure(d_over_t: float, yield_psi: float) -> float:
    """Yield-strength collapse pressure, Formula (1): ``2 Yp (D/t - 1) / (D/t)^2`` [psi]."""
    dt = _dt(d_over_t)
    _v.positive("yield_psi", yield_psi)
    return 2.0 * yield_psi * (dt - 1.0) / dt ** 2


def plastic_collapse_pressure(d_over_t: float, yield_psi: float,
                              a: float, b: float, c: float) -> float:
    """Plastic collapse pressure, Formula (3): ``Yp (A/(D/t) - B) - C`` [psi]."""
    dt = _dt(d_over_t)
    _v.positive("yield_psi", yield_psi)
    return yield_psi * (a / dt - b) - c


def transition_collapse_pressure(d_over_t: float, yield_psi: float,
                                 f: float, g: float) -> float:
    """Transition collapse pressure, Formula (5): ``Yp (F/(D/t) - G)`` [psi]."""
    dt = _dt(d_over_t)
    _v.positive("yield_psi", yield_psi)
    return yield_psi * (f / dt - g)


def elastic_collapse_pressure(d_over_t: float) -> float:
    """Elastic collapse pressure, Formula (7): ``46.95e6 / ((D/t)(D/t - 1)^2)`` [psi]."""
    dt = _dt(d_over_t)
    return _ELASTIC_K / (dt * (dt - 1.0) ** 2)


def collapse_regime_limits(yield_psi: float, a: float, b: float, c: float,
                           f: float, g: float) -> dict[str, float]:
    """D/t limits between the collapse regimes, Formulas (2), (4) and (6).

    Returns:
        Dict with ``yield_plastic`` (D/t)yp, ``plastic_transition`` (D/t)PT
        and ``transition_elastic`` (D/t)TE.
    """
    yp, pt, te = _regime_limits(
        _v.positive("yield_psi", yield_psi), _v.positive("a", a),
        _v.positive("b", b), _v.finite("c", c), _v.positive("f", f),
        _v.positive("g", g),
    )
    return {"yield_plastic": yp, "plastic_transition": pt, "transition_elastic": te}


def collapse_pressure_from_factors(d_over_t: float, yield_psi: float, a: float,
                                   b: float, c: float, f: float, g: float
                                   ) -> tuple[float, str]:
    """Collapse pressure [psi] and regime for given formula factors.

    The regime is chosen by D/t against the limits of
    :func:`collapse_regime_limits`. At a limit the two adjoining formulas give
    the same pressure, so the side taken there does not change the result.
    """
    dt = _dt(d_over_t)
    lim = collapse_regime_limits(yield_psi, a, b, c, f, g)
    if dt <= lim["yield_plastic"]:
        return yield_collapse_pressure(dt, yield_psi), "yield"
    if dt <= lim["plastic_transition"]:
        return plastic_collapse_pressure(dt, yield_psi, a, b, c), "plastic"
    if dt <= lim["transition_elastic"]:
        return transition_collapse_pressure(dt, yield_psi, f, g), "transition"
    return elastic_collapse_pressure(dt), "elastic"


def pipe_end_areas(od: float, wt: float) -> tuple[float, float]:
    """Areas enclosed by the outside and the inside diameter, ``pi/4 D^2`` and ``pi/4 d^2``.

    Any consistent length unit; returns (A_o, A_i) in that unit squared.
    """
    od = _v.positive("od", od)
    wt = _v.positive("wt", wt)
    if 2.0 * wt >= od:
        raise ValueError(f"wt ({wt}) must be less than od / 2 ({od / 2.0})")
    return math.pi / 4.0 * od ** 2, math.pi / 4.0 * (od - 2.0 * wt) ** 2


def axial_stress_from_effective_tension(effective_tension: float, od: float, wt: float,
                                        p_o: float, p_i: float) -> float:
    """Axial wall stress from effective tension: ``(T_eff - (p_o A_o - p_i A_i)) / (A_o - A_i)``.

    The true wall tension is the effective tension minus the pressure end
    terms (Sparks); dividing by the steel area gives the axial stress used in
    Formula (8). Tension positive. Consistent units, e.g. lbf, in and psi.
    """
    _v.finite("effective_tension", effective_tension)
    _v.finite("p_o", p_o)
    _v.finite("p_i", p_i)
    a_o, a_i = pipe_end_areas(od, wt)
    return (effective_tension - (p_o * a_o - p_i * a_i)) / (a_o - a_i)


def axial_stress_equivalent_yield(yield_psi: float, axial_stress_psi: float) -> float:
    """Yield strength of axial stress equivalent grade, Formula (8).

    ``Ypa = (sqrt(1 - 0.75 (Sa/Yp)^2) - 0.5 Sa/Yp) Yp``.

    Applied as written for either sign of ``Sa``: axial compression (negative
    ``Sa``) gives ``Ypa`` above ``Yp``. For the tension-only form with
    compression taken as no change, use
    :func:`digitalmodel.well.tubulars.casing_design.reduced_yield_under_tension`.

    Raises:
        ValueError: If ``|Sa|`` exceeds ``2 Yp / sqrt(3)`` (no real root).
    """
    _v.positive("yield_psi", yield_psi)
    _v.finite("axial_stress_psi", axial_stress_psi)
    ratio = axial_stress_psi / yield_psi
    root = 1.0 - 0.75 * ratio ** 2
    if root < 0.0:
        raise ValueError("axial stress magnitude exceeds 2 Yp / sqrt(3)")
    return (math.sqrt(root) - 0.5 * ratio) * yield_psi


def equivalent_external_pressure(p_o: float, p_i: float, d_over_t: float) -> float:
    """Equivalent external pressure with internal pressure, Formula (9).

    ``Pe = Po - (1 - 2/(D/t)) Pi``, compared with the collapse pressure.
    """
    dt = _dt(d_over_t)
    _v.finite("p_o", p_o)
    _v.finite("p_i", p_i)
    return p_o - (1.0 - 2.0 / dt) * p_i


def burst_pressure(od: float, wt: float, yield_strength: float,
                   wall_tolerance: float = 0.125) -> float:
    """Internal yield pressure, Formula (31): ``2 Yp (1 - tol) t / D``.

    The Bulletin rating uses the 12.5 % API wall tolerance (factor 0.875);
    other tolerances are given as a fraction. Any consistent units.
    """
    od = _v.positive("od", od)
    wt = _v.positive("wt", wt)
    if od <= 2.0 * wt:
        raise ValueError("od must exceed twice wt")
    _v.positive("yield_strength", yield_strength)
    _v.in_range("wall_tolerance", wall_tolerance, 0.0, 1.0, high_inclusive=False)
    return 2.0 * yield_strength * (1.0 - wall_tolerance) * wt / od


def fluid_column_pressure(density: float, height: float, g: float = 9.81,
                          surface_pressure: float = 0.0) -> float:
    """Pressure at the foot of a fluid column: ``rho g h + p_s`` [Pa with SI input]."""
    _v.non_negative("density", density)
    _v.finite("height", height)
    _v.positive("g", g)
    _v.finite("surface_pressure", surface_pressure)
    return density * g * height + surface_pressure
