"""API RP 1111 (4th edition, 2009, with the May 2011 errata) wall-sizing terms.

The pressure and buckling checks of API RP 1111 already on main live in
:mod:`digitalmodel.subsea.pipeline.pipeline_pressure` (collapse, propagating
buckle, combined bending) and
:mod:`digitalmodel.subsea.pipeline.pipeline_pressure_workflow` (burst). This
module adds the remaining terms of a wall-thickness sizing, each as one
equation, so that a sizing can be shown step by step:

* yield pressure at collapse ``p_y`` (Section 4.3.2.1);
* hydrostatic test pressure and the burst-test limit ``f_d f_e f_t p_b``
  (Section 4.3.1, Equation (3));
* design and incidental pressure limits from the test pressure (Section 4.3.1);
* yield tension and the longitudinal load ratio ``T_eff / T_y`` (Section 4.3.1.1);
* the combined-load root of Equation (8) for a given burst pressure;
* the buckling strain in pure bending and the allowable bending strain of
  Equation (13) solved for the strain, with the errata collapse factor
  ``f_c = f_o / g(delta)``.

Units: pressures and stresses in MPa, lengths in metres, forces in N.
"""
from __future__ import annotations

import math

from digitalmodel.common import validate as _v

CODE_REFERENCE = "API RP 1111, 4th edition (2009), errata May 2011"

#: Hydrostatic test pressure factor on the design pressure, Section 4.3.1.
TEST_PRESSURE_FACTOR: float = 1.25
#: Design pressure at most this fraction of the test pressure, Section 4.3.1.
DESIGN_TO_TEST_RATIO: float = 0.80
#: Incidental overpressure at most this fraction of the test pressure, Section 4.3.1.
INCIDENTAL_TO_TEST_RATIO: float = 0.90
#: Effective tension limit as a fraction of the yield tension, Section 4.3.1.1.
LONGITUDINAL_LOAD_LIMIT: float = 0.60

__all__ = [
    "api_yield_collapse_pressure",
    "api_hydrotest_pressure",
    "api_burst_test_limit",
    "api_pressure_limits_from_test",
    "api_yield_tension",
    "api_longitudinal_load_ratio",
    "api_combined_load_root",
    "api_bending_buckling_strain",
    "api_errata_collapse_factor",
    "api_bending_strain_limit",
]


def _pipe(D: float, t: float) -> None:
    _v.positive("D", D)
    _v.positive("t", t)
    if 2.0 * t >= D:
        raise ValueError(f"t must be less than D/2, got t={t}, D={D}")


def api_yield_collapse_pressure(D: float, t: float, SMYS: float) -> float:
    """Yield pressure at collapse, ``p_y = 2 SMYS t / D`` [MPa], API RP 1111 Section 4.3.2.1."""
    _pipe(D, t)
    _v.positive("SMYS", SMYS)
    return 2.0 * SMYS * (t / D)


def api_hydrotest_pressure(p_design: float, factor: float = TEST_PRESSURE_FACTOR) -> float:
    """Hydrostatic test pressure ``p_t = factor * p_d`` (1.25 by default), Section 4.3.1."""
    _v.non_negative("p_design", p_design)
    _v.positive("factor", factor)
    return factor * p_design


def api_burst_test_limit(p_b: float, f_d: float = 0.90, f_e: float = 1.0,
                         f_t: float = 1.0) -> float:
    """Right-hand side of Equation (3), ``f_d f_e f_t p_b`` [MPa].

    The test pressure ``p_t`` must not exceed it.

    Args:
        p_b: Specified minimum burst pressure [MPa].
        f_d: Internal pressure design factor (0.90 pipelines, 0.75 risers).
        f_e: Longitudinal weld joint factor.
        f_t: Temperature derating factor.
    """
    _v.positive("p_b", p_b)
    for name, value in (("f_d", f_d), ("f_e", f_e), ("f_t", f_t)):
        _v.in_range(name, value, 0.0, 1.0, low_inclusive=False)
    return f_d * f_e * f_t * p_b


def api_pressure_limits_from_test(p_test: float) -> dict[str, float]:
    """Highest design and incidental pressure for a test pressure, Section 4.3.1.

    Returns:
        Dict with ``design`` = 0.80 p_t and ``incidental`` = 0.90 p_t [MPa].
    """
    _v.non_negative("p_test", p_test)
    return {
        "design": DESIGN_TO_TEST_RATIO * p_test,
        "incidental": INCIDENTAL_TO_TEST_RATIO * p_test,
    }


def api_yield_tension(D: float, t: float, SMYS: float) -> float:
    """Yield tension ``T_y = SMYS * pi/4 (D^2 - (D - 2t)^2)`` [N] with SMYS in MPa and D, t in m."""
    _pipe(D, t)
    _v.positive("SMYS", SMYS)
    area = math.pi / 4.0 * (D ** 2 - (D - 2.0 * t) ** 2)
    return SMYS * 1.0e6 * area


def api_longitudinal_load_ratio(T_eff: float, D: float, t: float, SMYS: float) -> float:
    """Ratio ``T_eff / T_y`` of Section 4.3.1.1; the limit is 0.60.

    Args:
        T_eff: Effective tension [N].
        D:     Outside diameter [m].
        t:     Wall thickness [m].
        SMYS:  Specified minimum yield strength [MPa].
    """
    _v.finite("T_eff", T_eff)
    return T_eff / api_yield_tension(D, t, SMYS)


def api_combined_load_root(p_i: float, p_o: float, p_b: float,
                           T_eff: float, T_y: float) -> float:
    """Left-hand side of Equation (8), ``sqrt(((p_i - p_o)/p_b)^2 + (T_eff/T_y)^2)``.

    Limit 0.90 for operational loads and 0.96 for extreme and hydrotest loads.
    The burst pressure ``p_b`` is passed in, so any burst formula of Section
    4.3.1 can be used. Pressures in one unit, tensions in one unit.
    """
    for name, value in (("p_i", p_i), ("p_o", p_o), ("T_eff", T_eff)):
        _v.finite(name, value)
    _v.positive("p_b", p_b)
    _v.positive("T_y", T_y)
    return math.sqrt(((p_i - p_o) / p_b) ** 2 + (T_eff / T_y) ** 2)


def api_bending_buckling_strain(D: float, t: float) -> float:
    """Buckling strain under pure bending, ``epsilon_b = t / (2 D)``, Section 4.3.2.2."""
    _pipe(D, t)
    return t / 2.0 / D


def api_errata_collapse_factor(f_o: float, g_delta: float) -> float:
    """Collapse factor of Equation (13) per the May 2011 errata, ``f_c = f_o / g(delta)``.

    Args:
        f_o:     Collapse factor, 0.7 seamless or ERW, 0.6 cold-expanded DSAW.
        g_delta: Collapse reduction factor ``1 / (1 + 20 delta)``.
    """
    _v.positive("f_o", f_o)
    _v.in_range("g_delta", g_delta, 0.0, 1.0, low_inclusive=False)
    return f_o / g_delta


def api_bending_strain_limit(epsilon_b: float, p_o: float, p_i: float, p_c: float,
                             f_c: float, g_delta: float) -> float:
    """Bending strain at which Equation (13) is met with equality.

    ``epsilon = epsilon_b (g(delta) - (p_o - p_i) / (f_c p_c))``

    No bending safety factor is applied; divide by ``f_1`` (Equation (14)) for
    the allowable strain. A negative result means pressure alone exceeds the
    limit. :func:`digitalmodel.subsea.pipeline.api_rp_1111_installation.slay_allowable_bending_strain`
    gives the same with the printed 2009 factor and default material.

    Args:
        epsilon_b: Buckling strain under pure bending [-].
        p_o:       External pressure [MPa].
        p_i:       Internal pressure [MPa].
        p_c:       Collapse pressure [MPa].
        f_c:       Collapse factor for combined pressure and bending [-].
        g_delta:   Collapse reduction factor [-].
    """
    _v.positive("epsilon_b", epsilon_b)
    _v.finite("p_o", p_o)
    _v.finite("p_i", p_i)
    _v.positive("p_c", p_c)
    _v.positive("f_c", f_c)
    _v.in_range("g_delta", g_delta, 0.0, 1.0, low_inclusive=False)
    return epsilon_b * (g_delta - (p_o - p_i) / f_c / p_c)
