"""Riser pipe mechanical design steps to DNV-OS-F201 (2010), LRFD format.

Supplements the combined-loading resistances in
``digitalmodel.structural.pipe_capacity.custom.DNV_OS_F201.dnv_os_f201_lrfd_wsd``
(``yield_strength``, ``tensile_strength``, ``bursting_resistance``,
``flow_stress_coefficient``, ``plastic_moment_resistance``,
``plastic_axial_resistance``, ``combined_loading_*``, ``factored_load_effect``)
and the collapse and propagation pressures in
``digitalmodel.code_checks.dnv_os_f101`` with the remaining steps of a riser
wall check:

* wall thicknesses ``t1`` and ``t2`` (DNV-OS-F201 Sec. 5 C200);
* the material strength factor ``alpha_U`` (Sec. 5 C304) and the fabrication
  factor ``alpha_fab`` (Sec. 5 C305);
* temperature de-rating read from a user-supplied piecewise-linear curve
  (Sec. 5 C303 gives guidance curves; supply the curve for the material);
* local internal pressure from two reference points and external hydrostatic
  pressure;
* the closed-form root of the collapse cubic given in DNV-OS-F101 (2013)
  Sec. 13 E700, including its intermediate terms;
* LRFD utilisations for pressure containment (Eq. 5.14), system collapse
  (Eq. 5.17) and propagating buckling (Eq. 5.22);
* the flow-stress coefficient ``alpha_c`` capped at 1.20.

All functions are unit-consistent: pass lengths, stresses and pressures in one
system (for example mm and MPa). No unit conversion is done here.
"""

from __future__ import annotations

import math
from collections.abc import Sequence
from dataclasses import dataclass

from digitalmodel.common.inputs import require_inputs
from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F201.dnv_os_f201_lrfd_wsd import (
    factored_load_effect,
    flow_stress_coefficient,
)

#: Fabrication factor alpha_fab by pipe manufacturing process
#: (DNV-OS-F201 Sec. 5 C305 / DNV-OS-F101 Table 5-7).
FABRICATION_FACTOR: dict[str, float] = {"seamless": 1.0, "uo_tro_trb": 0.925, "uoe": 0.85}

#: Upper bound applied to the flow-stress coefficient alpha_c before Mk and Tk.
FLOW_STRESS_COEFFICIENT_CAP = 1.2


def material_strength_factor(supplementary_requirement_u: bool) -> float:
    """Material strength factor ``alpha_U`` (DNV-OS-F201 Sec. 5 C304).

    1.00 when the line pipe meets supplementary requirement U, otherwise 0.96.
    """
    if not isinstance(supplementary_requirement_u, bool):
        raise ValueError("supplementary_requirement_u must be boolean")
    return 1.0 if supplementary_requirement_u else 0.96


def outer_diameter_from_bore(inner_diameter: float, nominal_wall: float) -> float:
    """Outer diameter of a pipe specified by its bore: ``D = ID + 2 t_nom``."""
    require_inputs(inner_diameter=(inner_diameter, "positive"),
                   nominal_wall=(nominal_wall, "positive"))
    return inner_diameter + nominal_wall + nominal_wall


def wall_thickness_t1(
    nominal_wall: float,
    fabrication_tolerance: float,
    corrosion_allowance: float,
    *,
    tolerance_is_fraction: bool,
) -> float:
    """Pressure-containment wall ``t1 = t_nom - t_fab - t_corr`` (Sec. 5 C200).

    ``fabrication_tolerance`` is either an absolute thickness (welded pipe) or,
    with ``tolerance_is_fraction=True``, a fraction of the nominal wall
    (seamless pipe, e.g. 0.10 for 10 %). Pass ``corrosion_allowance=0`` for
    mill and system pressure tests where corrosion is not deducted.
    """
    require_inputs(nominal_wall=(nominal_wall, "positive"),
                   fabrication_tolerance=(fabrication_tolerance, "nonnegative"),
                   corrosion_allowance=(corrosion_allowance, "nonnegative"))
    if tolerance_is_fraction:
        reduced = nominal_wall * (1.0 - fabrication_tolerance)
    else:
        reduced = nominal_wall - fabrication_tolerance
    t1 = reduced - corrosion_allowance
    if t1 <= 0.0:
        raise ValueError("wall thickness t1 must stay positive")
    return t1


def wall_thickness_t2(nominal_wall: float, corrosion_allowance: float) -> float:
    """Wall for extreme-load resistances ``t2 = t_nom - t_corr`` (Sec. 5 C200).

    Pass ``corrosion_allowance=0`` for installation and system pressure test.
    """
    require_inputs(nominal_wall=(nominal_wall, "positive"),
                   corrosion_allowance=(corrosion_allowance, "nonnegative"))
    t2 = nominal_wall - corrosion_allowance
    if t2 <= 0.0:
        raise ValueError("wall thickness t2 must stay positive")
    return t2


def derating_from_curve(
    temperature: float, temperatures: Sequence[float], deratings: Sequence[float]
) -> float:
    """Strength de-rating at ``temperature`` from a piecewise-linear curve.

    ``temperatures`` must increase. Below the first point the first de-rating
    applies; between points the segment line is used; above the last point the
    last segment is extended. The curve itself (for example the guidance in
    DNV-OS-F201 Sec. 5 C303 / DNV-OS-F101 Fig. 5-2) is an input.
    """
    xs = [float(x) for x in temperatures]
    ys = [float(y) for y in deratings]
    if len(xs) != len(ys) or len(xs) < 2:
        raise ValueError("curve needs at least two matching points")
    if any(b <= a for a, b in zip(xs, xs[1:])):
        raise ValueError("curve temperatures must increase")
    require_inputs(temperature=(temperature, "finite"), deratings=(ys, "finite"))
    if temperature <= xs[0]:
        return ys[0]
    for i in range(1, len(xs)):
        if temperature <= xs[i] or i == len(xs) - 1:
            slope = (ys[i] - ys[i - 1]) / (xs[i] - xs[i - 1])
            return slope * temperature + (ys[i] - slope * xs[i])
    raise AssertionError("unreachable")


def interpolated_pressure(
    elevation: float,
    reference_elevation_1: float,
    reference_pressure_1: float,
    reference_elevation_2: float,
    reference_pressure_2: float,
) -> float:
    """Pressure at ``elevation`` interpolated linearly between two reference points.

    Elevations are positive upward. Used for design or incidental internal
    pressure specified at two reference points along the riser.
    """
    if reference_elevation_1 == reference_elevation_2:
        raise ValueError("reference elevations must differ")
    gradient = (reference_pressure_2 - reference_pressure_1) / (
        reference_elevation_1 - reference_elevation_2)
    return reference_pressure_1 + (reference_elevation_1 - elevation) * gradient


def hydrostatic_pressure(density: float, gravity: float, depth: float) -> float:
    """Hydrostatic pressure ``rho g h`` of a fluid column of height ``depth``."""
    require_inputs(density=(density, "nonnegative"), gravity=(gravity, "positive"),
                   depth=(depth, "finite"))
    return density * gravity * depth


def pressure_containment_utilisation(
    net_internal_pressure: float, burst_resistance: float, gamma_sc: float, gamma_m: float
) -> float:
    """LRFD pressure containment (DNV-OS-F201 Eq. 5.14) as a utilisation.

    ``(p_li - p_e) * gamma_SC * gamma_m / p_b(t1)``; passes when <= 1.
    """
    require_inputs(burst_resistance=(burst_resistance, "positive"),
                   gamma_sc=(gamma_sc, "positive"), gamma_m=(gamma_m, "positive"))
    return net_internal_pressure * (gamma_sc * gamma_m) / burst_resistance


def system_collapse_utilisation(
    net_external_pressure: float, collapse_resistance: float, gamma_sc: float, gamma_m: float
) -> float:
    """LRFD system collapse (DNV-OS-F201 Eq. 5.17) as a utilisation.

    ``(p_e - p_min) * gamma_m * gamma_SC / p_c(t1)``; passes when <= 1.
    """
    require_inputs(collapse_resistance=(collapse_resistance, "positive"),
                   gamma_sc=(gamma_sc, "positive"), gamma_m=(gamma_m, "positive"))
    return net_external_pressure * gamma_m * gamma_sc / collapse_resistance


def propagating_buckle_utilisation(
    net_external_pressure: float,
    propagation_resistance: float,
    gamma_sc: float,
    gamma_m: float,
    gamma_c: float = 1.0,
) -> float:
    """LRFD propagating buckling (DNV-OS-F201 Eq. 5.22) as a utilisation.

    ``(p_e - p_min) * gamma_m * gamma_SC * gamma_c / p_pr``. The condition
    factor ``gamma_c`` is 1.0, or 0.9 where propagation is allowed over a
    short distance.
    """
    require_inputs(propagation_resistance=(propagation_resistance, "positive"),
                   gamma_sc=(gamma_sc, "positive"), gamma_m=(gamma_m, "positive"),
                   gamma_c=(gamma_c, "positive"))
    if gamma_c not in (0.9, 1.0):
        raise ValueError("gamma_c must be 0.9 or 1.0")
    return net_external_pressure * (gamma_m * gamma_sc * gamma_c) / propagation_resistance


@dataclass(frozen=True)
class CollapseCubicSolution:
    """Terms of the closed-form collapse-cubic root (DNV-OS-F101 Sec. 13 E700)."""

    b: float
    c: float
    d: float
    u: float
    v: float
    phi: float
    y: float
    collapse_pressure: float


def collapse_cubic_solution(
    elastic_collapse_pressure: float,
    plastic_collapse_pressure: float,
    ovality: float,
    diameter_over_thickness: float,
) -> CollapseCubicSolution:
    """Characteristic collapse pressure from the closed-form cubic root.

    Solves ``p_c^3 + b p_c^2 + c p_c + d = 0`` with ``b = -p_el``,
    ``c = -(p_p^2 + p_p p_el f0 D/t)``, ``d = p_el p_p^2``, using
    ``u = (-b^2/3 + c)/3``, ``v = (2 b^3/27 - b c/3 + d)/2``,
    ``phi = acos(-v / sqrt(-u^3))``, ``y = -2 sqrt(-u) cos(phi/3 + 60 deg)``
    and ``p_c = y - b/3`` (DNV-OS-F101 (2013) Sec. 13 E700; collapse
    resistance per DNV-OS-F201 Sec. 5 D300). ``ovality`` is
    ``f0 = (Dmax - Dmin)/D`` as a fraction.

    With ``f0 = 0`` the cubic factors as ``(p - p_el)(p^2 - p_p^2)`` and the
    result is ``min(p_el, p_p)`` exactly (``phi``, ``u``, ``v`` and ``y`` are
    still reported). Round-off that puts the ``acos`` argument just outside
    [-1, 1], as at a repeated root, is clipped.
    """
    require_inputs(elastic_collapse_pressure=(elastic_collapse_pressure, "positive"),
                   plastic_collapse_pressure=(plastic_collapse_pressure, "positive"),
                   ovality=(ovality, "nonnegative"),
                   diameter_over_thickness=(diameter_over_thickness, "positive"))
    pel, pp = elastic_collapse_pressure, plastic_collapse_pressure
    b = -pel
    c = -(pp * pp + pp * pel * ovality * diameter_over_thickness)
    d = pel * pp * pp
    u = (1.0 / 3.0) * (-(1.0 / 3.0) * b**2 + c)
    v = 0.5 * ((2.0 / 27.0) * b**3 - (1.0 / 3.0) * b * c + d)
    phi = math.acos(min(1.0, max(-1.0, -v / math.sqrt(-u**3))))
    y = -2.0 * math.sqrt(-u) * math.cos(phi / 3.0 + 60.0 * math.pi / 180.0)
    pc = min(pel, pp) if ovality == 0.0 else y - (1.0 / 3.0) * b
    return CollapseCubicSolution(b, c, d, u, v, phi, y, pc)


def flow_stress_beta(diameter_over_thickness: float, qh: float) -> float:
    """Strain-hardening weight ``beta`` used in ``alpha_c`` (DNV-OS-F201 Sec. 5 C306, Eq. 5.13).

    ``beta = 0.4 + qh`` for D/t2 < 15, ``(0.4 + qh)(60 - D/t2)/45`` for
    15 <= D/t2 < 60, and 0 above, where ``qh = (p_ld - p_e)/p_b * 2/sqrt(3)``
    for net internal overpressure and 0 otherwise.
    """
    require_inputs(diameter_over_thickness=(diameter_over_thickness, "positive"),
                   qh=(qh, "nonnegative"))
    if diameter_over_thickness < 15.0:
        return 0.4 + qh
    if diameter_over_thickness < 60.0:
        return (0.4 + qh) * (60.0 - diameter_over_thickness) / 45.0
    return 0.0


def capped_flow_stress_coefficient(
    diameter: float,
    t2: float,
    f_y: float,
    f_u: float,
    p_internal: float,
    p_external: float,
    bursting_resistance_value: float,
    cap: float = FLOW_STRESS_COEFFICIENT_CAP,
) -> float:
    """Flow-stress coefficient ``alpha_c`` limited to ``cap`` (default 1.20).

    Wraps ``flow_stress_coefficient`` of the DNV-OS-F201 combined-loading
    module; the 1.20 upper bound follows the public description of the
    DNV-OS-F201 combined-loading check (Orcina OrcaFlex code-check help).
    """
    alpha_c = flow_stress_coefficient(diameter, t2, f_y, f_u, p_internal, p_external,
                                      bursting_resistance_value)
    return min(alpha_c, cap)


def design_load_effect(
    functional: float,
    environmental: float,
    accidental: float,
    gamma_f: float,
    gamma_e: float,
    gamma_a: float,
    condition_factor: float = 1.0,
) -> float:
    """Factored design load effect times a condition factor.

    ``condition_factor * (gamma_F F + gamma_E E + gamma_A A)``; use a condition
    factor below 1 only where the code allows it for the load effect (for
    example a displacement-controlled bending moment, DNV-OS-F201 Sec. 5 D700).
    """
    require_inputs(condition_factor=(condition_factor, "positive"))
    return condition_factor * factored_load_effect(
        functional, environmental, accidental, gamma_f, gamma_e, gamma_a)
