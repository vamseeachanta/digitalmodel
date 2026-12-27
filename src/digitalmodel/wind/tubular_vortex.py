"""Wind vortex-shedding screen of tubular members (beam span in air).

The screen follows the classic offshore procedure for jacket, bridge and
topside tubulars exposed to wind:

1. design wind speed at member height from the offshore (Froya-type) profile,
   :class:`digitalmodel.wind.averaging.FroyaTypeModel` (API RP 2A-WSD 21st ed.
   2.3.2 in US units, DNV-RP-C205 2.3.2.12 in SI units); the profile terms
   ``C`` and ``I_u(z)`` are exposed here as :func:`froya_profile_coefficient`
   and :func:`froya_turbulence_intensity`;
2. first natural frequency of the member as a uniform Euler-Bernoulli beam,
   ``f_n = a / (2 pi L^2) * sqrt(E I / m)`` (:func:`beam_natural_frequency`),
   with ``a = (beta_1 L)^2`` the first-mode eigenvalue for the end fixity
   (:data:`FIRST_MODE_EIGENVALUES`);
3. reduced velocity ``V_r = U / (f_n D)`` and stability parameter
   ``K_s = 2 m delta / (rho D^2)``, both from :mod:`digitalmodel.wind.vortex`
   (:func:`~digitalmodel.wind.vortex.vortex_check`,
   :func:`~digitalmodel.wind.vortex.scruton_number`);
4. band screen for in-line and cross-flow lock-in (:func:`screen_vortex_bands`),
   the band limits being inputs read from the chosen code (for example the
   DNV 1977 rules, Appendix B, endpoints assumed pending verification: in-line ``1.7 <= V_r < 3.2`` with ``K_s < 1.8``,
   cross-flow ``4.7 <= V_r < 8.0`` with ``K_s < 25``);
5. for a member that may lock in: Reynolds number, critical (resonance) speed
   ``U_cr = f_n D / St`` (:func:`~digitalmodel.wind.vortex.critical_speed`),
   oscillating lift per unit length at resonance
   ``w = DAF * 0.5 rho C_L D U_cr^2`` (:func:`lift_load_per_length`), the beam
   moment ``M = w L^2 / k`` (:func:`span_moment`) and the tube bending stress
   ``sigma = M (D / 2) / I`` (:func:`tube_bending_stress`), compared with an
   endurance limit.

All functions use SI units unless a docstring says otherwise. No code
coefficient is built in: Strouhal number, lift coefficient, dynamic
amplification, band limits and the moment divisor are inputs.
"""

from __future__ import annotations

import math
from typing import Mapping, Sequence

from digitalmodel.common.limits import within_limit
from digitalmodel.wind.sources import as_number, non_negative_number, positive_number
from digitalmodel.wind.averaging import FroyaTypeModel

#: First-mode eigenvalues ``(beta_1 L)^2`` of a uniform Euler-Bernoulli beam.
#: Roots of the characteristic equations (Blevins, Formulas for Natural
#: Frequency and Mode Shape, 1979, Table 8-1): clamped-clamped and free-free
#: ``cos x cosh x = 1``; clamped-free ``cos x cosh x = -1``; pinned-pinned
#: ``sin x = 0``; clamped-pinned ``tan x = tanh x``. Codes often round these to
#: 22.4, 15.4, 9.87 and 3.52.
FIRST_MODE_EIGENVALUES: Mapping[str, float] = {
    "clamped-clamped": 4.730040744862704**2,
    "clamped-pinned": 3.926602312047919**2,
    "pinned-pinned": math.pi**2,
    "clamped-free": 1.875104068711961**2,
}


def _positive(**values: float) -> None:
    for name, value in values.items():
        positive_number(value, name)


def _band(name: str, band: Sequence[float]) -> tuple[float, float]:
    limits = [positive_number(v, name) for v in band]
    if len(limits) != 2 or limits[0] >= limits[1]:
        raise ValueError(f"{name} must have two strictly increasing endpoints")
    return limits[0], limits[1]


def tube_area(diameter: float, wall: float) -> float:
    """Steel area of a circular tube, ``pi/4 (D^2 - (D - 2t)^2)``."""
    _positive(diameter=diameter, wall=wall)
    if 2.0 * wall > diameter:
        raise ValueError("wall thickness exceeds the radius")
    inner = diameter - 2.0 * wall
    return math.pi * (diameter**2 - inner**2) / 4.0


def tube_second_moment(diameter: float, wall: float) -> float:
    """Second moment of area of a circular tube, ``pi/64 (D^4 - (D - 2t)^4)``."""
    _positive(diameter=diameter, wall=wall)
    if 2.0 * wall > diameter:
        raise ValueError("wall thickness exceeds the radius")
    inner = diameter - 2.0 * wall
    return math.pi * (diameter**4 - inner**4) / 64.0


def tube_mass_per_length(diameter: float, wall: float, density: float) -> float:
    """Structural mass per unit length ``rho_s * A`` (kg/m with SI inputs)."""
    _positive(density=density)
    return density * tube_area(diameter, wall)


def tube_weight_per_length(diameter: float, wall: float, density: float,
                           gravity: float = 9.80665) -> float:
    """Weight per unit length ``rho_s * g * A`` (N/m with SI inputs)."""
    _positive(gravity=gravity)
    return gravity * tube_mass_per_length(diameter, wall, density)


def beam_natural_frequency(eigenvalue: float, length: float, bending_stiffness: float,
                           mass_per_length: float) -> float:
    """First natural frequency (Hz) of a uniform beam.

    ``f_n = a / (2 pi L^2) * sqrt(E I / m)`` with ``a = (beta_1 L)^2`` from
    :data:`FIRST_MODE_EIGENVALUES` or a code table, ``E I`` the bending
    stiffness and ``m`` the vibrating mass per unit length (Blevins 1979,
    Table 8-1; DNV-RP-C205 9.2; API RP 2A-WSD C2.3.2).
    """
    _positive(eigenvalue=eigenvalue, length=length, bending_stiffness=bending_stiffness,
              mass_per_length=mass_per_length)
    return eigenvalue / (2.0 * math.pi * length**2) * math.sqrt(bending_stiffness / mass_per_length)


def froya_profile_coefficient(model: FroyaTypeModel, u0: float) -> float:
    """Profile coefficient ``C = c0 (1 + c1 U0)^c2`` of a Froya-type model.

    In the US-unit form of API RP 2A-WSD 2.3.2 the speed is in ft/s; in the SI
    form of DNV-RP-C205 2.3.2.12 it is in m/s. The model coefficients carry the
    unit (see :class:`~digitalmodel.wind.averaging.FroyaTypeModel`).
    """
    u0 = non_negative_number(u0, "u0")
    return model.c0 * (1.0 + model.c1 * u0) ** model.c2


def froya_turbulence_intensity(model: FroyaTypeModel, u0: float, z: float) -> float:
    """Turbulence intensity ``I_u(z) = i0 (1 + i1 U0) (z / z_ref)^(-i2)``."""
    u0 = non_negative_number(u0, "u0")
    z = model.checked_height(z)
    return model.i0 * (1.0 + model.i1 * u0) * (z / model.z_ref) ** (-model.i2)


def reynolds_number(speed: float, diameter: float, kinematic_viscosity: float) -> float:
    """``Re = U D / nu``."""
    speed = non_negative_number(speed, "speed")
    _positive(diameter=diameter, kinematic_viscosity=kinematic_viscosity)
    return speed * diameter / kinematic_viscosity


def screen_vortex_bands(
    reduced_velocity: float,
    stability_parameter: float,
    *,
    in_line_band: Sequence[float],
    in_line_max_stability: float,
    cross_flow_band: Sequence[float],
    cross_flow_max_stability: float,
) -> str | None:
    """Return ``"in-line"``, ``"cross-flow"`` or ``None`` (no lock-in).

    A member may lock in when ``low <= V_r < high`` for a band and its
    stability parameter is below that band's limit. The band limits are code
    inputs, for example the DNV 1977 rules (Appendix B; endpoints assumed
    pending verification): in-line (1.7, 3.2)
    with ``K_s < 1.8`` and cross-flow (4.7, 8.0) with ``K_s < 25``.

    Every input must be finite: a NaN would make each band comparison false
    and so read as a clear screen (#6238).
    """
    reduced_velocity = non_negative_number(reduced_velocity, "reduced_velocity")
    stability_parameter = non_negative_number(stability_parameter, "stability_parameter")
    _positive(in_line_max_stability=in_line_max_stability, cross_flow_max_stability=cross_flow_max_stability)
    lo_il, hi_il = _band("in_line_band", in_line_band)
    lo_cf, hi_cf = _band("cross_flow_band", cross_flow_band)
    if (within_limit(lo_il, reduced_velocity) and reduced_velocity < hi_il
            and stability_parameter < in_line_max_stability):
        return "in-line"
    if (within_limit(lo_cf, reduced_velocity) and reduced_velocity < hi_cf
            and stability_parameter < cross_flow_max_stability):
        return "cross-flow"
    return None


def lift_load_per_length(air_density: float, lift_coefficient: float, diameter: float,
                         speed: float, dynamic_amplification: float = 1.0) -> float:
    """Oscillating lift per unit length ``DAF * 0.5 rho C_L D U^2`` (N/m)."""
    lift_coefficient = as_number(lift_coefficient, "lift_coefficient")
    speed = non_negative_number(speed, "speed")
    _positive(air_density=air_density, diameter=diameter, dynamic_amplification=dynamic_amplification)
    return dynamic_amplification * 0.5 * air_density * lift_coefficient * diameter * speed**2


def span_moment(load_per_length: float, length: float, divisor: float) -> float:
    """Design moment ``w L^2 / k`` of a uniformly loaded span.

    ``k = 8`` gives the simply supported mid-span moment, ``k = 12`` the
    clamped end moment; ``k = 10`` is a common compromise for partly fixed
    bracing.
    """
    load_per_length = as_number(load_per_length, "load_per_length")
    _positive(length=length, divisor=divisor)
    return load_per_length * length**2 / divisor


def tube_bending_stress(moment: float, diameter: float, second_moment: float) -> float:
    """Extreme-fibre bending stress ``M (D / 2) / I``."""
    moment = as_number(moment, "moment")
    _positive(diameter=diameter, second_moment=second_moment)
    return moment * diameter / (2.0 * second_moment)
