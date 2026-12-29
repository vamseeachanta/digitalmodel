"""
Steady temperature profile along a pipeline route and its restrained force (#7299).

``steady_temperature_profile`` gives the steady product temperature at points
along the route from a steady single-phase energy balance on a pipe element
(derived here, no clause cited)::

    m cp dT/dx = -U pi D (T - Ta)
    T(x) = Ta + (Ti - Ta) exp(-x / Ld),   Ld = m cp / (U pi D)

with mass flow ``m``, specific heat ``cp``, overall heat-transfer coefficient
``U`` referred to diameter ``D``, inlet temperature ``Ti`` and ambient
(seabed) temperature ``Ta``. ``cp``, ``U`` and ``Ta`` are constant along the
route. Joule-Thomson cooling, phase change, frictional heating and transient
(start-up, shut-in) states are not included. Every input is a caller input;
no U-value, fluid property or seabed temperature is held here.

``restrained_force_profile`` gives the fully restrained effective force at
each point from that profile with
:func:`~.hobbs_lateral.effective_driving_force` (temperature rise above the
installation temperature). The internal pressure is one value for the whole
route or one caller value per point; no pressure-drop model is held here. It
is a screening input, not a DNV-RP-F110 check.
"""
from __future__ import annotations

import math
from collections.abc import Mapping, Sequence, Set
from typing import Any

from digitalmodel.common import validate as _v

from .hobbs_lateral import effective_driving_force
from .models import PipeSection

__all__ = ["restrained_force_profile", "steady_temperature_profile"]

BASIS = ("steady single-phase energy balance on a pipe element, derived here: "
         "T(x) = Ta + (Ti - Ta) exp(-x / Ld), Ld = m cp / (U pi D); constant cp, U "
         "and Ta; no Joule-Thomson, phase change, frictional heating or transient")


def _finite(name: str, value: float) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number, got {value!r}")
    return float(value)


def _distances(distance_m: Any) -> list[float]:
    values = [_finite("distance_m", d) for d in distance_m]
    if not values:
        raise ValueError("distance_m must hold at least one point")
    if values[0] < 0 or any(b < a for a, b in zip(values, values[1:])):
        raise ValueError("distance_m must be >= 0 and non-decreasing")
    return values


def steady_temperature_profile(
    distance_m: Any,
    *,
    inlet_temperature_c: float,
    ambient_temperature_c: float,
    mass_flow_kg_s: float,
    specific_heat_j_kg_k: float,
    overall_u_w_m2k: float,
    reference_diameter_m: float,
) -> dict[str, Any]:
    """Steady temperature at each distance from the inlet [deg C] (see module)."""
    points = _distances(distance_m)
    t_in = _finite("inlet_temperature_c", inlet_temperature_c)
    t_amb = _finite("ambient_temperature_c", ambient_temperature_c)
    flow = {name: _v.positive(name, _finite(name, value)) for name, value in (
        ("mass_flow_kg_s", mass_flow_kg_s),
        ("specific_heat_j_kg_k", specific_heat_j_kg_k),
        ("overall_u_w_m2k", overall_u_w_m2k),
        ("reference_diameter_m", reference_diameter_m))}
    decay = (flow["mass_flow_kg_s"] * flow["specific_heat_j_kg_k"]
             / (flow["overall_u_w_m2k"] * math.pi * flow["reference_diameter_m"]))
    temps = [t_amb + (t_in - t_amb) * math.exp(-x / decay) for x in points]
    return {"distance_m": points, "temperature_c": temps, "decay_length_m": decay,
            "inlet_temperature_c": t_in, "ambient_temperature_c": t_amb,
            **flow, "basis": BASIS}


def restrained_force_profile(
    pipe: PipeSection,
    temperature_profile: dict[str, Any],
    *,
    installation_temperature_c: float,
    internal_pressure_pa: float | Sequence[float] = 0.0,
    poisson_ratio: float = 0.3,
    residual_lay_tension_N: float = 0.0,
) -> dict[str, Any]:
    """Fully restrained effective force [N, compression positive] at each point.

    ``temperature_profile`` is a :func:`steady_temperature_profile` result. A
    point below the installation temperature is refused: the force there would
    be tensile from cooling, which ``effective_driving_force`` does not model.
    ``internal_pressure_pa`` is one pressure for every point or a sequence with
    one pressure per point of the profile [Pa]; the result lists it per point.
    """
    t_inst = _finite("installation_temperature_c", installation_temperature_c)
    points = len(temperature_profile["temperature_c"])
    if isinstance(internal_pressure_pa, (Mapping, Set)):
        raise ValueError("internal_pressure_pa must be a scalar or an ordered sequence")
    if (getattr(internal_pressure_pa, "ndim", None) == 0
            or isinstance(internal_pressure_pa, (str, bytes))
            or not hasattr(internal_pressure_pa, "__iter__")):
        pressures = [internal_pressure_pa] * points
        per_point = False
    else:
        pressures = list(internal_pressure_pa)
        per_point = True
        if len(pressures) != points:
            raise ValueError(f"internal_pressure_pa holds {len(pressures)} values for "
                             f"{points} profile points")
    try:
        pressures = [_v.non_negative("internal_pressure_pa", p) for p in pressures]
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    rises = [t - t_inst for t in temperature_profile["temperature_c"]]
    if min(rises) < 0:
        raise ValueError(
            f"profile falls to {min(temperature_profile['temperature_c']):.6g} C, below "
            f"the installation temperature {t_inst:g} C")
    forces = [effective_driving_force(
        pipe, temperature_rise_K=rise, internal_pressure_pa=pressure,
        poisson_ratio=poisson_ratio, residual_lay_tension_N=residual_lay_tension_N)
        for rise, pressure in zip(rises, pressures)]
    pressure_basis = ("internal pressure per point (caller values)" if per_point
                      else "constant internal pressure")
    return {"distance_m": list(temperature_profile["distance_m"]),
            "temperature_rise_k": rises, "restrained_force_n": forces,
            "installation_temperature_c": t_inst,
            "internal_pressure_pa": pressures,
            "basis": temperature_profile["basis"] + f"; {pressure_basis}"
            + "; force S = EA alpha dT + p_i A_i (1 - 2 nu) - H (effective_driving_force)"}
