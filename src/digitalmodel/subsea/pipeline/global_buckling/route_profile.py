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

``restrained_force_profile`` gives the fully restrained compressive force at
each point from that profile with
:func:`~.hobbs_lateral.effective_driving_force` (temperature rise above the
installation temperature). The internal pressure is one value for the whole
route or one caller value per point, for example a
:func:`steady_pressure_profile` result. It is a screening input, not a
DNV-RP-F110 check.

``steady_pressure_profile`` gives the steady internal pressure at each point
for a single-phase liquid from the Darcy-Weisbach friction loss and the
hydrostatic head (derived here, no clause cited)::

    dp/dx = -f rho v^2 / (2 D_i) - rho g dz/dx
    p(x) = p_in - f rho v^2 / (2 D_i) x - rho g (z(x) - z(0)),  v = m / (rho A_i)

with the caller's Darcy friction factor ``f`` (no friction correlation or
roughness is held here), liquid density ``rho`` constant along the route,
elevation ``z`` positive upwards and ``g`` standard gravity 9.80665 m/s2.
Gas compressibility, two-phase flow, fittings, temperature-dependent density
or viscosity and transient (surge, shut-in) states are not included.

``plan_route_radius`` gives the plan (horizontal) radius of the route at each
interior survey point from the circle through that point and its two
neighbours (circumscribed circle, derived here, no clause cited)::

    R = a b c / (4 K),   K = |(B - A) x (C - B)| / 2

with side lengths a, b, c of the triangle A, B, C. Collinear points give an
infinite radius (straight). The radius is a property of the survey spacing:
a coarse survey hides tighter bends between its points. The least radius is
the input R_LB of :func:`~.f110_step1b.radius_capacity` (F110 Eq. 14) only if
the caller accepts it as the expected lower bound radius.
"""
from __future__ import annotations

import math
from collections.abc import Mapping, Sequence, Set
from typing import Any

from digitalmodel.common import validate as _v

from .hobbs_lateral import effective_driving_force
from .models import PipeSection

__all__ = ["plan_route_radius", "restrained_force_profile", "steady_pressure_profile",
           "steady_temperature_profile"]

BASIS = ("steady single-phase energy balance on a pipe element, derived here: "
         "T(x) = Ta + (Ti - Ta) exp(-x / Ld), Ld = m cp / (U pi D); constant cp, U "
         "and Ta; no Joule-Thomson, phase change, frictional heating or transient")

PRESSURE_BASIS = ("steady single-phase liquid, derived here: p(x) = p_in - f rho v^2 / "
                  "(2 D_i) x - rho g (z(x) - z(0)); caller Darcy friction factor; constant "
                  "rho; no gas compressibility, two-phase flow, fittings or transient")
RADIUS_BASIS = ("plan radius of the circle through each survey point and its two "
                "neighbours, derived here: R = a b c / (4 K); collinear points are straight "
                "(R infinite); the survey spacing limits the bends it can show")
STANDARD_GRAVITY_M_S2 = 9.80665  # CGPM 1901 standard acceleration of gravity


def _finite(name: str, value: float) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number, got {value!r}")
    return float(value)


def _temperature(name: str, value: float) -> float:
    t = _finite(name, value)
    if t < -273.15:
        raise ValueError(f"{name} is below absolute zero")
    return t


def _byte_data(values: Any) -> bool:
    return isinstance(values, (bytes, bytearray)) or (
        isinstance(values, memoryview) and values.itemsize == 1)


def _readings(name: str, values: Any):
    if isinstance(values, (str, Mapping, Set)) or _byte_data(values):
        raise ValueError(f"{name} must be an ordered sequence of readings")
    try:
        return iter(values)
    except TypeError as exc:
        raise ValueError(f"{name} must be an ordered sequence of readings") from exc


def _distances(distance_m: Any) -> list[float]:
    values = [_finite("distance_m", d) for d in _readings("distance_m", distance_m)]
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
    t_in = _temperature("inlet_temperature_c", inlet_temperature_c)
    t_amb = _temperature("ambient_temperature_c", ambient_temperature_c)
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


def steady_pressure_profile(
    distance_m: Any,
    elevation_m: Any,
    *,
    inlet_pressure_pa: float,
    density_kg_m3: float,
    mass_flow_kg_s: float,
    internal_diameter_m: float,
    darcy_friction_factor: float,
) -> dict[str, Any]:
    """Steady internal pressure at each distance from the inlet [Pa] (see module).

    ``elevation_m`` holds one elevation per distance, positive upwards [m].
    ``inlet_pressure_pa`` acts at the first point, and the friction loss runs
    from there. A
    pressure below zero at any point is refused: the liquid would not stay
    single-phase there, which the model does not cover.
    """
    points = _distances(distance_m)
    heights = [_finite("elevation_m", z) for z in _readings("elevation_m", elevation_m)]
    if len(heights) != len(points):
        raise ValueError(f"elevation_m holds {len(heights)} values for "
                         f"{len(points)} distance_m points")
    p_in = _v.non_negative("inlet_pressure_pa", _finite("inlet_pressure_pa", inlet_pressure_pa))
    flow = {name: _v.positive(name, _finite(name, value)) for name, value in (
        ("density_kg_m3", density_kg_m3),
        ("mass_flow_kg_s", mass_flow_kg_s),
        ("internal_diameter_m", internal_diameter_m))}
    friction = _v.non_negative("darcy_friction_factor",
                               _finite("darcy_friction_factor", darcy_friction_factor))
    rho, d_i = flow["density_kg_m3"], flow["internal_diameter_m"]
    area = math.pi / 4.0 * d_i ** 2
    velocity = flow["mass_flow_kg_s"] / (rho * area)
    gradient = friction * rho * velocity ** 2 / (2.0 * d_i)
    pressures = [p_in - gradient * (x - points[0])
                 - rho * STANDARD_GRAVITY_M_S2 * (z - heights[0])
                 for x, z in zip(points, heights)]
    for x, p in zip(points, pressures):
        if p < 0:
            raise ValueError(f"pressure falls below zero at distance_m {x:g} "
                             f"({p:.6g} Pa): outside the single-phase liquid model")
    return {"distance_m": points, "elevation_m": heights, "pressure_pa": pressures,
            "velocity_m_s": velocity, "friction_gradient_pa_m": gradient,
            "inlet_pressure_pa": p_in, **flow,
            "darcy_friction_factor": friction, "basis": PRESSURE_BASIS}


def restrained_force_profile(
    pipe: PipeSection,
    temperature_profile: dict[str, Any],
    *,
    installation_temperature_c: float,
    internal_pressure_pa: float | Sequence[float] = 0.0,
    poisson_ratio: float = 0.3,
    residual_lay_tension_N: float = 0.0,
) -> dict[str, Any]:
    """Fully restrained compressive force [N] at each point.

    The screen returns ``max(0, EA alpha dT + p_i A_i (1 - 2 nu) - H)``.
    ``temperature_profile`` is a :func:`steady_temperature_profile` result.
    Cooling below installation temperature is outside the model even when
    internal pressure would keep the net force compressive.
    ``internal_pressure_pa`` is one pressure for every point or a sequence with
    one pressure per point of the profile [Pa]; the result lists it per point.
    """
    t_inst = _temperature("installation_temperature_c", installation_temperature_c)
    if (not isinstance(temperature_profile, Mapping)
            or not isinstance(temperature_profile.get("basis"), str)
            or "distance_m" not in temperature_profile or "temperature_c" not in temperature_profile):
        raise ValueError("temperature_profile needs distance_m, temperature_c and a text basis")
    distances = _distances(temperature_profile["distance_m"])
    temps = [_temperature("temperature_c", t)
             for t in _readings("temperature_c", temperature_profile["temperature_c"])]
    points = len(distances)
    if len(temps) != points:
        raise ValueError("temperature_c must have one value per distance_m")
    if _byte_data(internal_pressure_pa):
        raise ValueError("internal_pressure_pa cannot be a byte buffer")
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
    rises = [t - t_inst for t in temps]
    if min(rises) < 0:
        raise ValueError(
            f"profile falls to {min(temps):.6g} C, below "
            f"the installation temperature {t_inst:g} C")
    forces = [effective_driving_force(
        pipe, temperature_rise_K=rise, internal_pressure_pa=pressure,
        poisson_ratio=poisson_ratio, residual_lay_tension_N=residual_lay_tension_N)
        for rise, pressure in zip(rises, pressures)]
    pressure_basis = ("internal pressure per point (caller values)" if per_point
                      else "constant internal pressure")
    return {"distance_m": distances,
            "temperature_rise_k": rises, "restrained_force_n": forces,
            "installation_temperature_c": t_inst,
            "internal_pressure_pa": pressures,
            "basis": temperature_profile["basis"] + f"; {pressure_basis}"
            + "; compression S = max(0, EA alpha dT + p_i A_i (1 - 2 nu) - H) (effective_driving_force)"}


def plan_route_radius(easting_m: Any, northing_m: Any) -> dict[str, Any]:
    """Plan radius [m] and turn side at each interior survey point (see module).

    ``easting_m`` and ``northing_m`` hold the surveyed route points in order,
    in one projected (metre) grid. The first and last points have no radius
    (None). ``turn`` is ``"left"``, ``"right"`` or ``"straight"`` looking along
    the route. ``chainage_m`` is the cumulative chord length between points.
    """
    xs = [_finite("easting_m", v) for v in _readings("easting_m", easting_m)]
    ys = [_finite("northing_m", v) for v in _readings("northing_m", northing_m)]
    if len(ys) != len(xs):
        raise ValueError(f"northing_m holds {len(ys)} values; need one northing per easting "
                         f"({len(xs)})")
    if len(xs) < 3:
        raise ValueError("a radius needs at least three survey points")
    chords = [math.hypot(x1 - x0, y1 - y0)
              for x0, y0, x1, y1 in zip(xs, ys, xs[1:], ys[1:])]
    for k, chord in enumerate(chords):
        if chord == 0.0:
            raise ValueError(f"survey point {k + 1} repeats point {k}")
    chainage = [0.0]
    for chord in chords:
        chainage.append(chainage[-1] + chord)
    radii: list[float | None] = [None]
    turns: list[str | None] = [None]
    for k in range(1, len(xs) - 1):
        cross = ((xs[k] - xs[k - 1]) * (ys[k + 1] - ys[k])
                 - (ys[k] - ys[k - 1]) * (xs[k + 1] - xs[k]))
        if cross == 0.0:
            radii.append(math.inf)
            turns.append("straight")
            continue
        span = math.hypot(xs[k + 1] - xs[k - 1], ys[k + 1] - ys[k - 1])
        radii.append(chords[k - 1] * chords[k] * span / (2.0 * abs(cross)))
        turns.append("left" if cross > 0 else "right")
    radii.append(None)
    turns.append(None)
    interior = [(r, chainage[k]) for k, r in enumerate(radii) if r is not None]
    least, at = min(interior, key=lambda item: item[0])
    return {"chainage_m": chainage, "radius_m": radii, "turn": turns,
            "min_radius_m": least,
            "min_radius_chainage_m": at if math.isfinite(least) else None,
            "basis": RADIUS_BASIS}
