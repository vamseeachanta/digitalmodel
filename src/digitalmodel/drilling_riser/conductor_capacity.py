"""Conductor axial, lateral and torsional soil capacity during well construction.

Screening calculations for a structural conductor in cohesive soil, for the
three usual installation methods (drilled and cemented, driven, jetted), and
the well loads it must carry while casings are run and cemented. SI units:
m, kg, N, Pa; soil strengths and stresses may be given in kPa as long as the
caller is consistent (all soil formulas are linear in the strength unit).

Methods and public sources
--------------------------
* Tubular and fluid weights: Archimedes' principle; apparent (submerged) mass
  per length of a pipe with internal fluid ``rho_i`` in an external fluid
  ``rho_e`` is ``m_steel + A_i rho_i - A_o rho_e``.
* Effective overburden by trapezoidal integration of submerged unit weight.
* Unit skin friction in clay: API RP 2GEO (2011) Sec. 8.1.3 / API RP 2A-WSD
  (2000) Sec. 6.4.2 alpha method -- reused from
  :func:`digitalmodel.geotechnical.piles.skin_friction_clay`.
* Unit end bearing in clay ``q = 9 Su``: same clauses, reused from
  :func:`digitalmodel.geotechnical.piles.end_bearing_clay`.
* Shaft resistance: trapezoidal accumulation of unit resistance over the
  embedded length times the perimeter.
* Jetted conductor set-up: SPE 77357 (2002), "Innovative design method for
  deepwater surface casings", SPE 77357:
  ``Q(t) = Q0 + k Su_avg (2 + log10 t) pi D z`` with ``t`` in days (valid to
  about 10 days; ``Q0`` is the weight on bit applied while jetting, taken as a
  utilisation ratio ``R`` of the submerged string weight).
* Ultimate lateral soil pressure in soft clay: Matlock, H. (1970),
  "Correlations for design of laterally loaded piles in soft clay", OTC 1204:
  ``p_u = min(3 Su + sigma'_v + J Su z / D, 9 Su)``.
* Cement shear bond between conductor and surface casing: allowable bond
  stress times bonded area (UK Department of Energy OTH 88 283, 1988).
* Torsional resistance from axial skin friction acting at the conductor
  radius, ``dT = dQ D / 2``; tube torsional yield ``T = tau J / (D / 2)``.
"""

from __future__ import annotations

import functools
import math
from collections.abc import Callable, Sequence
from dataclasses import dataclass

from digitalmodel.geotechnical.piles import end_bearing_clay, skin_friction_clay

__all__ = [
    "GRAVITY",
    "ShaftResistance",
    "apparent_mass_per_length",
    "cement_bond_capacity",
    "cement_bonded_length",
    "cumulative_shaft_resistance",
    "depth_averaged_profile",
    "effective_overburden_profile",
    "factored_resistance",
    "fluid_column_mass_per_length",
    "jetted_conductor_capacity",
    "matlock_deep_pressure",
    "matlock_shallow_pressure",
    "matlock_ultimate_pressure",
    "shaft_torsional_resistance",
    "skin_friction_profile",
    "string_weight",
    "submerged_string_weight_to_depth",
    "tube_torsional_yield_torque",
    "tubular_mass_per_length",
    "unit_end_bearing_clay",
    "weight_on_bit",
]

GRAVITY = 9.81


def _finite(name: str, value: float, *, positive: bool = False, nonnegative: bool = False) -> float:
    if isinstance(value, bool):
        raise ValueError(f"{name} must be a number, got {value!r}")
    try:
        v = float(value)
    except OverflowError:
        raise ValueError(f"{name} must be finite, got an integer too large for a float") from None
    if not math.isfinite(v):
        raise ValueError(f"{name} must be finite, got {value!r}")
    if positive and v <= 0:
        raise ValueError(f"{name} must be > 0, got {value!r}")
    if nonnegative and v < 0:
        raise ValueError(f"{name} must be >= 0, got {value!r}")
    return v


def _all_finite(result: object) -> bool:
    if isinstance(result, ShaftResistance):
        return _all_finite(result.increments) and _all_finite(result.cumulative)
    if isinstance(result, (list, tuple)):
        return all(_all_finite(v) for v in result)
    return math.isfinite(result)


def _finite_result(func: Callable) -> Callable:
    """Refuse a result outside the float range with ``ValueError`` (F24).

    Finite inputs whose powers overflow raised ``OverflowError``, and products
    beyond the float range returned ``inf``; both now raise ``ValueError``.
    """

    @functools.wraps(func)
    def wrapper(*args, **kwargs):
        try:
            result = func(*args, **kwargs)
        except OverflowError:
            raise ValueError(f"{func.__name__}: inputs give a result outside the float range") from None
        if not _all_finite(result):
            raise ValueError(f"{func.__name__}: inputs give a result outside the float range")
        return result

    return wrapper


def _depths(depths: Sequence[float]) -> list[float]:
    z = [_finite("depth", d) for d in depths]
    if not z:
        raise ValueError("at least one depth is required")
    for a, b in zip(z, z[1:]):
        if b < a:
            raise ValueError("depths must be non-decreasing")
    return z


def _same_length(name: str, values: Sequence[float], n: int) -> list[float]:
    out = [_finite(name, v) for v in values]
    if len(out) != n:
        raise ValueError(f"{name} must have {n} values, got {len(out)}")
    return out


# ---------------------------------------------------------------------------
# Weights
# ---------------------------------------------------------------------------


@_finite_result
def tubular_mass_per_length(outer_diameter: float, inner_diameter: float, density: float) -> float:
    """Mass per length in air of a plain tube, kg/m: ``pi/4 (Do^2 - Di^2) rho``."""
    do = _finite("outer_diameter", outer_diameter, positive=True)
    di = _finite("inner_diameter", inner_diameter, nonnegative=True)
    if di >= do:
        raise ValueError("inner_diameter must be smaller than outer_diameter")
    rho = _finite("density", density, nonnegative=True)
    return math.pi / 4 * (do**2 - di**2) * rho


@_finite_result
def fluid_column_mass_per_length(diameter: float, density: float) -> float:
    """Mass per length of a fluid column of the given diameter, kg/m."""
    d = _finite("diameter", diameter, nonnegative=True)
    rho = _finite("density", density, nonnegative=True)
    return math.pi / 4 * d**2 * rho


@_finite_result
def apparent_mass_per_length(
    outer_diameter: float,
    inner_diameter: float,
    steel_density: float,
    internal_density: float,
    external_density: float,
) -> float:
    """Apparent (submerged) mass per length of a fluid-filled tube, kg/m.

    ``m_steel + pi/4 Di^2 rho_i - pi/4 Do^2 rho_e`` -- the tube with its
    contents, less the displaced external fluid (Archimedes). With
    ``internal_density = external_density`` this is the steel mass less the
    buoyancy of the steel volume.
    """
    do = _finite("outer_diameter", outer_diameter, positive=True)
    di = _finite("inner_diameter", inner_diameter, nonnegative=True)
    rho_i = _finite("internal_density", internal_density, nonnegative=True)
    rho_e = _finite("external_density", external_density, nonnegative=True)
    steel = tubular_mass_per_length(do, di, steel_density)
    return steel + (math.pi / 4 * di**2 * rho_i) - (math.pi / 4 * do**2 * rho_e)


@_finite_result
def string_weight(segments: Sequence[tuple[float, float]], gravity: float = GRAVITY) -> float:
    """Weight in N of a string made of ``(mass_per_length_kg_m, length_m)`` segments.

    Use apparent masses for submerged weight, e.g. a cemented casing as
    segments in mud, lead slurry and tail slurry.
    """
    g = _finite("gravity", gravity, positive=True)
    total = 0.0
    for mass, length in segments:
        total += _finite("mass_per_length", mass) * _finite("length", length, nonnegative=True)
    return total * g


@_finite_result
def submerged_string_weight_to_depth(
    depth_below_mudline: float,
    stick_up: float,
    sections: Sequence[tuple[float, float]],
    *,
    top_mass: float = 0.0,
    gravity: float = GRAVITY,
) -> float:
    """Submerged weight in N of a conductor string from its top to a depth.

    The string top is ``stick_up`` above the mudline, so the length hanging
    from the top is ``depth_below_mudline + stick_up``. ``sections`` are
    ``(apparent_mass_kg_m, length_m)`` from the top down; give the last
    section ``math.inf`` length to extend it indefinitely. ``top_mass`` is a
    lumped apparent mass at the top (e.g. a low-pressure wellhead housing).
    A boolean, negative, NaN or -inf section length raises ``ValueError``.
    """
    z = _finite("depth_below_mudline", depth_below_mudline)
    h = _finite("stick_up", stick_up)
    remaining = z + h
    if remaining < 0:
        raise ValueError("depth is above the top of the string")
    mass = _finite("top_mass", top_mass)
    for section_mass, length in sections:
        m = _finite("section mass", section_mass)
        if isinstance(length, bool) or not (
            isinstance(length, (int, float)) and (length == math.inf or length >= 0)
        ):
            raise ValueError(f"section length must be >= 0 or inf, got {length!r}")
        if remaining < length:
            mass += remaining * m
            remaining = 0.0
            break
        mass += m * length
        remaining -= length
    if remaining > 0:
        raise ValueError("depth is below the end of the given sections")
    return mass * _finite("gravity", gravity, positive=True)


@_finite_result
def weight_on_bit(string_weight_n: float, utilisation_ratio: float) -> float:
    """Weight on bit applied while jetting: ``R`` times the submerged string weight.

    SPE 77357 (2002) recommends ``R`` about 0.8 and below 1.0. The result has
    the unit of ``string_weight_n`` (N from :func:`string_weight`).
    :func:`jetted_conductor_capacity` takes ``Q0`` in kN, so divide by 1000:
    ``jetted_conductor_capacity(weight_on_bit(w_n, 0.8) / 1000.0, ...)``.
    """
    r = _finite("utilisation_ratio", utilisation_ratio, nonnegative=True)
    return _finite("string_weight_n", string_weight_n) * r


# ---------------------------------------------------------------------------
# Soil profiles
# ---------------------------------------------------------------------------


@_finite_result
def effective_overburden_profile(
    depths: Sequence[float],
    submerged_unit_weights: Sequence[float],
    surface_stress: float = 0.0,
) -> list[float]:
    """Effective vertical stress at each depth by trapezoidal integration.

    ``sigma'_i = sigma'_{i-1} + (z_i - z_{i-1}) (g'_i + g'_{i-1}) / 2``,
    starting from ``surface_stress`` at the first depth. Units follow the
    inputs (kN/m3 and m give kPa).
    """
    z = _depths(depths)
    g = _same_length("submerged_unit_weights", submerged_unit_weights, len(z))
    out = [_finite("surface_stress", surface_stress)]
    for i in range(1, len(z)):
        out.append(out[-1] + ((z[i] - z[i - 1]) * (g[i] + g[i - 1]) / 2))
    return out


@_finite_result
def depth_averaged_profile(depths: Sequence[float], values: Sequence[float]) -> list[float]:
    """Running average of a soil property from the first depth down.

    The trapezoidal integral from the first depth to ``z_i`` divided by
    ``z_i - z_0``, which is correct for irregular depth spacing. The first
    entry is the value itself. Used for the average undrained shear strength
    over the jetted length.
    """
    z = _depths(depths)
    v = _same_length("values", values, len(z))
    integral = 0.0
    out = [v[0]]
    for i in range(1, len(z)):
        integral = 1 / 2 * (z[i] - z[i - 1]) * (v[i] + v[i - 1]) + integral
        span = z[i] - z[0]
        out.append(integral / span if span > 0 else v[i])
    return out


@_finite_result
def skin_friction_profile(
    undrained_shear_strengths: Sequence[float],
    effective_overburden: Sequence[float],
) -> list[float]:
    """Unit skin friction ``f = alpha Su`` at each depth (API RP 2GEO alpha method).

    Reuses :func:`digitalmodel.geotechnical.piles.skin_friction_clay`. The
    effective stress must be positive; at the mudline use a small positive
    value (alpha is then 0.5 (Su/sigma')^-0.25, which tends to zero).
    """
    su = [_finite("undrained_shear_strength", s, nonnegative=True) for s in undrained_shear_strengths]
    sv = _same_length("effective_overburden", effective_overburden, len(su))
    return [skin_friction_clay(s, p).unit_friction_kpa for s, p in zip(su, sv)]


@_finite_result
def unit_end_bearing_clay(undrained_shear_strength: float, bearing_factor: float = 9.0) -> float:
    """Unit end bearing ``q = Nc Su`` (API RP 2GEO Sec. 8.1.3, Nc = 9).

    A pressure: multiply by the tip area for a force. Reuses
    :func:`digitalmodel.geotechnical.piles.end_bearing_clay`.
    """
    return end_bearing_clay(undrained_shear_strength, bearing_factor).unit_bearing_kpa


@dataclass(frozen=True)
class ShaftResistance:
    """Incremental and cumulative resistance at each depth (first entry zero)."""

    increments: tuple[float, ...]
    cumulative: tuple[float, ...]


@_finite_result
def cumulative_shaft_resistance(
    depths: Sequence[float],
    unit_resistance: Sequence[float],
    widths: Sequence[float],
) -> ShaftResistance:
    """Trapezoidal accumulation of a unit resistance along an embedded shaft.

    ``dQ_i = (r_{i-1} + r_i) / 2 * w_i * (z_i - z_{i-1})`` with the width
    ``w_i`` taken at the lower node of each step. For axial skin friction the
    width is the perimeter ``pi D``; for lateral soil resistance it is the
    projected width ``D``. A negative width raises ``ValueError``.
    """
    z = _depths(depths)
    r = _same_length("unit_resistance", unit_resistance, len(z))
    w = _same_length("widths", widths, len(z))
    if any(wi < 0 for wi in w):
        raise ValueError("widths must be >= 0")
    inc = [0.0]
    cum = [0.0]
    for i in range(1, len(z)):
        d = (r[i - 1] + r[i]) / 2 * (w[i] * (z[i] - z[i - 1]))
        inc.append(d)
        cum.append(cum[-1] + d)
    return ShaftResistance(tuple(inc), tuple(cum))


@_finite_result
def factored_resistance(resistance: float, factor_of_safety: float) -> float:
    """Allowable resistance: ultimate resistance divided by a factor of safety."""
    return _finite("resistance", resistance) / _finite("factor_of_safety", factor_of_safety, positive=True)


# ---------------------------------------------------------------------------
# Cement bond
# ---------------------------------------------------------------------------


@_finite_result
def cement_bonded_length(conductor_penetration: float, top_of_cement_depth: float) -> float:
    """Length of cement between conductor and casing above the conductor shoe.

    ``max(L_conductor - z_TOC, 0)``, both measured from the same datum (the
    mudline). Zero when the cement top is below the conductor shoe.
    """
    lc = _finite("conductor_penetration", conductor_penetration)
    toc = _finite("top_of_cement_depth", top_of_cement_depth)
    return lc - toc if lc - toc >= 0 else 0.0


@_finite_result
def cement_bond_capacity(casing_outer_diameter: float, bond_stress: float, bonded_length: float) -> float:
    """Axial cement shear bond capacity on the casing OD: ``pi D f_ba L``.

    With D in m, ``f_ba`` in Pa and L in m the result is in N.
    """
    d = _finite("casing_outer_diameter", casing_outer_diameter, positive=True)
    f = _finite("bond_stress", bond_stress, nonnegative=True)
    length = _finite("bonded_length", bonded_length, nonnegative=True)
    return d * math.pi * f * length


# ---------------------------------------------------------------------------
# Jetted conductor
# ---------------------------------------------------------------------------


@_finite_result
def jetted_conductor_capacity(
    weight_on_bit_kn: float,
    average_undrained_shear_strength: float,
    diameter: float,
    penetration: float,
    time_days: float,
    *,
    setup_factor: float = 0.055,
    time_cap_days: float | None = 10.0,
) -> float:
    """Axial capacity of a jetted conductor ``t`` days after jetting (SPE 77357, 2002).

    ``Q(t) = Q0 + k Su_avg (2 + log10 t) pi D z``

    ``Q0`` is the weight on bit while jetting in kN (:func:`weight_on_bit`
    returns N for a weight in N; divide it by 1000),
    ``Su_avg`` the undrained shear strength averaged over the penetration
    ``z`` (see :func:`depth_averaged_profile`), ``k`` the set-up factor
    (0.055 was derived for Gulf of Mexico clays). At ``t = 0.01`` day the
    set-up term is zero. The correlation is stated for about 10 days; by
    default ``t`` is capped there (pass ``time_cap_days=None`` to apply it
    beyond, at the caller's risk). Units: ``Q0`` in kN, ``Su`` in kPa, ``D``
    and ``z`` in m; the result is in kN.
    """
    q0 = _finite("weight_on_bit_kn", weight_on_bit_kn)
    su = _finite("average_undrained_shear_strength", average_undrained_shear_strength, nonnegative=True)
    d = _finite("diameter", diameter, positive=True)
    z = _finite("penetration", penetration, nonnegative=True)
    t = _finite("time_days", time_days, positive=True)
    k = _finite("setup_factor", setup_factor, nonnegative=True)
    if time_cap_days is not None:
        t = min(t, _finite("time_cap_days", time_cap_days, positive=True))
    return q0 + (k * su) * (2 + math.log10(t)) * math.pi * d * z


# ---------------------------------------------------------------------------
# Lateral (Matlock soft clay)
# ---------------------------------------------------------------------------


@_finite_result
def matlock_shallow_pressure(
    undrained_shear_strength: float,
    effective_vertical_stress: float,
    depth: float,
    diameter: float,
    j: float = 0.5,
) -> float:
    """Shallow-wedge ultimate soil pressure ``3 Su + sigma'_v + J Su z / D`` (Matlock 1970).

    A pressure (force per projected area). ``J`` is 0.5 for soft clays and
    about 0.25 for stiffer clays.
    """
    su = _finite("undrained_shear_strength", undrained_shear_strength, nonnegative=True)
    sv = _finite("effective_vertical_stress", effective_vertical_stress, nonnegative=True)
    z = _finite("depth", depth, nonnegative=True)
    d = _finite("diameter", diameter, positive=True)
    jj = _finite("j", j, nonnegative=True)
    return 3 * su + sv + jj * su * z / d


@_finite_result
def matlock_deep_pressure(undrained_shear_strength: float) -> float:
    """Deep flow-around ultimate soil pressure ``9 Su`` (Matlock 1970)."""
    return 9 * _finite("undrained_shear_strength", undrained_shear_strength, nonnegative=True)


@_finite_result
def matlock_ultimate_pressure(
    undrained_shear_strength: float,
    effective_vertical_stress: float,
    depth: float,
    diameter: float,
    j: float = 0.5,
) -> float:
    """Ultimate lateral soil pressure in soft clay, the lesser of the two mechanisms."""
    return min(
        matlock_shallow_pressure(undrained_shear_strength, effective_vertical_stress, depth, diameter, j),
        matlock_deep_pressure(undrained_shear_strength),
    )


# ---------------------------------------------------------------------------
# Torsion
# ---------------------------------------------------------------------------


@_finite_result
def shaft_torsional_resistance(
    axial_increments: Sequence[float], diameters: Sequence[float]
) -> ShaftResistance:
    """Torsional soil resistance from skin friction acting at the shaft radius.

    ``dT_i = dQ_i D_i / 2``; returns increments and their running sum. A
    negative diameter raises ``ValueError``.
    """
    q = [_finite("axial_increment", v) for v in axial_increments]
    d = _same_length("diameters", diameters, len(q))
    if any(di < 0 for di in d):
        raise ValueError("diameters must be >= 0")
    inc = [qi * di / 2 for qi, di in zip(q, d)]
    cum: list[float] = []
    for i, v in enumerate(inc):
        cum.append(v if i == 0 else cum[-1] + v)
    return ShaftResistance(tuple(inc), tuple(cum))


@_finite_result
def tube_torsional_yield_torque(outer_diameter: float, inner_diameter: float, shear_stress: float) -> float:
    """Torque at which the outer fibre of a tube reaches ``shear_stress``.

    ``T = tau J / (Do / 2)`` with ``J = pi (Do^4 - Di^4) / 32``.
    """
    do = _finite("outer_diameter", outer_diameter, positive=True)
    di = _finite("inner_diameter", inner_diameter, nonnegative=True)
    if di >= do:
        raise ValueError("inner_diameter must be smaller than outer_diameter")
    tau = _finite("shear_stress", shear_stress, nonnegative=True)
    polar = math.pi * (do**4 - di**4) / 32
    return tau * polar / (do / 2)
