# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Bearing, sliding and overturning checks for a gravity base or mudmat (#264).

``check_gravity_base`` takes a rectangular or circular base under vertical load V,
horizontal load H and moment M, in drained or undrained soil, at any embedment up to
the base width. ``size_gravity_base`` repeats the check over a list of widths.

Method:
* Bearing and sliding capacities come from ``mudmat.mudmat_bearing_capacity``.
  The mixed formulation uses Brinch Hansen (1970) factors with Vesic (1973)
  drained sq = 1 + (B'/L') tan(phi) for positive phi (Lyamin et al., Table 1).
* M at the base is the given moment plus H times its height above the base, and the
  load eccentricity is e = M / V.
* A circular base of radius R is replaced by its effective area: the part of the
  circle whose centroid is under the load, A' = 2 [R^2 acos(e/R) - e sqrt(R^2 - e^2)].
  A rectangle of equal area stands in for it, with the side ratio of the lens,
  b / l = (R - e) / sqrt(R^2 - e^2).
* Overturning compares V times the distance from the centre to the edge with M.

The caller supplies one factor of safety for each check; none is selected here. Not
covered: skirts and passive earth pressure, layered soil, cyclic degradation,
settlement, moment about two axes, uplift and on-bottom stability while flooding.

Units: m, kN, kN m, kPa, kN/m3 and degrees.
"""

from __future__ import annotations

from collections.abc import Sequence
from dataclasses import dataclass, fields, replace
import math
from numbers import Real
from typing import Literal

from digitalmodel.common.limits import within_limit

from .mudmat import mudmat_bearing_capacity


def _number(name: str, value: object, *, positive: bool) -> None:
    if isinstance(value, bool) or not isinstance(value, Real) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number")
    if value < 0 or (positive and value == 0):
        raise ValueError(f"{name} must be {'positive' if positive else 'nonnegative'}")


@dataclass(frozen=True)
class GravityBase:
    """Plan size and embedment. ``length_m`` None means a circle of diameter ``width_m``.

    The moment acts across the width, which is the weaker direction of a rectangle.
    """

    width_m: float
    length_m: float | None = None
    embedment_m: float = 0.0

    def __post_init__(self) -> None:
        _number("width_m", self.width_m, positive=True)
        _number("embedment_m", self.embedment_m, positive=False)
        if self.length_m is not None:
            _number("length_m", self.length_m, positive=True)
            if self.length_m < self.width_m:
                raise ValueError("length_m must not be less than width_m")
        if self.embedment_m > self.width_m:
            raise ValueError("embedment_m must not exceed width_m: the depth factors stop there")


@dataclass(frozen=True)
class BaseLoads:
    """Loads for one case. Give V as the submerged weight plus any vertical action."""

    vertical_kn: float
    horizontal_kn: float = 0.0
    moment_knm: float = 0.0
    horizontal_height_m: float = 0.0

    def __post_init__(self) -> None:
        for item in fields(self):
            value = getattr(self, item.name)
            _number(item.name, value, positive=item.name == "vertical_kn")
            object.__setattr__(self, item.name, float(value))

    @property
    def base_moment_knm(self) -> float:
        """Moment at base level; both parts are taken to act the same way."""
        return self.moment_knm + self.horizontal_kn * self.horizontal_height_m


@dataclass(frozen=True)
class BaseSoil:
    """Uniform soil. Undrained uses ``undrained_strength_kpa``; drained uses the rest."""

    condition: Literal["undrained", "drained"]
    submerged_unit_weight_kn_m3: float
    undrained_strength_kpa: float | None = None
    friction_angle_deg: float | None = None
    cohesion_kpa: float = 0.0
    interface_friction_angle_deg: float | None = None

    def __post_init__(self) -> None:
        if self.condition not in ("undrained", "drained"):
            raise ValueError("condition must be 'undrained' or 'drained'")
        _number("submerged_unit_weight_kn_m3", self.submerged_unit_weight_kn_m3, positive=False)
        drained_only = (self.friction_angle_deg, self.interface_friction_angle_deg)
        if self.condition == "undrained":
            if any(value is not None for value in drained_only) or self.cohesion_kpa != 0:
                raise ValueError("drained parameters are not accepted for an undrained check")
            _number("undrained_strength_kpa", self.undrained_strength_kpa, positive=True)
            return
        if self.undrained_strength_kpa is not None:
            raise ValueError("undrained_strength_kpa is not accepted for a drained check")
        _number("friction_angle_deg", self.friction_angle_deg, positive=True)
        _number("cohesion_kpa", self.cohesion_kpa, positive=False)
        if self.friction_angle_deg >= 50:
            raise ValueError("friction_angle_deg must be below 50")
        if self.interface_friction_angle_deg is not None:
            _number("interface_friction_angle_deg", self.interface_friction_angle_deg, positive=True)
            if self.interface_friction_angle_deg > self.friction_angle_deg:
                raise ValueError("the interface angle must not exceed the soil friction angle")


@dataclass(frozen=True)
class SafetyFactors:
    """Required ratio of capacity to load for each check."""

    bearing: float
    sliding: float
    overturning: float

    def __post_init__(self) -> None:
        for item in fields(self):
            _number(item.name, getattr(self, item.name), positive=True)


@dataclass(frozen=True)
class GravityBaseResult:
    """Capacities, ratios of capacity to load and pass flags for one base."""

    base: GravityBase
    eccentricity_m: float
    effective_width_m: float
    effective_length_m: float
    effective_area_m2: float
    effective_area_ratio: float
    bearing_capacity_kn: float
    sliding_capacity_kn: float
    restoring_moment_knm: float
    bearing_ratio: float
    sliding_ratio: float
    overturning_ratio: float
    bearing_pass: bool
    sliding_pass: bool
    overturning_pass: bool
    notes: tuple[str, ...] = ()

    @property
    def passes(self) -> bool:
        """True when all three checks pass."""
        return self.bearing_pass and self.sliding_pass and self.overturning_pass


def circular_effective_area(diameter_m: float, eccentricity_m: float) -> tuple[float, float, float]:
    """Return (area, width, length) of the rectangle standing in for a loaded circle."""
    _number("diameter_m", diameter_m, positive=True)
    _number("eccentricity_m", eccentricity_m, positive=False)
    radius, e = diameter_m / 2, eccentricity_m
    if e >= radius:
        raise ValueError("the load falls outside the circular base")
    half_chord = math.sqrt(radius**2 - e**2)
    area = 2 * (radius**2 * math.acos(e / radius) - e * half_chord)
    ratio = (radius - e) / half_chord
    length = math.sqrt(area / ratio)
    return area, length * ratio, length


def check_gravity_base(
    base: GravityBase, loads: BaseLoads, soil: BaseSoil, factors: SafetyFactors
) -> GravityBaseResult:
    """Check one base under one load case.

    A load outside the base fails overturning and has no bearing or sliding capacity;
    this is returned as a failed result, not raised. A ratio without a load is infinite.
    """
    moment = loads.base_moment_knm
    e = moment / loads.vertical_kn
    edge = base.width_m / 2
    restoring = loads.vertical_kn * edge
    overturning = math.inf if moment == 0 else restoring / moment
    gross = (math.pi / 4 * base.width_m**2 if base.length_m is None
             else base.width_m * base.length_m)
    if e >= edge:
        return GravityBaseResult(
            base, e, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, restoring, 0.0, 0.0, overturning,
            False, False, False, ("the load falls outside the base: it overturns",))
    if base.length_m is None:
        area, width, length = circular_effective_area(base.width_m, e)
    else:
        width, length = base.width_m - 2 * e, base.length_m
        area = width * length
    short, long = sorted((width, length))
    capacity = mudmat_bearing_capacity(
        width_b_m=short, length_l_m=long, embedment_depth_m=base.embedment_m,
        condition=soil.condition, submerged_unit_weight_kn_m3=soil.submerged_unit_weight_kn_m3,
        vertical_load_kn=loads.vertical_kn, horizontal_load_kn=loads.horizontal_kn,
        undrained_shear_strength_kpa=soil.undrained_strength_kpa,
        friction_angle_deg=soil.friction_angle_deg, effective_cohesion_kpa=soil.cohesion_kpa,
        interface_friction_angle_deg=soil.interface_friction_angle_deg,
    )
    bearing = capacity.vertical_capacity_kn / loads.vertical_kn
    sliding = (math.inf if loads.horizontal_kn == 0
               else capacity.sliding_capacity_kn / loads.horizontal_kn)
    notes = list(capacity.notes)
    if base.embedment_m > short:
        notes.append("embedment exceeds the effective width: depth factors use atan(embedment / effective width)")
    return GravityBaseResult(
        base=base,
        eccentricity_m=e,
        effective_width_m=width,
        effective_length_m=length,
        effective_area_m2=area,
        effective_area_ratio=area / gross,
        bearing_capacity_kn=capacity.vertical_capacity_kn,
        sliding_capacity_kn=capacity.sliding_capacity_kn,
        restoring_moment_knm=restoring,
        bearing_ratio=bearing,
        sliding_ratio=sliding,
        overturning_ratio=overturning,
        bearing_pass=within_limit(factors.bearing, bearing),
        sliding_pass=within_limit(factors.sliding, sliding),
        overturning_pass=within_limit(factors.overturning, overturning),
        notes=tuple(notes),
    )


def size_gravity_base(
    base: GravityBase, width_candidates_m: Sequence[float], loads: BaseLoads,
    soil: BaseSoil, factors: SafetyFactors,
) -> tuple[GravityBaseResult | None, tuple[GravityBaseResult, ...]]:
    """Check every width and return (smallest passing result or None, all results).

    ``base`` sets the shape: a circle stays a circle, a rectangle keeps its side ratio,
    and the embedment is unchanged. Loads do not change with width, so add the weight of
    a larger base yourself. Only the listed widths are considered.
    """
    widths = tuple(width_candidates_m)
    for width in widths:
        _number("width_candidates_m", width, positive=True)
    if not widths or any(b <= a for a, b in zip(widths, widths[1:])):
        raise ValueError("width_candidates_m must be nonempty and strictly increasing")
    aspect = None if base.length_m is None else base.length_m / base.width_m
    results = tuple(
        check_gravity_base(
            replace(base, width_m=width, length_m=None if aspect is None else max(width, aspect * width)),
            loads, soil, factors)
        for width in widths
    )
    return next((result for result in results if result.passes), None), results
