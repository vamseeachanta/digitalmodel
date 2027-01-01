"""Lateral stiffness of a spud pile in a guide with clearance, for a moored barge.

A spud in a guide with a clearance acts as a gap followed by a cantilever: no load while the guide moves
within the clearance, then the pile bends as a cantilever fixed at the assumed point of fixity below the
mudline and loaded at the guide:

    k = 3 E I / L^3,   L = guide height above the mudline + depth to fixity.

The formula is elementary beam theory. The depth to fixity is not computed here; it is a required input with
a source label (for example UFC 4-159-03 or API RP 2GEO, to be checked by the user), and so are the clearance
and the modulus. Nothing is defaulted. L changes with the water level and the draft of the barge, because
the guide rides on the barge: ``free_length_m`` finds it for one tide and draft.

Units: m, kN, kPa (kN/m^2). The load-deflection curve is symmetric: a guide clearance ``c`` is the free
movement in either direction from the centred position. Not modelled: soil stiffness above the fixity point,
local guide and pile wall stiffness, friction, tube self-weight and axial load (P-delta).
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Sequence

from digitalmodel.common.validate import finite, non_negative, positive


@dataclass(frozen=True)
class Sourced:
    """An input with the source it was taken from."""

    value: float
    source: str

    def __post_init__(self) -> None:
        object.__setattr__(self, "value", finite("sourced value", self.value))
        if not self.source or not self.source.strip():
            raise ValueError("a sourced value needs its source label")


@dataclass(frozen=True)
class RoundTube:
    """Round steel tube, outside diameter and wall thickness in metres."""

    outside_diameter_m: float
    wall_thickness_m: float

    def __post_init__(self) -> None:
        object.__setattr__(self, "outside_diameter_m", positive("outside diameter", self.outside_diameter_m))
        object.__setattr__(self, "wall_thickness_m", positive("wall thickness", self.wall_thickness_m))
        if 2 * self.wall_thickness_m >= self.outside_diameter_m:
            raise ValueError("the wall must be thinner than the radius")

    @property
    def second_moment_m4(self) -> float:
        d_in = self.outside_diameter_m - 2 * self.wall_thickness_m
        return math.pi / 64.0 * (self.outside_diameter_m**4 - d_in**4)

    @property
    def section_modulus_m3(self) -> float:
        return self.second_moment_m4 / (self.outside_diameter_m / 2.0)


def free_length_m(
    *,
    guide_height_above_keel_m: float,
    draft_m: float,
    water_level_m: float,
    mudline_m: float,
    fixity_depth: Sourced,
) -> float:
    """Length from the guide to the point of fixity: guide height above the mudline plus the fixity depth.

    The guide sits ``guide_height_above_keel_m`` above the barge keel; the keel is at ``water_level_m -
    draft_m``. Levels are on one datum, up positive. ``mudline_m`` is the seabed level on that datum.
    """
    height = finite("guide height", guide_height_above_keel_m)
    draft = non_negative("draft", draft_m)
    level = finite("water level", water_level_m)
    mudline = finite("mudline", mudline_m)
    positive("fixity depth", fixity_depth.value)
    if draft > level - mudline:
        raise ValueError("draft places the keel below the mudline")
    above_mud = level - draft + height - mudline
    if above_mud <= 0:
        raise ValueError("the guide is at or below the mudline")
    return above_mud + fixity_depth.value


@dataclass(frozen=True)
class SpudResponse:
    """Stiffness, curve and stresses of one spud at one free length."""

    free_length_m: float
    stiffness_kn_per_m: float
    clearance_m: float
    tube: RoundTube

    def __post_init__(self) -> None:
        object.__setattr__(self, "free_length_m", positive("free length", self.free_length_m))
        object.__setattr__(self, "stiffness_kn_per_m", positive("stiffness", self.stiffness_kn_per_m))
        object.__setattr__(self, "clearance_m", non_negative("clearance", self.clearance_m))

    def load_kn(self, deflection_m: float) -> float:
        """Guide load for a guide movement from the centred position; odd in the deflection."""
        deflection_m = finite("deflection_m", deflection_m)
        gap = abs(deflection_m) - self.clearance_m
        if gap <= 0:
            return 0.0
        return math.copysign(self.stiffness_kn_per_m * gap, deflection_m)

    def deflection_m(self, load_kn: float) -> float:
        """Guide movement for a load: the clearance plus the elastic bend."""
        load_kn = finite("load_kn", load_kn)
        if load_kn == 0:
            return 0.0
        return math.copysign(self.clearance_m + abs(load_kn) / self.stiffness_kn_per_m, load_kn)

    def moment_knm(self, load_kn: float) -> float:
        """Bending moment at the point of fixity, the largest in the cantilever: F x L."""
        return abs(finite("load_kn", load_kn)) * self.free_length_m

    def stress_kpa(self, load_kn: float) -> float:
        """Extreme-fibre bending stress at the point of fixity: M / Z."""
        return self.moment_knm(load_kn) / self.tube.section_modulus_m3

    def load_at_stress_kn(self, stress_kpa: float) -> float:
        """Guide load at which the bending stress at fixity reaches a stress, for example an allowable stress."""
        return positive("stress", stress_kpa) * self.tube.section_modulus_m3 / self.free_length_m

    def spring_table(self, max_deflection_m: float) -> list[tuple[float, float]]:
        """Piecewise-linear (deflection m, load kN) points from -max to +max, with the corners at +-clearance.

        Between the corner points the load is zero (the gap). Beyond them it is linear, so five points are
        exact.
        """
        top = positive("max deflection", max_deflection_m)
        if top <= self.clearance_m:
            raise ValueError("max deflection must exceed the clearance to show the stiffness")
        c = self.clearance_m
        f = self.load_kn(top)
        if c == 0:
            return [(-top, -f), (0.0, 0.0), (top, f)]
        return [(-top, -f), (-c, 0.0), (c, 0.0), (top, f)]


def spud_response(
    tube: RoundTube,
    length_m: float,
    *,
    youngs_modulus: Sourced,
    clearance: Sourced,
) -> SpudResponse:
    """Response of one spud for a free length ``length_m`` (see ``free_length_m``).

    ``youngs_modulus`` is in kPa (kN/m^2); steel is about 2.0e8 kPa, to be sourced by the user.
    ``clearance`` is the free guide movement in m in either direction, and may be zero.
    """
    length = positive("free length", length_m)
    positive("Young's modulus", youngs_modulus.value)
    if clearance.value < 0:
        raise ValueError("the clearance must not be negative")
    k = 3.0 * youngs_modulus.value * tube.second_moment_m4 / length**3
    return SpudResponse(length, k, float(clearance.value), tube)


@dataclass(frozen=True)
class SensitivityRow:
    fixity_depth_m: float
    clearance_m: float
    free_length_m: float
    stiffness_kn_per_m: float
    load_kn: float
    stress_kpa: float


def sensitivity(
    tube: RoundTube,
    guide_above_mudline_m: float,
    *,
    youngs_modulus: Sourced,
    fixity_depths_m: Sequence[float],
    clearances_m: Sequence[float],
    deflection_m: float,
    source_label: str = "sensitivity case",
) -> list[SensitivityRow]:
    """Stiffness, load and stress at one guide deflection for each fixity depth and clearance.

    The two inputs are varied together, one row per pair. Use it to see how much the answer depends on the
    assumed point of fixity and on the guide wear.
    """
    deflection_m = finite("deflection_m", deflection_m)
    rows = []
    for depth in fixity_depths_m:
        for gap in clearances_m:
            length = positive("guide height", guide_above_mudline_m) + positive("fixity depth", depth)
            r = spud_response(tube, length, youngs_modulus=youngs_modulus, clearance=Sourced(gap, source_label))
            f = abs(r.load_kn(deflection_m))
            rows.append(SensitivityRow(depth, gap, length, r.stiffness_kn_per_m, f, r.stress_kpa(f)))
    return rows
