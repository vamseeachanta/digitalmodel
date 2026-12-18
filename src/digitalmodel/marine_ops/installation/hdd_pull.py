# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Pullback tension and pipe stress for a horizontal directional drilled crossing.

Path: a straight tangent down from the pipe side, an arc to horizontal, a level
run, an arc up and a straight tangent to the rig. Both arcs share one radius.

Method: statics of a flexible pipe in a mud-filled hole, derived here and not taken
from a design standard. With arc length s measured from the pipe side, inclination
theta (positive uphill in the pull direction) and curvature k = d(theta)/ds:

    n     = | T k - w cos(theta) |                 wall reaction per unit length
    dT/ds = mu n + pi D tau + w sin(theta)         tension gradient

w is the weight of pipe, coating and ballast less the displaced mud (negative when
the pipe floats), mu the hole friction factor and tau the mud shear stress on the
pipe. The wall reaction uses both the weight and the belt effect of tension in the
arcs. The extra reaction needed to bend a stiff pipe to the hole radius is NOT
included: it raises the pull force for large, thick pipe on a tight radius.

Not covered: pipe on rollers outside the hole, break-over at entry, hole collapse,
start-up after a stop, mud pressure in the annulus, coating damage and rig choice.
Published design guides (for example ASCE Manual of Practice 108) cover these and
give project values for friction and mud shear; none is built in here.

Units: m, kg/m3, kPa, MPa, degrees and kN as named. Every input is required unless
it has a neutral default.
"""

from __future__ import annotations

from dataclasses import dataclass, field, fields
import math

GRAVITY_M_S2 = 9.80665  # Standard gravity, exact by definition.


def _check(record: object, *, positive: tuple[str, ...], nonnegative: tuple[str, ...]) -> None:
    for item in fields(record):
        value = getattr(record, item.name)
        if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
            raise ValueError(f"{item.name} must be a finite number")
        if item.name in positive and value <= 0:
            raise ValueError(f"{item.name} must be positive")
        if item.name in nonnegative and value < 0:
            raise ValueError(f"{item.name} must be nonnegative")


@dataclass(frozen=True)
class HddPath:
    """Drill path from the pipe side to the rig side, both ends at one ground level.

    Args:
        pipe_side_angle_deg: Hole angle below horizontal where the pipe enters.
        rig_side_angle_deg: Hole angle below horizontal at the rig.
        depth_m: Depth of the level run below ground level.
        bend_radius_m: Radius of both arcs.
        level_length_m: Length of the level run between the arcs.
    """

    pipe_side_angle_deg: float
    rig_side_angle_deg: float
    depth_m: float
    bend_radius_m: float
    level_length_m: float = 0.0

    def __post_init__(self) -> None:
        _check(self, positive=("pipe_side_angle_deg", "rig_side_angle_deg", "depth_m",
                               "bend_radius_m"), nonnegative=("level_length_m",))
        for name in ("pipe_side_angle_deg", "rig_side_angle_deg"):
            if getattr(self, name) >= 90:
                raise ValueError(f"{name} must be below 90 degrees")
            if self._tangent(getattr(self, name)) < 0:
                raise ValueError(f"depth_m is less than the drop of the arc at {name}")

    def _tangent(self, angle_deg: float) -> float:
        """Length of a straight tangent: (depth - R (1 - cos a)) / sin a."""
        angle = math.radians(angle_deg)
        drop = self.bend_radius_m * (1 - math.cos(angle))
        return (self.depth_m - drop) / math.sin(angle)

    def segments(self) -> list[tuple[str, float, float, float]]:
        """Return (name, length [m], start inclination [rad], curvature [1/m])."""
        down, up = math.radians(self.pipe_side_angle_deg), math.radians(self.rig_side_angle_deg)
        radius = self.bend_radius_m
        return [
            ("pipe_side_tangent", self._tangent(self.pipe_side_angle_deg), -down, 0.0),
            ("pipe_side_arc", radius * down, -down, 1 / radius),
            ("level", self.level_length_m, 0.0, 0.0),
            ("rig_side_arc", radius * up, 0.0, 1 / radius),
            ("rig_side_tangent", self._tangent(self.rig_side_angle_deg), up, 0.0),
        ]

    @property
    def drilled_length_m(self) -> float:
        """Length along the hole."""
        return sum(length for _, length, _, _ in self.segments())

    @property
    def horizontal_length_m(self) -> float:
        """Distance between the two ground points."""
        total = self.level_length_m
        for angle_deg in (self.pipe_side_angle_deg, self.rig_side_angle_deg):
            angle = math.radians(angle_deg)
            total += (self._tangent(angle_deg) * math.cos(angle)
                      + self.bend_radius_m * math.sin(angle))
        return total


@dataclass(frozen=True)
class HddPipe:
    """Steel pipe, coating and the fluids in and around it."""

    outer_diameter_m: float
    wall_thickness_m: float
    steel_density_kg_m3: float
    mud_density_kg_m3: float
    coating_thickness_m: float = 0.0
    coating_density_kg_m3: float = 0.0
    ballast_density_kg_m3: float = 0.0
    ballast_fill_fraction: float = 0.0

    def __post_init__(self) -> None:
        _check(self, positive=("outer_diameter_m", "wall_thickness_m", "steel_density_kg_m3",
                               "mud_density_kg_m3"),
               nonnegative=("coating_thickness_m", "coating_density_kg_m3",
                            "ballast_density_kg_m3", "ballast_fill_fraction"))
        if 2 * self.wall_thickness_m >= self.outer_diameter_m:
            raise ValueError("wall_thickness_m must be less than half the diameter")
        if self.ballast_fill_fraction > 1:
            raise ValueError("ballast_fill_fraction must not exceed 1")

    @property
    def steel_area_m2(self) -> float:
        """Cross-section area of the steel."""
        return math.pi * self.wall_thickness_m * (self.outer_diameter_m - self.wall_thickness_m)

    @property
    def coated_diameter_m(self) -> float:
        """Outside diameter over the coating."""
        return self.outer_diameter_m + 2 * self.coating_thickness_m

    @property
    def net_weight_kn_m(self) -> float:
        """Weight in mud; negative when the pipe floats."""
        bore = self.outer_diameter_m - 2 * self.wall_thickness_m
        displaced = math.pi / 4 * self.coated_diameter_m**2
        coating = displaced - math.pi / 4 * self.outer_diameter_m**2
        mass = (self.steel_area_m2 * self.steel_density_kg_m3
                + coating * self.coating_density_kg_m3
                + math.pi / 4 * bore**2 * self.ballast_fill_fraction * self.ballast_density_kg_m3
                - displaced * self.mud_density_kg_m3)
        return mass * GRAVITY_M_S2 / 1000


@dataclass(frozen=True)
class HddPullResult:
    """Tension at the end of each path segment, and the peak."""

    net_weight_kn_m: float
    drilled_length_m: float
    segment_names: tuple[str, ...]
    segment_lengths_m: tuple[float, ...]
    segment_end_tensions_kn: tuple[float, ...]
    pull_force_kn: float
    peak_tension_kn: float
    scope: str = field(default=(
        "flexible-pipe statics; pipe bending stiffness, roller load and start-up "
        "effects are not included"))


def _advance(tension: float, length: float, start: float, curvature: float,
             weight: float, friction: float, drag: float, max_step_m: float) -> tuple[float, float]:
    """Integrate dT/ds over one segment (RK4); return end and peak tension."""
    steps = max(1, math.ceil(length / max_step_m))
    step = length / steps

    def gradient(s: float, t: float) -> float:
        angle = start + curvature * s
        wall = abs(t * curvature - weight * math.cos(angle))
        return friction * wall + drag + weight * math.sin(angle)

    peak = tension
    for index in range(steps):
        s = index * step
        k1 = gradient(s, tension)
        k2 = gradient(s + step / 2, tension + step * k1 / 2)
        k3 = gradient(s + step / 2, tension + step * k2 / 2)
        k4 = gradient(s + step, tension + step * k3)
        tension += step * (k1 + 2 * k2 + 2 * k3 + k4) / 6
        if tension < 0:
            raise ValueError("the pipe would go into compression (it slides in under its own "
                             "weight); add tail tension, because this tension method does not apply")
        peak = max(peak, tension)
    return tension, peak


def hdd_pull_force(
    path: HddPath, pipe: HddPipe, *, friction_factor: float, mud_shear_kpa: float,
    tail_tension_kn: float = 0.0, max_step_m: float = 1.0,
) -> HddPullResult:
    """Return the pull force as the pipe head reaches the rig, with all pipe in the hole.

    Args:
        path: Drill path.
        pipe: Pipe and fluids.
        friction_factor: Friction between pipe and hole wall.
        mud_shear_kpa: Shear stress of the mud on the coated pipe surface.
        tail_tension_kn: Holding tension at the pipe-side entry, for example rollers.
        max_step_m: Largest integration step.

    Raises:
        ValueError: An input is invalid or the pipe would be pushed, not pulled.
    """
    for name, value in (("friction_factor", friction_factor), ("mud_shear_kpa", mud_shear_kpa),
                        ("tail_tension_kn", tail_tension_kn), ("max_step_m", max_step_m)):
        if (isinstance(value, bool) or not isinstance(value, (int, float))
                or not math.isfinite(value) or value < 0):
            raise ValueError(f"{name} must be finite and nonnegative")
    if max_step_m == 0:
        raise ValueError("max_step_m must be positive")
    weight = pipe.net_weight_kn_m
    drag = math.pi * pipe.coated_diameter_m * mud_shear_kpa
    tension = peak = float(tail_tension_kn)
    ends = []
    segments = path.segments()
    for _, length, start, curvature in segments:
        tension, segment_peak = _advance(
            tension, length, start, curvature, weight, friction_factor, drag, max_step_m)
        peak = max(peak, segment_peak)
        ends.append(tension)
    return HddPullResult(
        net_weight_kn_m=weight, drilled_length_m=path.drilled_length_m,
        segment_names=tuple(s[0] for s in segments),
        segment_lengths_m=tuple(s[1] for s in segments),
        segment_end_tensions_kn=tuple(ends), pull_force_kn=tension, peak_tension_kn=peak,
    )


def pullback_stress(
    pipe: HddPipe, *, tension_kn: float, bend_radius_m: float, youngs_modulus_mpa: float,
    external_overpressure_mpa: float = 0.0, allowable_mpa: float | None = None,
) -> dict:
    """Combine tension, bending to the hole radius and external pressure at one section.

    Tension T/A, bending E D/(2 R) and thin-wall hoop -p D/(2 t) combine by the plane
    stress von Mises equation at the tension and compression faces of the bend. The
    larger value is returned. External collapse is not checked.

    Args:
        tension_kn: Pipe tension at the section; use the peak for a bounding check.
        bend_radius_m: Radius of the bent pipe; infinity for a straight section.
        youngs_modulus_mpa: Elastic modulus of the steel.
        external_overpressure_mpa: Mud pressure less internal pressure.
        allowable_mpa: Caller's stress limit; no limit is selected here.
    """
    for name, value in (("tension_kn", tension_kn),
                        ("external_overpressure_mpa", external_overpressure_mpa)):
        if (isinstance(value, bool) or not isinstance(value, (int, float))
                or not math.isfinite(value) or value < 0):
            raise ValueError(f"{name} must be finite and nonnegative")
    limits = {"youngs_modulus_mpa": youngs_modulus_mpa, "allowable_mpa": allowable_mpa}
    for name, value in limits.items():
        if value is not None and (isinstance(value, bool) or not isinstance(value, (int, float))
                                  or not math.isfinite(value) or value <= 0):
            raise ValueError(f"{name} must be finite and positive")
    if (isinstance(bend_radius_m, bool) or not isinstance(bend_radius_m, (int, float))
            or not bend_radius_m > pipe.outer_diameter_m):
        raise ValueError("bend_radius_m must exceed the pipe diameter")
    axial = tension_kn / 1000 / pipe.steel_area_m2
    bending = youngs_modulus_mpa * pipe.outer_diameter_m / (2 * bend_radius_m)
    hoop = -external_overpressure_mpa * pipe.outer_diameter_m / (2 * pipe.wall_thickness_m)

    def mises(longitudinal: float) -> float:
        return math.sqrt(longitudinal**2 - longitudinal * hoop + hoop**2)

    combined = max(mises(axial + bending), mises(axial - bending))
    return {
        "tension_stress_mpa": axial, "bending_stress_mpa": bending, "hoop_stress_mpa": hoop,
        "von_mises_mpa": combined,
        "utilisation": None if allowable_mpa is None else combined / allowable_mpa,
    }
