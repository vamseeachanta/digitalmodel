# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Quasi-static screening of steel pipeline landfalls in m, kN and MPa.

Weights are positive downwards. Pull stresses are elastic longitudinal
stresses in steel alone. Friction contributes through the tension balance.
See docs/domains/installation/shore-approach.md for assumptions, worked
examples and the limits of the screening relative to design standards.
"""

from dataclasses import dataclass, replace
import math

from digitalmodel.installation.pipelay import (
    axial_stress,
    bending_stress_from_radius,
    submerged_weight_per_length,
)
from digitalmodel.installation.pipelay.integrity import G_STANDARD
from digitalmodel.common.limits import within_limit

_N_PER_KN = 1000.0
_KPA_PER_MPA = 1000.0


def _positive(*, allow_zero: bool = False, **values: float) -> None:
    for name, value in values.items():
        if not math.isfinite(value) or value < 0 or (value == 0 and not allow_zero):
            bound = "nonnegative" if allow_zero else "positive"
            raise ValueError(f"{name} must be finite and {bound}")


@dataclass(frozen=True)
class ShorePipe:
    """Steel tube with optional uniform concrete weight coating (CWC).

    The outside diameter and wall thickness refer to steel. Material
    defaults are illustrative and can be overridden for the project.
    """

    outer_diameter_m: float
    wall_thickness_m: float
    youngs_modulus_mpa: float = 207_000.0
    steel_density_kg_m3: float = 7850.0
    cwc_thickness_m: float = 0.0
    cwc_density_kg_m3: float = 3000.0

    def __post_init__(self) -> None:
        _positive(
            outer_diameter_m=self.outer_diameter_m,
            wall_thickness_m=self.wall_thickness_m,
            youngs_modulus_mpa=self.youngs_modulus_mpa,
            steel_density_kg_m3=self.steel_density_kg_m3,
            cwc_density_kg_m3=self.cwc_density_kg_m3,
        )
        _positive(allow_zero=True, cwc_thickness_m=self.cwc_thickness_m)
        if self.bore_m <= 0:
            raise ValueError("Wall thickness must leave a positive bore")

    @property
    def bore_m(self) -> float:
        return self.outer_diameter_m - 2 * self.wall_thickness_m

    @property
    def coated_diameter_m(self) -> float:
        return self.outer_diameter_m + 2 * self.cwc_thickness_m

    @property
    def steel_area_m2(self) -> float:
        return (
            math.pi
            * self.wall_thickness_m
            * (self.outer_diameter_m - self.wall_thickness_m)
        )

    def submerged_weight_kn_m(
        self, *, external_density_kg_m3: float, contents_density_kg_m3: float = 0.0
    ) -> float:
        """Fully immersed weight in water or drill mud, before buoyancy aids.

        Use the mean contents density over the bore, zero for an empty string.
        Setting the external density to zero gives the in-air weight.
        """
        _positive(
            allow_zero=True,
            external_density_kg_m3=external_density_kg_m3,
            contents_density_kg_m3=contents_density_kg_m3,
        )
        concrete_area = (
            math.pi
            * self.cwc_thickness_m
            * (self.outer_diameter_m + self.cwc_thickness_m)
        )
        mass_kg_m = (
            self.steel_density_kg_m3 * self.steel_area_m2
            + self.cwc_density_kg_m3 * concrete_area
            + contents_density_kg_m3 * math.pi * self.bore_m**2 / 4
        )
        return (
            submerged_weight_per_length(
                mass_kg_m * G_STANDARD, self.coated_diameter_m, external_density_kg_m3
            )
            / _N_PER_KN
        )

    def _span_stress_mpa(self, load_kn_m: float, span_m: float) -> float:
        """Simply supported span under uniform transverse load, M/Z."""
        diameter = self.outer_diameter_m
        modulus_m3 = math.pi * (diameter**4 - self.bore_m**4) / (32 * diameter)
        return abs(load_kn_m) * span_m**2 / (8 * modulus_m3 * _KPA_PER_MPA)

    def _stress(
        self, tension_kn: float, radius_m: float | None, span_stress_mpa: float = 0.0
    ) -> dict:
        axial = axial_stress(tension_kn, self.steel_area_m2) / _KPA_PER_MPA
        bending = span_stress_mpa
        if radius_m is not None:
            if radius_m <= self.coated_diameter_m / 2:
                raise ValueError("Bend radius must exceed the coated pipe radius")
            bending += bending_stress_from_radius(
                self.outer_diameter_m, radius_m, self.youngs_modulus_mpa
            )
        return {
            "axial_mpa": axial,
            "bending_mpa": bending,
            "combined_mpa": axial + bending,
        }


@dataclass(frozen=True)
class BuoyancySegment:
    """Uniform tow or sinking reach, flooded with a volume fraction of local water."""

    length_m: float
    flood_fraction: float = 0.0
    buoyancy_kn_m: float = 0.0
    water_density_kg_m3: float = 1025.0

    def __post_init__(self) -> None:
        _positive(length_m=self.length_m, water_density_kg_m3=self.water_density_kg_m3)
        _positive(allow_zero=True, buoyancy_kn_m=self.buoyancy_kn_m)
        if not 0 <= self.flood_fraction <= 1:
            raise ValueError("flood_fraction must be in [0, 1]")


def flotation_profile(pipe: ShorePipe, segments: list[BuoyancySegment]) -> list[dict]:
    """Resolve net submerged line weight and vertical tendency by chainage."""
    if not segments:
        raise ValueError("At least one buoyancy segment is required")
    profile = []
    start = 0.0
    for segment in segments:
        density = segment.water_density_kg_m3
        weight = (
            pipe.submerged_weight_kn_m(
                external_density_kg_m3=density,
                contents_density_kg_m3=density * segment.flood_fraction,
            )
            - segment.buoyancy_kn_m
        )
        if math.isclose(weight, 0, abs_tol=1e-12):
            weight = 0.0
            state = "neutral"
        else:
            state = "sinking" if weight > 0 else "floating"
        end = start + segment.length_m
        profile.append(
            {
                "start_m": start,
                "end_m": end,
                "net_weight_kn_m": weight,
                "state": state,
            }
        )
        start = end
    return profile


def required_cwc_thickness_m(
    pipe: ShorePipe,
    *,
    target_weight_kn_m: float,
    flood_fraction: float = 0.0,
    water_density_kg_m3: float = 1025.0,
) -> float:
    """Minimum total radial CWC for a nonnegative submerged weight without aids."""
    _positive(allow_zero=True, target_weight_kn_m=target_weight_kn_m)
    _positive(water_density_kg_m3=water_density_kg_m3)
    if not 0 <= flood_fraction <= 1:
        raise ValueError("flood_fraction must be in [0, 1]")
    bare = replace(pipe, cwc_thickness_m=0.0).submerged_weight_kn_m(
        external_density_kg_m3=water_density_kg_m3,
        contents_density_kg_m3=water_density_kg_m3 * flood_fraction,
    )
    if bare >= target_weight_kn_m:
        return 0.0
    contrast = pipe.cwc_density_kg_m3 - water_density_kg_m3
    if contrast <= 0:
        raise ValueError("CWC must be denser than water to add submerged weight")
    area_m2 = (target_weight_kn_m - bare) * _N_PER_KN / (G_STANDARD * contrast)
    radius = pipe.outer_diameter_m / 2
    return math.sqrt(radius**2 + area_m2 / math.pi) - radius


@dataclass(frozen=True)
class RouteSegment:
    """Describe an ordered segment, from pipe tail towards the shore winch.

    Args:
        length_m: Actual supported arc length, not horizontal projection.
        weight_kn_m: In-air or immersed weight before additional buoyancy aids.
        friction: Sliding or equivalent roller resistance divided by normal load.
        rise_m: Elevation increase towards the winch; negative is downhill.
        buoyancy_kn_m: Distributed net upward force from additional aids.
        bend_radius_m: Local beach bend radius for the stress envelope only.
        roller_spacing_m: Simply supported roller span for local bending.
    """

    length_m: float
    weight_kn_m: float
    friction: float
    rise_m: float = 0.0
    buoyancy_kn_m: float = 0.0
    bend_radius_m: float | None = None
    roller_spacing_m: float | None = None


def pull_in(
    segments: list[RouteSegment],
    *,
    tail_tension_kn: float = 0.0,
    efficiency: float = 1.0,
    capacity_kn: float | None = None,
    pipe: ShorePipe | None = None,
) -> dict:
    """Resolve forces on straight supported inclines and optional beach stresses.

    Sliding resistance follows the equivalent axial friction model of Yan,
    White and Randolph (2014), doi:10.1680/geolett.14.00032, Results.
    Local curvature and roller span bending magnitudes add conservatively
    at each segment's highest tension. They do not alter the normal load.

    Args:
        segments: Nonempty sequence in tail-to-head order.
        tail_tension_kn: Nonnegative prescribed trailing tension.
        efficiency: Mechanical efficiency of the pull system, in (0, 1].
        capacity_kn: Optional winch capacity on the same demand basis.
        pipe: Required when modelling roller spans or beach bends.

    Returns:
        Force components, segment endpoint tensions and capacity comparison.

    Raises:
        ValueError: Inputs are nonfinite, contact is lost, or compression occurs.
    """
    if (
        not segments
        or not math.isfinite(tail_tension_kn)
        or tail_tension_kn < 0
        or not math.isfinite(efficiency)
        or not 0 < efficiency <= 1
        or (
            capacity_kn is not None
            and (not math.isfinite(capacity_kn) or capacity_kn <= 0)
        )
    ):
        raise ValueError("Finite route, tail tension and winch inputs are required")
    tension = tail_tension_kn
    friction_total = gravity_total = 0.0
    endpoints = []
    normals = []
    stresses = []
    for segment in segments:
        values = (
            segment.length_m,
            segment.weight_kn_m,
            segment.friction,
            segment.rise_m,
            segment.buoyancy_kn_m,
        )
        if (
            not all(math.isfinite(v) for v in values)
            or segment.length_m <= 0
            or segment.friction < 0
            or segment.buoyancy_kn_m < 0
            or abs(segment.rise_m) >= segment.length_m
            or segment.weight_kn_m <= segment.buoyancy_kn_m
        ):
            raise ValueError(
                "Finite supported segments with positive net weight are required"
            )
        net_weight = segment.weight_kn_m - segment.buoyancy_kn_m
        sine = segment.rise_m / segment.length_m
        normal = net_weight * segment.length_m * math.sqrt(1 - sine**2)
        friction_force = segment.friction * normal
        gravity_force = net_weight * segment.rise_m
        start_tension = tension
        tension += friction_force + gravity_force
        if tension < 0:
            raise ValueError(
                "Route requires compression; tension-only method cannot represent it"
            )
        friction_total += friction_force
        gravity_total += gravity_force
        endpoints.append(tension)
        normals.append(normal)
        spacing = segment.roller_spacing_m
        if pipe is None and (spacing is not None or segment.bend_radius_m is not None):
            raise ValueError("Supply pipe properties for bending stress")
        if pipe is not None:
            span_stress = 0.0
            if spacing is not None:
                if not 0 < spacing <= segment.length_m:
                    raise ValueError(
                        "Roller spacing must be positive and fit the segment"
                    )
                span_stress = pipe._span_stress_mpa(normal / segment.length_m, spacing)
            stresses.append(
                pipe._stress(
                    max(start_tension, tension), segment.bend_radius_m, span_stress
                )
            )
    demand = tension / efficiency
    utilisation = None if capacity_kn is None else demand / capacity_kn
    status = "not_evaluated"
    if utilisation is not None:
        status = "within_declared_capacity" if within_limit(utilisation, 1) else "exceeded"
    result = {
        "pipe_head_tension_kn": tension,
        "peak_pipe_tension_kn": max([tail_tension_kn, *endpoints]),
        "segment_end_tensions_kn": endpoints,
        "segment_normal_loads_kn": normals,
        "friction_kn": friction_total,
        "gravity_kn": gravity_total,
        "winch_demand_kn": demand,
        "capacity_utilisation": utilisation,
        "capacity_status": status,
    }
    if pipe is not None:
        result["segment_stresses"] = stresses
        result["peak_combined_stress_mpa"] = max(s["combined_mpa"] for s in stresses)
    return result


@dataclass(frozen=True)
class HDDSection:
    """One tangent or circular arc, measured in the direction of pipe travel."""

    name: str
    length_m: float
    horizontal_m: float
    rise_m: float
    start_angle_rad: float
    end_angle_rad: float


@dataclass(frozen=True)
class HDDPath:
    """Vertical bore profile from pipe entry to rig, with positive angle magnitudes.

    Depth is measured below pipe entry. The rig elevation is relative to
    entry and positive upwards. Both arcs share a centreline radius.
    """

    horizontal_span_m: float
    depth_m: float
    entry_angle_deg: float
    exit_angle_deg: float
    bend_radius_m: float
    exit_elevation_m: float = 0.0

    def sections(self) -> list[HDDSection]:
        """Fit two inclined tangents and two arcs to a level bottom tangent."""
        _positive(
            horizontal_span_m=self.horizontal_span_m,
            depth_m=self.depth_m,
            bend_radius_m=self.bend_radius_m,
        )
        if not math.isfinite(self.exit_elevation_m):
            raise ValueError("Exit elevation must be finite")
        radius = self.bend_radius_m

        def leg(
            name: str, angle_deg: float, height: float, sign: int
        ) -> tuple[HDDSection, HDDSection]:
            if not 0 < angle_deg < 90:
                raise ValueError("HDD angles must be between 0 and 90 degrees")
            angle = math.radians(angle_deg)
            arc_height = 2 * radius * math.sin(angle / 2) ** 2
            drop = height - arc_height
            if drop < -1e-10:
                raise ValueError(f"Insufficient depth for {name} arc")
            drop = max(0.0, drop)
            tangent = HDDSection(
                name,
                drop / math.sin(angle),
                drop / math.tan(angle),
                sign * drop,
                sign * angle,
                sign * angle,
            )
            arc = HDDSection(
                name + "_arc",
                radius * angle,
                radius * math.sin(angle),
                sign * arc_height,
                min(sign * angle, 0),
                max(sign * angle, 0),
            )
            return tangent, arc

        entry, down = leg("entry", self.entry_angle_deg, self.depth_m, -1)
        exit_leg, up = leg(
            "exit", self.exit_angle_deg, self.depth_m + self.exit_elevation_m, 1
        )
        flat = self.horizontal_span_m - sum(
            s.horizontal_m for s in (entry, down, up, exit_leg)
        )
        if flat < -1e-10:
            raise ValueError(
                "Horizontal span is too short for the specified HDD profile"
            )
        bottom = HDDSection("bottom", flat, flat, 0.0, 0.0, 0.0)
        return [s for s in (entry, down, bottom, up, exit_leg) if s.length_m > 0]


def _arc_tensions(
    section: HDDSection,
    radius: float,
    tension: float,
    weight: float,
    friction: float,
    drag: float,
) -> tuple[float, float, float]:
    """Integrate in tangent angle, retaining internal tension extrema on the arc."""
    from scipy.integrate import solve_ivp

    def gradient(theta, y):
        # The contact side switches when tension curvature balances normal weight.
        normal = abs(weight * math.cos(theta) - y[0] / radius)
        return radius * (weight * math.sin(theta) + friction * normal + drag)

    solution = solve_ivp(
        lambda theta, y: [gradient(theta, y)],
        (section.start_angle_rad, section.end_angle_rad),
        [tension],
        events=gradient,
        rtol=1e-9,
        atol=1e-10,
        max_step=math.radians(1),
    )
    if not solution.success:
        raise ValueError("HDD arc force integration failed")
    end = float(solution.y[0, -1])
    values = [tension, end, *(float(y[0]) for y in solution.y_events[0])]
    return end, min(values), max(values)


def hdd_pull(
    pipe: ShorePipe,
    path: HDDPath,
    *,
    weight_kn_m: float,
    friction: float,
    fluid_drag_kn_m: float = 0.0,
    tail_tension_kn: float = 0.0,
) -> dict:
    """Estimate pipe pullback force with uniform signed weight in drilling mud.

    Supply the effective fluid drag per unit pipe length. On each upward
    curving arc, dT/ds = w sin(theta) + mu |w cos(theta) - T/R| + drag.
    Straight tangents have zero curvature. Required pull is the maximum
    head tension as the pipe advances with constant entry tension. Rig
    tooling, pipe stiffness reactions at transitions and breakout are excluded.
    """
    if not math.isfinite(weight_kn_m):
        raise ValueError("Weight in drilling mud must be finite")
    _positive(
        allow_zero=True,
        friction=friction,
        fluid_drag_kn_m=fluid_drag_kn_m,
        tail_tension_kn=tail_tension_kn,
    )
    tension = tail_tension_kn
    rows = []
    sections = path.sections()
    for section in sections:
        radius = None
        if section.start_angle_rad == section.end_angle_rad:
            resistance = friction * abs(weight_kn_m) * section.horizontal_m
            end = (
                tension
                + resistance
                + weight_kn_m * section.rise_m
                + fluid_drag_kn_m * section.length_m
            )
            minimum, peak = min(tension, end), max(tension, end)
        else:
            radius = path.bend_radius_m
            end, minimum, peak = _arc_tensions(
                section, radius, tension, weight_kn_m, friction, fluid_drag_kn_m
            )
        if minimum < -1e-9:
            raise ValueError(
                f"HDD {section.name} requires compression; increase entry tension"
            )
        tension = max(0.0, end)
        rows.append(
            {
                "name": section.name,
                "end_tension_kn": tension,
                "peak_tension_kn": peak,
                **pipe._stress(peak, radius),
            }
        )
    length = sum(s.length_m for s in sections)
    gravity = weight_kn_m * path.exit_elevation_m
    drag = fluid_drag_kn_m * length
    return {
        "path_length_m": length,
        "sections": rows,
        "pipe_head_tension_kn": tension,
        "required_pull_kn": max(s["peak_tension_kn"] for s in rows),
        "peak_combined_stress_mpa": max(s["combined_mpa"] for s in rows),
        "friction_kn": max(0.0, tension - tail_tension_kn - gravity - drag)
        if friction
        else 0.0,
        "gravity_kn": gravity,
        "fluid_drag_kn": drag,
    }


def open_cut(
    pipe: ShorePipe,
    *,
    length_m: float,
    depth_m: float,
    bottom_width_m: float,
    side_slope_h_v: float,
    soil_friction_angle_deg: float,
    required_slope_fos: float,
    lowering_span_m: float,
    weight_kn_m: float,
) -> dict:
    """Screen a symmetric trapezoidal trench in drained cohesionless soil.

    Use the no-seepage infinite-slope approximation (USACE EM 1110-2-1902,
    Appendix C, Eq. C-27). The coated pipe rests on the invert. Backfill
    restores grade without bulking or losses. Lowering spans are horizontal
    and simply supported. A negative end reaction requires downward restraint.
    """
    _positive(
        length_m=length_m,
        depth_m=depth_m,
        bottom_width_m=bottom_width_m,
        side_slope_h_v=side_slope_h_v,
        required_slope_fos=required_slope_fos,
        lowering_span_m=lowering_span_m,
    )
    if not 0 < soil_friction_angle_deg < 90 or required_slope_fos < 1:
        raise ValueError(
            "Soil friction angle must be between 0 and 90 degrees and required FoS >= 1"
        )
    if not math.isfinite(weight_kn_m) or lowering_span_m > length_m:
        raise ValueError(
            "Supply finite lowering weight and a span within the trench length"
        )
    diameter = pipe.coated_diameter_m
    if min(depth_m, bottom_width_m) < diameter:
        raise ValueError("Trench must accommodate the coated pipe")
    slope_fos = side_slope_h_v * math.tan(math.radians(soil_friction_angle_deg))
    top_width = bottom_width_m + 2 * depth_m * side_slope_h_v
    excavation = (bottom_width_m + top_width) * depth_m * length_m / 2
    # tan(45 degrees) can round to one ULP below unity.
    stable = within_limit(required_slope_fos, slope_fos)
    return {
        "slope_fos": slope_fos,
        "slope_stable": stable,
        "top_width_m": top_width,
        "cover_m": depth_m - diameter,
        "excavation_volume_m3": excavation,
        "backfill_volume_m3": excavation - math.pi * diameter**2 * length_m / 4,
        "lowering_end_reaction_kn": weight_kn_m * lowering_span_m / 2,
        "lowering_stress_mpa": pipe._span_stress_mpa(weight_kn_m, lowering_span_m),
    }


def recommend_method(
    *,
    surface_disturbance_allowed: bool,
    required_cover_m: float,
    allowable_stress_mpa: float,
    surface: dict | None = None,
    trench: dict | None = None,
    hdd: dict | None = None,
    hdd_site_suitable: bool = False,
    available_hdd_pull_kn: float | None = None,
) -> dict:
    """Prefer surface pull, then open cut, then HDD among eligible alternatives.

    Pass results of pull_in, open_cut and hdd_pull for the cases considered.
    HDD site suitability must separately account for ground, cover and rig
    access. Available HDD pull is the capacity remaining for the pipe.
    An unrestrained buoyant trench span requires a revised lowering case.
    """
    _positive(allow_zero=True, required_cover_m=required_cover_m)
    _positive(allowable_stress_mpa=allowable_stress_mpa)
    if not isinstance(surface_disturbance_allowed, bool) or not isinstance(
        hdd_site_suitable, bool
    ):
        raise ValueError("Site suitability and disturbance permission must be booleans")
    if available_hdd_pull_kn is not None:
        _positive(available_hdd_pull_kn=available_hdd_pull_kn)
    exclusions = {}
    for method, case in (
        ("surface_pull_in", surface),
        ("open_cut", trench),
        ("hdd", hdd),
    ):
        reasons = []
        if case is None:
            exclusions[method] = ["No analysis supplied"]
            continue
        if method != "hdd" and not surface_disturbance_allowed:
            reasons.append("Shoreline disturbance prohibited")
        if method == "surface_pull_in":
            if required_cover_m > 0:
                reasons.append("Burial required")
            if case["capacity_status"] != "within_declared_capacity":
                reasons.append("Winch capacity exceeded or unknown")
        elif method == "open_cut":
            if case.get("slope_stable") is not True:
                reasons.append("Insufficient slope safety factor")
            if not math.isfinite(case["cover_m"]) or not within_limit(
                required_cover_m, case["cover_m"]
            ):
                reasons.append("Insufficient cover")
            reaction = case["lowering_end_reaction_kn"]
            if not math.isfinite(reaction) or reaction <= 0:
                reasons.append("Pipe cannot settle under its own weight")
        else:
            if not hdd_site_suitable:
                reasons.append("HDD site suitability unconfirmed")
            if available_hdd_pull_kn is None or not (
                within_limit(0, case["required_pull_kn"])
                and within_limit(case["required_pull_kn"], available_hdd_pull_kn)
            ):
                reasons.append("HDD pull capacity exceeded or unknown")
        stress_key = (
            "lowering_stress_mpa"
            if method == "open_cut"
            else "peak_combined_stress_mpa"
        )
        stress = case.get(stress_key)
        if stress is None or not (
            within_limit(0, stress) and within_limit(stress, allowable_stress_mpa)
        ):
            reasons.append("Stress limit exceeded or stress unknown")
        exclusions[method] = reasons
    eligible = [method for method, reasons in exclusions.items() if not reasons]
    return {
        "recommended_method": eligible[0] if eligible else None,
        "eligible_methods": eligible,
        "exclusions": exclusions,
    }
