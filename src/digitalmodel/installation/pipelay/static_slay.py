"""Static plane S-lay screen for a plain pipe on a frictionless circular stinger.

SI throughout, with angles in degrees and outer-fibre bending strains as fractions.
No current, vessel motion, pressure, ovalisation or axial/bending interaction.
See docs/domains/pipelay/static-slay.md for checks and input sources.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, replace
from typing import Iterable

import numpy as np

from digitalmodel.common import validate
from digitalmodel.installation.pipelay.ils.beam import (
    NOSE_RADIUS_M,
    BeamConvergenceError,
    BeamState,
    StaticBeam,
)
from digitalmodel.installation.pipelay.ils.model import (
    TIP_CONTACT_STIFFNESS,
    SlayCase,
    SlayModel,
)
from digitalmodel.installation.pipelay.ils.section import PipeSection
from digitalmodel.installation.pipelay.integrity import submerged_weight_per_length


@dataclass(frozen=True)
class Coating:
    """Empty pipe with one nonstructural concentric layer. Zero thickness is bare."""

    thickness_m: float
    density_kg_per_m3: float
    steel_density_kg_per_m3: float
    water_density_kg_per_m3: float
    gravity_m_per_s2: float

    def weights(self, section: PipeSection) -> tuple[float, float]:
        """Return dry and submerged weights (N/m) for a validated PipeSection.

        All coating inputs must be finite reals. Thickness and coating density
        may be zero for bare steel. All other densities and gravity are positive.
        """
        if not isinstance(section, PipeSection):
            raise TypeError("section must be a PipeSection")
        thickness = validate.non_negative("thickness_m", self.thickness_m)
        rho = validate.non_negative("density_kg_per_m3", self.density_kg_per_m3)
        if thickness and not rho:
            raise ValueError(
                "positive coating thickness needs positive density_kg_per_m3"
            )
        steel = validate.positive(
            "steel_density_kg_per_m3", self.steel_density_kg_per_m3
        )
        water = validate.positive(
            "water_density_kg_per_m3", self.water_density_kg_per_m3
        )
        g = validate.positive("gravity_m_per_s2", self.gravity_m_per_s2)
        od = section.outer_diameter_m
        dry = g * (
            steel * section.steel_area_m2 + rho * math.pi * thickness * (od + thickness)
        )
        return dry, submerged_weight_per_length(dry, od + 2 * thickness, water, g)


@dataclass(frozen=True)
class SlayResult:
    """Peaks are magnitudes. Tip strain and all moments are positive in sagging."""

    overbend_strain: float
    overbend_moment_nm: float
    tip_strain: float
    tip_moment_nm: float
    sagbend_strain: float
    sagbend_moment_nm: float
    touchdown_distance_m: float
    suspended_length_m: float
    top_tension_n: float
    bottom_tension_n: float
    departure_angle_deg: float
    imbalance_x_n: float
    imbalance_y_n: float
    imbalance_moment_nm: float
    warnings: tuple[str, ...]

    @property
    def peak_strain(self) -> float:
        return max(self.overbend_strain, abs(self.tip_strain), self.sagbend_strain)


def _balance(beam: StaticBeam, state: BeamState) -> tuple[float, float, float]:
    """Sum external loads about node zero, including fixed-DOF reactions.

    The first node carries a vertical reaction and couple, the anchor a
    horizontal reaction. Recover these from the adjacent element end forces.
    """
    x, y = state.x, state.y
    _, nx, ny, _ = beam._gap(x, y)
    fx = state.stinger_contact * nx
    fy = state.contact - state.stinger_contact + state.stinger_contact * ny - beam.load
    if beam.mesh.emerged_weight:
        wet_boundary = beam.supports.water_depth_m - 0.5  # same ramp as StaticBeam
        fy -= beam.mesh.emerged_weight * beam.trib * np.clip(y - wet_boundary, 0, 1)
    ends = [0, -1]
    dx, dy = np.diff(x)[ends], np.diff(y)[ends]
    length = np.hypot(dx, dy)
    shear = (state.moment_end[ends] - state.moment_start[ends]) / length
    fy[0] = -(state.axial[0] * dy[0] - shear[0] * dx[0]) / length[0]
    fx[0] -= beam.tension
    fx[-1] = (state.axial[-1] * dx[-1] + shear[-1] * dy[-1]) / length[-1]
    torque = (x - x[0]) @ fy - (y - y[0]) @ fx - state.moment_start[0]
    return float(fx.sum()), float(fy.sum()), float(torque)


def _response(model: SlayModel) -> SlayResult:
    case = model.case
    mesh, state = model.solve()
    # Local Newton residuals can accumulate over many loaded support nodes.
    beam = StaticBeam(case.section, mesh, model.supports, case.tension_n)
    if state.residual > 1e-8:
        state = beam.solve(state.x, state.y, state.theta, tolerance=1e-8)
    x, y = state.x, state.y
    contact = np.flatnonzero(state.stinger_contact > 0)
    bed = np.flatnonzero(y <= 0)
    if (
        not contact.size
        or not bed.size
        or contact[-1] >= bed[0]
        or np.any(np.diff(x) <= 0)
    ):
        raise BeamConvergenceError(
            "no resolved forward span from stinger contact to touchdown"
        )
    lift, td = contact[-1], bed[0]
    # Interpolate the undeformed seabed crossing inside the first penetrated element.
    fraction = y[td - 1] / (y[td - 1] - y[td])
    dx, dy = np.diff(x), np.diff(y)
    touchdown = x[td - 1] + fraction * dx[td - 1]
    length = np.hypot(dx, dy)
    suspended = length[lift : td - 1].sum() + fraction * length[td - 1]
    tip_x = case.stinger_radius_m * math.sin(model.supports.exit_angle_rad)
    if tip_x >= touchdown:
        raise BeamConvergenceError("stinger tip lies beyond pipe touchdown")
    moment = np.r_[state.moment_start, state.moment_end[-1]]
    tip = float(np.interp(tip_x, x, moment))
    hog, sag = float(moment.min()), float(moment.max())
    section = case.section
    strains = section.bending_strain(section.curvature([hog, tip, sag]))
    if not np.isfinite(strains).all() or hog >= 0 or sag <= 0 or state.axial[-1] <= 0:
        raise BeamConvergenceError("unresolved bending or non-tensile seabed solution")
    warnings = []
    if x[lift] >= tip_x - length[lift]:
        warnings.append(
            "Contact reaches the tip region. Check mesh and local support loads."
        )
    if section.hardening_exponent is None:
        if max(abs(strains)) * section.youngs_modulus_pa > section.smys_pa:
            warnings.append(
                "Elastic bending stress exceeds SMYS. Review the material model."
            )
    elif max(abs(strains)) > section.bending_strain(section._table[0][-1]):
        raise BeamConvergenceError("strain exceeds the section moment-curvature table")
    return SlayResult(
        -float(strains[0]),
        hog,
        float(strains[1]),
        tip,
        float(strains[2]),
        sag,
        float(touchdown),
        float(suspended),
        case.tension_n,
        float(state.axial[-1]),
        -math.degrees(state.theta[lift]),
        *_balance(beam, state),
        tuple(warnings),
    )


def static_slay(
    *,
    section: PipeSection,
    water_depth_m: float,
    firing_line_height_m: float,
    stinger_radius_m: float,
    tension_n: float,
    stinger_length_m: float | None = None,
    stinger_exit_angle_deg: float | None = None,
    submerged_weight_n_per_m: float | None = None,
    weight_in_air_n_per_m: float | None = None,
    coating: Coating | None = None,
    fine_m: float = 0.5,
    coarse_m: float = 4.0,
    stinger_stiffness_n_per_m2: float = TIP_CONTACT_STIFFNESS,
    seabed_stiffness_n_per_m2: float = 2.0e5,
) -> SlayResult:
    """Solve one case. Specify arc length or its terminal angle below horizontal.

    PipeSection supplies steel OD, wall, SMYS, E and the material law. Give
    submerged weight (also dry weight for a raised deck), or coating data.
    Touchdown x starts at the arc origin. Suspended length is the deformed
    span from last loaded arc node to seabed. Departure is its tangent angle
    at that node. The tip station shares the horizontal coordinate of the arc end.
    Mesh controls and penalty stiffnesses follow the finite-stinger ILS model.
    """
    if not isinstance(section, PipeSection):
        raise TypeError("section must be a PipeSection")
    radius = validate.positive("stinger_radius_m", stinger_radius_m)
    if radius <= NOSE_RADIUS_M:
        raise ValueError("stinger_radius_m must exceed the beam's nose radius")
    if (stinger_length_m is None) == (stinger_exit_angle_deg is None):
        raise ValueError(
            "give exactly one of stinger_length_m and stinger_exit_angle_deg"
        )
    if stinger_length_m is not None:
        angle = math.degrees(
            validate.positive("stinger_length_m", stinger_length_m) / radius
        )
    else:
        angle = validate.positive("stinger_exit_angle_deg", stinger_exit_angle_deg)
    height = validate.non_negative("firing_line_height_m", firing_line_height_m)
    depth = validate.positive("water_depth_m", water_depth_m)
    if angle >= 90:
        raise ValueError("stinger exit angle must be below 90 degrees")
    if radius * (1 - math.cos(math.radians(angle))) >= height + depth:
        raise ValueError("stinger tip must clear the seabed")
    if coating is not None:
        if not isinstance(coating, Coating):
            raise TypeError("coating must be a Coating")
        if submerged_weight_n_per_m is not None or weight_in_air_n_per_m is not None:
            raise ValueError("give coating or line weights, never both")
        weight_in_air_n_per_m, submerged_weight_n_per_m = coating.weights(section)
    if submerged_weight_n_per_m is None or (height and weight_in_air_n_per_m is None):
        raise ValueError(
            "supply submerged_weight_n_per_m and, above water, weight_in_air_n_per_m"
        )
    dry = (
        None
        if weight_in_air_n_per_m is None
        else validate.positive("weight_in_air_n_per_m", weight_in_air_n_per_m)
    )
    case = SlayCase(
        section,
        validate.positive("submerged_weight_n_per_m", submerged_weight_n_per_m),
        depth,
        height,
        radius,
        validate.positive("tension_n", tension_n),
        stinger_exit_angle_deg=angle,
        weight_in_air_n_per_m=dry,
        seabed_stiffness_n_per_m2=validate.positive(
            "seabed_stiffness_n_per_m2", seabed_stiffness_n_per_m2
        ),
    )
    model = SlayModel(
        case,
        fine_m=validate.positive("fine_m", fine_m),
        coarse_m=validate.positive("coarse_m", coarse_m),
    )
    model.supports = replace(
        model.supports,
        stinger_stiffness_n_per_m2=validate.positive(
            "stinger_stiffness_n_per_m2", stinger_stiffness_n_per_m2
        ),
    )
    # Extremely small positive horizontal tension makes the catenary
    # bending length (and hence deck and bed mesh) effectively unbounded.
    if max(model.total / model.coarse, model.bending_length / model.fine) > 100_000:
        raise ValueError("excessive mesh size, check tension_n, fine_m and coarse_m")
    return _response(model)


def minimum_lay_tension(
    *,
    strain_limit: float,
    lower_n: float,
    upper_n: float,
    step_n: float,
    tolerance_n: float | None = None,
    **case,
) -> SlayResult | None:
    """First passing top tension on the user's ascending grid, including both ends.

    All bending magnitudes must meet the fractional limit. No monotonicity
    assumption across the grid. Optionally bisect the first fail/pass
    bracket to tolerance_n, keeping its passing side. A pass band narrower
    than step_n can be missed. None means no grid point passed. Solver
    errors propagate.
    """
    limit = validate.positive("strain_limit", strain_limit)
    lo = validate.positive("lower_n", lower_n)
    hi = validate.positive("upper_n", upper_n)
    step = validate.positive("step_n", step_n)
    tol = step if tolerance_n is None else validate.positive("tolerance_n", tolerance_n)
    if lo > hi or lo + step <= lo:
        raise ValueError("lower_n must not exceed upper_n and step_n must advance")
    failed = lo
    for i in range(math.ceil((hi - lo) / step) + 1):
        result = static_slay(tension_n=min(lo + i * step, hi), **case)
        if result.peak_strain <= limit:
            while result.top_tension_n - failed > tol:
                mid = failed + (result.top_tension_n - failed) / 2
                if not failed < mid < result.top_tension_n:
                    raise ValueError("tolerance_n is below floating point resolution")
                trial = static_slay(tension_n=mid, **case)
                if trial.peak_strain <= limit:
                    result = trial
                else:
                    failed = mid
            return result
        failed = result.top_tension_n
    return None


@dataclass(frozen=True)
class StrainLookup:
    """Rows by depth (m) and top tension (N), with inclusive peak strain range."""

    rows: dict[tuple[float, float], SlayResult]
    minimum_strain: float
    maximum_strain: float


def strain_lookup(
    *,
    water_depth_m: float,
    tension_n: float,
    depths_m: Iterable[float],
    tensions_n: Iterable[float],
    **case,
) -> StrainLookup:
    """Cross one-dimensional axes including the user's point, even for empty axes.

    Depths (m) and tensions (N) must be positive finite reals. The remaining
    case inputs follow static_slay. Fail on any missing value or failed solve.
    """
    depths = {validate.positive("water_depth_m", water_depth_m)}
    tensions = {validate.positive("tension_n", tension_n)}
    for name, axis, points in (
        ("depths_m", depths_m, depths),
        ("tensions_n", tensions_n, tensions),
    ):
        if isinstance(axis, (str, bytes, bytearray, memoryview)) or not isinstance(
            axis, Iterable
        ):
            raise TypeError(f"{name} must be an iterable of numbers")
        # Materialize generators once, preserving array masks and dtypes.
        values = validate.finite_values(
            name, axis if isinstance(axis, np.ndarray) else tuple(axis)
        )
        if values.ndim != 1 or np.any(values <= 0):
            raise ValueError(
                f"{name} must be a one-dimensional axis of positive values"
            )
        points.update(values.tolist())
    rows = {
        (d, t): static_slay(water_depth_m=d, tension_n=t, **case)
        for d in sorted(depths)
        for t in sorted(tensions)
    }
    peaks = [row.peak_strain for row in rows.values()]
    return StrainLookup(rows, min(peaks), max(peaks))
