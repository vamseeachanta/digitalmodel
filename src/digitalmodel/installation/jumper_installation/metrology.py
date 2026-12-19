"""Rigid jumper centreline and connector fit-up in a fixed installation frame.

Inputs and shape conventions are illustrated in the jumper-installation example.
"""

from typing import Annotated, Literal

import numpy as np
from pydantic import BaseModel, BeforeValidator, ConfigDict, Field, StringConstraints

from digitalmodel.common.limits import within_limit, within_limit_each


def _reject_boolean(value):
    if isinstance(value, (bool, np.bool_)) or (
        isinstance(value, np.ndarray) and value.dtype == np.bool_
    ):
        raise ValueError("A measurement cannot be a boolean")
    return value


def _ordered_triple(value):
    if isinstance(value, (set, frozenset)):
        raise ValueError("Expected an ordered east, north, up triple")
    return value


Measurement = Annotated[float, BeforeValidator(_reject_boolean)]
NonNegative = Annotated[Measurement, Field(ge=0)]
Positive = Annotated[Measurement, Field(gt=0)]
Basis = Annotated[str, StringConstraints(strip_whitespace=True, min_length=1)]


class _Input(BaseModel):
    model_config = ConfigDict(extra="forbid", allow_inf_nan=False)


class _Pose(_Input):
    position_m: Annotated[
        tuple[Measurement, Measurement, Measurement], BeforeValidator(_ordered_triple)
    ]
    heading_deg: Measurement
    inclination_deg: Annotated[Measurement, Field(ge=0, le=180)]

    def coordinates(self):
        return (*self.position_m, self.heading_deg, self.inclination_deg)


class _Hub(_Pose):
    sigma_position_m: Annotated[
        tuple[NonNegative, NonNegative, NonNegative], BeforeValidator(_ordered_triple)
    ]
    sigma_heading_deg: NonNegative
    sigma_inclination_deg: NonNegative
    angular_tolerance_deg: Annotated[Positive, Field(le=180)]
    position_tolerance_mm: Positive
    position_tolerance_basis: Basis


class _Metrology(_Input):
    hubs: tuple[_Hub, _Hub]
    shop_ends: tuple[_Pose, _Pose] | None = None
    shape: Literal["M", "inverted-U"]
    crown_z_m: Measurement
    pipe_od_m: Positive
    clearance_margin_m: NonNegative
    trough_drop_m: Positive | None = None
    samples: Annotated[int, Field(strict=True, gt=0)] = 10000
    seed: Annotated[int, Field(strict=True, ge=0)] = 0


def _axes(poses):
    heading = np.deg2rad(poses[..., 3] % 360)
    tilt = np.deg2rad(poses[..., 4])
    return np.stack((np.sin(heading) * np.sin(tilt), np.cos(heading) * np.sin(tilt),
                     np.cos(tilt)), axis=-1)


def _angle_deg(a, b):
    """Directed-axis separation in [0, 180], including parallel vectors."""
    return np.rad2deg(np.arctan2(np.linalg.norm(np.cross(a, b), axis=-1),
                                 np.sum(a * b, axis=-1)))


def _segment_distance(p0, p1, q0, q1):
    """Minimum distance between two finite, nonzero segments in 3D."""
    u, v = p1 - p0, q1 - q0
    a, b = np.linalg.norm(u), np.linalg.norm(v)
    u, v = u / a, v / b

    def point_distance(point, start, direction, length):
        along = np.clip((point - start) @ direction, 0, length)
        return np.linalg.norm(point - (start + along * direction))

    # A constrained minimum is interior to both segments or on an endpoint.
    distance = min(point_distance(p0, q0, v, b), point_distance(p1, q0, v, b),
                   point_distance(q0, p0, u, a), point_distance(q1, p0, u, a))
    lines = np.column_stack((u, -v))
    st, _, rank, _ = np.linalg.lstsq(lines, q0 - p0, rcond=None)
    if rank == 2 and 0 <= st[0] <= a and 0 <= st[1] <= b:
        distance = min(distance, np.linalg.norm(lines @ st - (q0 - p0)))
    return float(distance)


def _check_clearance(vertices, bends, required, roundoff):
    """Require nonadjacent centreline separation above diameter plus margin."""
    # A vertex position error of ``roundoff`` turns a segment by up to roundoff/length.
    lengths = np.linalg.norm(np.diff(vertices, axis=0), axis=1)
    tolerance_deg = np.rad2deg(roundoff / lengths[:-1] + roundoff / lengths[1:])
    if np.any(bends >= np.nextafter(180.0, 0.0) - tolerance_deg):
        raise ValueError("Adjacent segments overlap at a reversing bend")
    minimum = min(
        _segment_distance(vertices[i], vertices[i + 1], vertices[j], vertices[j + 1])
        for i in range(len(vertices) - 1) for j in range(i + 2, len(vertices) - 1)
    )
    if minimum <= required + roundoff:
        raise ValueError("Nonadjacent jumper centreline clearance does not exceed diameter plus margin")
    return minimum


def _geometry(spec, ends, axes):
    # Local construction limits cancellation; the clearance bound also covers input spacing.
    origin = ends[0, :3]
    feet = ends[:, :3] - origin
    rise = spec.crown_z_m - ends[:, 2]
    if np.any(rise <= 0) or np.any(ends[:, 4] >= 90):
        raise ValueError("Both end rays must rise to the crown above the connectors")
    legs = rise / axes[:, 2]
    shoulders = feet + legs[:, None] * axes
    baseline = feet[1, :2]
    if not baseline.any() or np.array_equal(shoulders[0, :2], shoulders[1, :2]):
        raise ValueError("End and shoulder spans must be nonzero")

    vertices = [feet[0], shoulders[0]]
    if spec.shape == "M":
        if spec.trough_drop_m is None:
            raise ValueError("An M shape requires trough_drop_m")
        trough = shoulders.mean(axis=0)
        trough[2] = rise[0] - spec.trough_drop_m
        vertices.append(trough)
    elif spec.trough_drop_m is not None:
        raise ValueError("trough_drop_m applies only to the M shape")
    vertices.extend([shoulders[1], feet[1]])
    segments = np.diff(vertices, axis=0)
    lengths = np.linalg.norm(segments, axis=1)
    if np.any(lengths == 0) or not np.all(np.isfinite(lengths)):
        raise ValueError("Centreline segments must have finite, nonzero lengths")
    directions = segments / lengths[:, None]
    bends = _angle_deg(directions[:-1], directions[1:])
    required = spec.pipe_od_m + spec.clearance_margin_m
    if not np.isfinite(required):
        raise ValueError("Required clearance must be finite")
    # Survey coordinates have already been rounded before subtraction. Allow
    # one ULP per input and amplify elevation error by the leg projection.
    spacing = np.linalg.norm(np.spacing(np.max(np.abs(ends[:, :3]), axis=0)))
    spacing += abs(np.spacing(spec.crown_z_m)) + abs(np.spacing(spec.trough_drop_m or 0))
    roundoff = 4 * spacing / np.min(axes[:, 2]) + 64 * np.finfo(float).eps * max(lengths)
    minimum = _check_clearance(vertices, bends, required, roundoff)
    survey_vertices = np.asarray(vertices) + origin
    survey_vertices[[0, -1]] = ends[:, :3]
    return {
        "basis": "survey_target" if spec.shop_ends is None else "shop_end_poses",
        "shape": spec.shape,
        "pipe_od_m": spec.pipe_od_m,
        "clearance_margin_m": spec.clearance_margin_m,
        "required_clearance_m": required,
        "minimum_nonadjacent_distance_m": minimum,
        "clearance_roundoff_m": float(roundoff),
        "vertices_m": survey_vertices.tolist(),
        "horizontal_span_m": float(np.linalg.norm(baseline)),
        "leg_lengths_m": legs.tolist(),
        "segment_lengths_m": lengths.tolist(),
        "bend_angles_deg": bends.tolist(),
    }


def _errors(ends, end_axes, hubs):
    distance_mm = 1000 * np.linalg.norm(ends[:, :3] - hubs[..., :3], axis=-1)
    angle_deg = _angle_deg(end_axes, _axes(hubs))
    return distance_mm, angle_deg


def _batch_exceedance_counts(spec, hubs, ends, end_axes, cutoff_mm, cutoff_deg):
    sigma = np.array([(*hub.sigma_position_m, hub.sigma_heading_deg, hub.sigma_inclination_deg)
                      for hub in spec.hubs])
    rng = np.random.default_rng(spec.seed)
    batch_size = 8192
    for start in range(0, spec.samples, batch_size):
        size = min(batch_size, spec.samples - start)
        draws = rng.normal(hubs, sigma, size=(size, 2, 5))
        distances, angles = _errors(ends, end_axes, draws)
        exceeds = ~within_limit_each(distances, cutoff_mm) | ~within_limit_each(angles, cutoff_deg)
        yield exceeds.sum(axis=0), np.count_nonzero(exceeds.any(axis=1))


def check_metrology(settings: dict, config=None) -> dict:
    """Check fixed A/B end poses against survey means and Gaussian realisations.

    Each connector exceeds its limits when either position or angular error
    exceeds its tolerance. The joint event is counted once per paired draw.
    The optional config argument is retained for callers; load-screen settings
    do not supply connector acceptance limits.
    """
    spec = _Metrology.model_validate(settings)
    hubs = np.array([hub.coordinates() for hub in spec.hubs])
    ends = np.array([end.coordinates() for end in (spec.shop_ends or spec.hubs)])
    end_axes = _axes(ends)
    geometry = _geometry(spec, ends, end_axes)
    limits_mm = np.array([hub.position_tolerance_mm for hub in spec.hubs])
    limits_deg = np.array([hub.angular_tolerance_deg for hub in spec.hubs])
    # Resolve ties at the representable precision of the installed datum and axes.
    xyz_spacing = np.spacing(np.maximum(np.abs(ends[:, :3]), np.abs(hubs[:, :3])))
    cutoff_mm = np.nextafter(limits_mm, np.inf) + 1000 * np.linalg.norm(xyz_spacing, axis=1)
    cutoff_deg = limits_deg + np.spacing(180.0)
    distances, angles = _errors(ends, end_axes, hubs)
    connectors = [
        {
            "connector": label,
            "position_error_mm": float(distances[i]),
            "axis_error_deg": float(angles[i]),
            "position_tolerance_mm": float(limits_mm[i]),
            "position_tolerance_basis": spec.hubs[i].position_tolerance_basis,
            "angular_tolerance_deg": float(limits_deg[i]),
            "exceeds": bool(
                not within_limit(distances[i], cutoff_mm[i])
                or not within_limit(angles[i], cutoff_deg[i])
            ),
        }
        for i, label in enumerate(("A", "B"))
    ]

    counts = [0, 0]
    either_count = 0
    for batch_counts, batch_either in _batch_exceedance_counts(
        spec, hubs, ends, end_axes, cutoff_mm, cutoff_deg
    ):
        for i, count in enumerate(batch_counts):
            counts[i] += int(count)
        either_count += int(batch_either)
    return {
        "geometry": geometry,
        "connectors": connectors,
        "nominal_fit_status": "fail" if any(end["exceeds"] for end in connectors) else "pass",
        "monte_carlo": {
            "seed": spec.seed,
            "samples": spec.samples,
            "connector_exceedances": counts,
            "connector_probabilities": [count / spec.samples for count in counts],
            "either_exceedances": either_count,
            "either_probability": either_count / spec.samples,
        },
    }
