"""Rigid jumper centreline and connector fit-up in a fixed installation frame.

Inputs and shape conventions are illustrated in the jumper-installation example.
"""

from typing import Annotated, Literal

import numpy as np
from pydantic import BaseModel, BeforeValidator, ConfigDict, Field

from .calculations import TIE_IN_TOLERANCE_MM, _cfg


def _reject_boolean(value):
    if isinstance(value, bool):
        raise ValueError("A measurement cannot be a boolean")
    return value


Measurement = Annotated[float, BeforeValidator(_reject_boolean)]
NonNegative = Annotated[Measurement, Field(ge=0)]
Positive = Annotated[Measurement, Field(gt=0)]


class _Input(BaseModel):
    model_config = ConfigDict(extra="forbid", allow_inf_nan=False)


class _Pose(_Input):
    position_m: tuple[Measurement, Measurement, Measurement]
    heading_deg: Measurement
    inclination_deg: Annotated[Measurement, Field(ge=0, le=180)]

    def coordinates(self):
        return (*self.position_m, self.heading_deg, self.inclination_deg)


class _Hub(_Pose):
    sigma_position_m: tuple[NonNegative, NonNegative, NonNegative]
    sigma_heading_deg: NonNegative
    sigma_inclination_deg: NonNegative
    angular_tolerance_deg: Annotated[Positive, Field(le=180)]
    position_tolerance_mm: Positive | None = None


class _Metrology(_Input):
    hubs: tuple[_Hub, _Hub]
    shop_ends: tuple[_Pose, _Pose] | None = None
    shape: Literal["M", "inverted-U"]
    crown_z_m: Measurement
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


def _check_intersections(vertices, directions, lengths, bends):
    """Resolve p + s*u = q + t*v for nonadjacent finite centreline segments."""
    if np.any(bends >= np.nextafter(180.0, 0.0)):
        raise ValueError("Adjacent segments overlap at a reversing bend")
    roundoff = 16 * np.finfo(float).eps * max(lengths)
    for i, u in enumerate(directions):
        for j in range(i + 2, len(directions)):
            delta = vertices[j] - vertices[i]
            lines = np.column_stack((u, -directions[j]))
            st, _, rank, _ = np.linalg.lstsq(lines, delta, rcond=None)
            if np.linalg.norm(lines @ st - delta) > roundoff:
                continue
            if rank == 1:
                # Collinear segments intersect when their projected intervals overlap.
                lo, hi = sorted((delta @ u, (vertices[j + 1] - vertices[i]) @ u))
                intersects = lo <= lengths[i] + roundoff and hi >= -roundoff
            else:
                intersects = np.all(st >= -roundoff) and np.all(st <= lengths[[i, j]] + roundoff)
            if intersects:
                raise ValueError("Nonadjacent jumper centreline segments intersect")


def _geometry(spec, ends, axes):
    # Construct the centreline at end A to keep survey-grid roundoff out of the crossing test.
    origin = ends[0, :3]
    feet = ends[:, :3] - origin
    rise = spec.crown_z_m - ends[:, 2]
    if np.any(rise <= 0) or np.any(ends[:, 4] >= 90):
        raise ValueError("Both end rays must rise to the crown above the connectors")
    legs = rise / axes[:, 2]
    shoulders = feet + legs[:, None] * axes
    baseline = feet[1, :2]
    if np.dot(shoulders[1, :2] - shoulders[0, :2], baseline) <= 0:
        raise ValueError("End and shoulder spans must be nonzero and in A to B order")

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
    _check_intersections(vertices, directions, lengths, bends)
    survey_vertices = np.asarray(vertices) + origin
    survey_vertices[[0, -1]] = ends[:, :3]
    return {
        "basis": "survey_target" if spec.shop_ends is None else "shop_end_poses",
        "shape": spec.shape,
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


def check_metrology(settings: dict, config=None) -> dict:
    """Check fixed A/B end poses against survey means and Gaussian realisations.

    Each connector exceeds its limits when either position or angular error
    exceeds its tolerance. The joint event is counted once per paired draw.
    """
    spec = _Metrology.model_validate(settings)
    hubs = np.array([hub.coordinates() for hub in spec.hubs])
    ends = np.array([end.coordinates() for end in (spec.shop_ends or spec.hubs)])
    end_axes = _axes(ends)
    geometry = _geometry(spec, ends, end_axes)
    default_mm = _cfg(config, "tie_in_tolerance_mm", TIE_IN_TOLERANCE_MM)
    limits_mm = np.array([
        default_mm if hub.position_tolerance_mm is None else hub.position_tolerance_mm
        for hub in spec.hubs
    ])
    if not np.all(np.isfinite(limits_mm) & (limits_mm > 0)):
        raise ValueError("Position tolerances must be positive and finite")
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
            "angular_tolerance_deg": float(limits_deg[i]),
            "exceeds": bool(distances[i] > cutoff_mm[i] or angles[i] > cutoff_deg[i]),
        }
        for i, label in enumerate(("A", "B"))
    ]

    sigma = np.array([(*hub.sigma_position_m, hub.sigma_heading_deg, hub.sigma_inclination_deg)
                      for hub in spec.hubs])
    rng = np.random.default_rng(spec.seed)
    counts = np.zeros(2, dtype=int)
    either_count = 0
    batch_size = 8192
    for start in range(0, spec.samples, batch_size):
        size = min(batch_size, spec.samples - start)
        draws = rng.normal(hubs, sigma, size=(size, 2, 5))
        distances, angles = _errors(ends, end_axes, draws)
        exceeds = (distances > cutoff_mm) | (angles > cutoff_deg)
        counts += exceeds.sum(axis=0)
        either_count += int(np.count_nonzero(exceeds.any(axis=1)))
    return {
        "geometry": geometry,
        "connectors": connectors,
        "nominal_fit_status": "fail" if any(end["exceeds"] for end in connectors) else "pass",
        "monte_carlo": {
            "seed": spec.seed,
            "samples": spec.samples,
            "connector_exceedances": counts.tolist(),
            "connector_probabilities": (counts / spec.samples).tolist(),
            "either_exceedances": either_count,
            "either_probability": either_count / spec.samples,
        },
    }
