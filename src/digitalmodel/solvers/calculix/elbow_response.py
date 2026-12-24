"""Peak moment and cross-section ovalization of an elbow bending run (#6444).

Post-processing for the 90 degree elbow benchmark: the limit (peak) moment of
a moment against end-rotation curve, and the ovalization of one deformed
cross-section ring.

Ovalization here is (D_max - D_min) / D_nominal, where D_max and D_min are
the largest and smallest caliper widths of the deformed ring (exact for the
convex hull of the given points). Papers on elbows also use the change of one
diameter in a fixed direction; convert before comparing with such a curve.

Accepted input: finite real numbers, including NumPy integer and float
scalars. NaN, infinity, None, booleans and text are refused with ValueError.
"""

from __future__ import annotations

import math
import numbers
from dataclasses import dataclass
from typing import Sequence


def _real(value, name: str) -> float:
    if isinstance(value, (bool, str, bytes)) or type(value).__name__ == "bool_":
        raise ValueError(f"{name} must be a real number, got {value!r}")
    if not isinstance(value, numbers.Real):
        raise ValueError(f"{name} must be a real number, got {value!r}")
    out = float(value)
    if not math.isfinite(out):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return out


@dataclass(frozen=True)
class PeakMoment:
    """Limit point of a moment against end-rotation curve."""

    index: int  # 0-based position of the first maximum
    rotation: float  # end rotation at the peak, unit of the input
    moment: float  # peak moment, unit of the input
    passed: bool  # True when a later point is lower than the peak
    post_peak_drop: float  # (peak - last moment) / peak, 0 when not passed


def peak_moment(rotation: Sequence, moment: Sequence) -> PeakMoment:
    """Return the peak (limit) moment and whether the run went past it.

    ``rotation`` must strictly increase (displacement or rotation control),
    with at least three points; ``moment`` is the closing or opening moment
    taken positive. A run whose largest moment is its last point has not
    reached the limit point, so ``passed`` is False and the peak is a lower
    bound only.
    """
    rot = [_real(v, f"rotation[{i}]") for i, v in enumerate(rotation)]
    mom = [_real(v, f"moment[{i}]") for i, v in enumerate(moment)]
    if len(rot) != len(mom):
        raise ValueError(f"rotation has {len(rot)} points, moment has {len(mom)}")
    if len(rot) < 3:
        raise ValueError("Need at least three points of rotation and moment")
    if any(b <= a for a, b in zip(rot, rot[1:])):
        raise ValueError("rotation must strictly increase")
    peak = max(mom)
    if peak <= 0.0:
        raise ValueError("No positive moment; give the moment taken positive")
    i = mom.index(peak)
    passed = any(m < peak for m in mom[i + 1 :])
    drop = (peak - mom[-1]) / peak if passed else 0.0
    return PeakMoment(i, rot[i], peak, passed, drop)


@dataclass(frozen=True)
class RingOvalization:
    """Caliper widths of one deformed cross-section ring."""

    d_max: float  # largest width, unit of the coordinates
    d_min: float  # smallest width
    nominal_diameter: float
    ovalization: float  # (d_max - d_min) / nominal_diameter


def _cross(o, a, b) -> float:
    return (a[0] - o[0]) * (b[1] - o[1]) - (a[1] - o[1]) * (b[0] - o[0])


def _hull(points: list[tuple[float, float]]) -> list[tuple[float, float]]:
    pts = sorted(set(points))
    if len(pts) < 3:
        return pts
    lower: list = []
    upper: list = []
    for p in pts:
        while len(lower) >= 2 and _cross(lower[-2], lower[-1], p) <= 0:
            lower.pop()
        lower.append(p)
    for p in reversed(pts):
        while len(upper) >= 2 and _cross(upper[-2], upper[-1], p) <= 0:
            upper.pop()
        upper.append(p)
    return lower[:-1] + upper[:-1]


def ring_ovalization(points: Sequence, nominal_diameter) -> RingOvalization:
    """Return the ovalization of a deformed ring from its section coordinates.

    ``points`` are (x, y) positions of the ring nodes in the plane of the
    cross-section, in any order, at least three and not collinear; project
    3-D node positions onto the section plane first. ``nominal_diameter`` is
    the undeformed diameter in the same unit, positive.
    """
    d0 = _real(nominal_diameter, "nominal_diameter")
    if d0 <= 0.0:
        raise ValueError("nominal_diameter must be positive")
    pts = []
    for i, row in enumerate(points):
        if isinstance(row, (str, bytes)) or len(row) != 2:
            raise ValueError(f"points[{i}] must be one (x, y) pair")
        pts.append((_real(row[0], f"points[{i}][0]"), _real(row[1], f"points[{i}][1]")))
    hull = _hull(pts)
    if len(hull) < 3:
        raise ValueError("Need at least three non-collinear ring points")
    d_max = max(math.dist(a, b) for a in hull for b in hull)
    d_min = math.inf
    for k, a in enumerate(hull):
        b = hull[(k + 1) % len(hull)]
        edge = math.dist(a, b)
        d_min = min(d_min, max(abs(_cross(a, b, p)) / edge for p in hull))
    return RingOvalization(d_max, d_min, d0, (d_max - d_min) / d0)
