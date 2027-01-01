"""Peak moment and cross-section ovalization of an elbow bending run (#6444).

Post-processing for the 90 degree elbow benchmark: the limit (peak) moment of
a moment against end-rotation curve, and the ovalization of one deformed
cross-section ring.

Ovalization here is (D_max - D_min) / D_nominal, where D_max and D_min are
the largest and smallest caliper widths of the deformed ring (exact for the
convex hull of the given points). Papers on elbows also use the change of one
diameter in a fixed direction; convert before comparing with such a curve.

The caliper widths are those of the convex hull, so an inward dent or a
wrinkle on the ring does not show fully in them. For a ring of radius 100 mm
(360 nodes) with a Gaussian dent 20 mm deep and 0.1 rad wide (standard
deviation), this function gives 0.0198, while the diameter through the dent
changes by (200 - 180) / 200 = 0.10. Use another measure where the run
reaches local wrinkling (for example at the intrados).

Accepted input: finite real numbers, including NumPy integer and float
scalars and ``fractions.Fraction``. NaN, infinity, None, booleans, text,
durations (``numpy.timedelta64``), ``decimal.Decimal``, integers too large
for a float and anything that is not a column of numbers are refused with
ValueError. A result that would not be finite is refused with ValueError too.
"""

from __future__ import annotations

import math
import numbers
from collections.abc import Mapping, Set
from dataclasses import dataclass
from typing import Sequence

import numpy as np

_REFUSED_TYPE_NAMES = ("timedelta64", "datetime64")


def _real(value, name: str) -> float:
    if (
        isinstance(value, (bool, np.bool_, str, bytes))
        or type(value).__name__ in _REFUSED_TYPE_NAMES
    ):
        raise ValueError(f"{name} must be a real number, got {value!r}")
    if not isinstance(value, numbers.Real):
        raise ValueError(f"{name} must be a real number, got {value!r}")
    try:
        out = float(value)
    except (TypeError, ValueError, OverflowError) as exc:
        raise ValueError(f"{name} must be a finite real number, got {value!r}") from exc
    if not math.isfinite(out):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return out


def _rows(values, name: str) -> list:
    """Return the items of a column-like input, refusing non-columns."""
    if values is None or isinstance(values, (str, bytes, Mapping, Set)):
        raise ValueError(f"{name} must be a sequence, got {type(values).__name__}")
    try:
        return list(values)
    except TypeError as exc:
        raise ValueError(
            f"{name} must be a sequence, got {type(values).__name__}"
        ) from exc


def _finite(value: float, what: str) -> float:
    if not math.isfinite(value):
        raise ValueError(f"{what} is not finite; rescale the input")
    return value


@dataclass(frozen=True)
class PeakMoment:
    """Limit point of a moment against end-rotation curve."""

    index: int  # 0-based position of the first maximum
    rotation: float  # end rotation at the peak, unit of the input
    moment: float  # peak moment, unit of the input
    passed: bool  # True when the last moment is below the peak (by > drop_tol)
    post_peak_drop: float  # (peak - last moment) / peak, 0 when not passed


def peak_moment(
    rotation: Sequence, moment: Sequence, *, drop_tol: float = 0.0
) -> PeakMoment:
    """Return the peak (limit) moment and whether the run went past it.

    ``rotation`` must strictly increase (displacement or rotation control),
    with at least three points; ``moment`` is the closing or opening moment
    taken positive. A run whose largest moment is its last point has not
    reached the limit point, so ``passed`` is False and the peak is a lower
    bound only. This holds also when the curve dips and comes back to the
    peak value at the last point, as rounded output of a plateau does.

    ``passed`` is True when the last moment is below the peak by more than
    ``drop_tol`` times the peak (relative, 0 <= drop_tol < 1, default 0).
    Give a small value such as 1e-6 to read a noisy plateau as not passed.
    """
    tol = _real(drop_tol, "drop_tol")
    if not 0.0 <= tol < 1.0:
        raise ValueError(f"drop_tol must be in [0, 1), got {drop_tol!r}")
    rot = [
        _real(v, f"rotation[{i}]") for i, v in enumerate(_rows(rotation, "rotation"))
    ]
    mom = [_real(v, f"moment[{i}]") for i, v in enumerate(_rows(moment, "moment"))]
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
    drop = _finite((peak - mom[-1]) / peak, "post_peak_drop")
    limit = peak * (1 - tol)
    passed = mom[-1] < limit and (tol == 0 or not math.isclose(mom[-1], limit, rel_tol=1e-15))
    if not passed:
        drop = 0.0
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
    for i, row in enumerate(_rows(points, "points")):
        if isinstance(row, (str, bytes, Mapping, Set)):
            raise ValueError(f"points[{i}] must be one (x, y) pair")
        try:
            if len(row) != 2:
                raise ValueError(f"points[{i}] must be one (x, y) pair")
            x, y = row[0], row[1]
        except (TypeError, KeyError, IndexError) as exc:
            raise ValueError(f"points[{i}] must be one (x, y) pair") from exc
        pts.append((_real(x, f"points[{i}][0]"), _real(y, f"points[{i}][1]")))
    hull = _hull(pts)
    if len(hull) < 3:
        raise ValueError("Need at least three non-collinear ring points")
    d_max = max(math.dist(a, b) for a in hull for b in hull)
    d_min = math.inf
    for k, a in enumerate(hull):
        b = hull[(k + 1) % len(hull)]
        edge = math.dist(a, b)
        d_min = min(d_min, max(abs(_cross(a, b, p)) / edge for p in hull))
    _finite(d_max, "d_max")
    _finite(d_min, "d_min")
    return RingOvalization(
        d_max, d_min, d0, _finite((d_max - d_min) / d0, "ovalization")
    )
