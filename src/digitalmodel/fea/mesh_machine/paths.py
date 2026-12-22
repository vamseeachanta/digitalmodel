"""Straight stress classification lines (SCLs) through a constant-width wall."""

from dataclasses import dataclass
from math import dist, ulp

import numpy as np
from numpy.typing import ArrayLike

Vector = tuple[float, float, float]
# Allow floating point roundoff in unit vectors and thickness-scaled positions.
_ROUND_OFF = 64 * ulp(1.0)


@dataclass(frozen=True)
class StraightSCL:
    """Physical wall faces and local x, y, z axes expressed as global rows.

    Local z points from the inner to the outer face. Use one material, side
    and load case per line. Declare the faces independently of the samples.
    """

    inner_mm: Vector
    outer_mm: Vector
    axes: tuple[Vector, Vector, Vector]
    material: str
    side: str
    load_case: str

    def __post_init__(self) -> None:
        for name in ("material", "side", "load_case"):
            label = getattr(self, name)
            if not isinstance(label, str) or not label.strip():
                raise ValueError(f"Supply the SCL {name}")

        ends = np.asarray((self.inner_mm, self.outer_mm), dtype=float)
        if ends.shape != (2, 3) or not np.isfinite(ends).all():
            raise ValueError("Supply two finite xyz wall endpoints in mm")
        thickness = dist(ends[0], ends[1])
        if not 0 < thickness < np.inf:
            raise ValueError("Wall thickness must be finite and positive")

        axes = np.asarray(self.axes, dtype=float)
        if (
            axes.shape != (3, 3)
            or not np.isfinite(axes).all()
            or not np.allclose(axes @ axes.T, np.eye(3), rtol=0, atol=_ROUND_OFF)
            or np.linalg.det(axes) <= 0
        ):
            raise ValueError("Local axes must be orthonormal and right-handed")
        normal = (ends[1] - ends[0]) / thickness
        if not np.allclose(axes[2], normal, rtol=0, atol=_ROUND_OFF):
            raise ValueError("Local axes must point z from the inner to the outer face")

        # Keep the validated geometry even if callers reuse their input arrays.
        object.__setattr__(self, "inner_mm", tuple(ends[0]))
        object.__setattr__(self, "outer_mm", tuple(ends[1]))
        object.__setattr__(self, "axes", tuple(map(tuple, axes)))

    @property
    def thickness_mm(self) -> float:
        return dist(self.inner_mm, self.outer_mm)

    def distances_mm(self, points_mm: ArrayLike) -> np.ndarray:
        """Project global sample positions onto the declared full-wall line."""
        points = np.asarray(points_mm, dtype=float)
        if (
            points.ndim != 2
            or points.shape[1] != 3
            or len(points) < 2
            or not np.isfinite(points).all()
        ):
            raise ValueError("Supply finite xyz samples including both wall endpoints")
        local = (points - self.inner_mm) @ np.asarray(self.axes).T
        tol = _ROUND_OFF * self.thickness_mm
        if np.any(np.abs(local[:, :2]) > tol):
            raise ValueError("All samples must lie on the straight SCL")
        distances: np.ndarray = local[:, 2]
        faces = (0.0, self.thickness_mm)
        if not np.allclose(distances[[0, -1]], faces, rtol=0, atol=tol):
            raise ValueError("Samples must include both wall endpoints in order")
        distances[[0, -1]] = faces
        return distances
