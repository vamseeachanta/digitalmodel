"""Quarter of a flat gauge-section tensile coupon, meshed with Gmsh (#3874).

The coupon lies along x with mid-length at x = 0 and the width along y;
symmetry about x = 0 and y = 0 leaves the quarter 0 <= x <= L/2 + d + g,
0 <= y <= h(x). The half width h is w/2 over the gauge (x <= L/2), rises
along a circular fillet of radius R tangent to the gauge edge, and is W/2
over the grip of length g. The fillet spans d = sqrt(R^2 - (R - s)^2) with
s = (W - w)/2 the step to the grip. ``mesh_quarter_coupon`` meshes that
outline as plane quadrilaterals (Gmsh recombination); the result is the
geometry only, with no material or load. The test curve the coupon is
checked against and its specimen dimensions are not yet chosen.

Accepted inputs: gauge length, gauge width, fillet radius, grip width,
grip length and element size finite and positive real scalars (NumPy
scalars accepted; booleans, None, NaN, infinity, complex, timedelta,
datetime, masked values and text refused), with gauge
width < grip width and s <= R. Lengths are in any one consistent unit.
"""

from __future__ import annotations

from dataclasses import dataclass
from math import asin, sqrt

import numpy as np

from digitalmodel.common.validate import positive


@dataclass(frozen=True)
class CouponGeometry:
    """Flat coupon outline; every field is a length in one unit."""

    gauge_length: float
    gauge_width: float
    fillet_radius: float
    grip_width: float
    grip_length: float

    def __post_init__(self):
        for name in ("gauge_length", "gauge_width", "fillet_radius",
                     "grip_width", "grip_length"):
            object.__setattr__(self, name, positive(name, getattr(self, name)))
        if self.gauge_width >= self.grip_width:
            raise ValueError("gauge_width must be less than grip_width")
        if self.step > self.fillet_radius:
            raise ValueError("(grip_width - gauge_width) / 2 must not exceed fillet_radius")

    @property
    def step(self) -> float:
        """Half-width rise s from gauge to grip."""
        return (self.grip_width - self.gauge_width) / 2

    @property
    def fillet_length(self) -> float:
        """Axial length d of one fillet."""
        r = self.fillet_radius
        return sqrt(r * r - (r - self.step) ** 2)

    @property
    def half_length(self) -> float:
        """Axial length of the quarter, L/2 + d + g."""
        return self.gauge_length / 2 + self.fillet_length + self.grip_length

    def half_width(self, x) -> np.ndarray:
        """Return h(x) for 0 <= x <= ``half_length``; outside that it is NaN."""
        x = np.asarray(x, dtype=float)
        x0, r, w = self.gauge_length / 2, self.fillet_radius, self.gauge_width / 2
        u = np.clip(x - x0, 0.0, self.fillet_length)
        h = np.where(x <= x0, w, w + r - np.sqrt(r * r - u * u))
        h = np.where(x > x0 + self.fillet_length, self.grip_width / 2, h)
        return np.where((x < 0) | (x > self.half_length), np.nan, h)

    def quarter_area(self) -> float:
        """Closed-form area of the quarter outline."""
        r, d, w = self.fillet_radius, self.fillet_length, self.gauge_width / 2
        fillet = (w + r) * d - (d / 2 * sqrt(r * r - d * d) + r * r / 2 * asin(d / r))
        return (self.gauge_length / 2 * w + fillet
                + self.grip_length * self.grip_width / 2)


def _gmsh_module():
    try:
        import gmsh
    except (ImportError, OSError) as exc:
        raise ImportError("Gmsh 4.x is required to mesh the tensile coupon") from exc
    return gmsh


def mesh_quarter_coupon(geometry: CouponGeometry, element_size):
    """Mesh the quarter outline; return (nodes (n, 2), quads (m, 4)).

    ``quads`` holds 0-based row indices into ``nodes``, counter-clockwise.
    Raises RuntimeError if a Gmsh session is already initialized.
    """
    if not isinstance(geometry, CouponGeometry):
        raise TypeError("geometry must be a CouponGeometry")
    size = positive("element_size", element_size)
    gmsh = _gmsh_module()
    if gmsh.isInitialized():
        raise RuntimeError("Gmsh is already initialized, refusing to modify the active session")
    gmsh.initialize()
    try:
        gmsh.option.setNumber("General.Terminal", 0)
        g, x0 = geometry, geometry.gauge_length / 2
        x1, w, big = x0 + g.fillet_length, g.gauge_width / 2, g.grip_width / 2
        occ = gmsh.model.occ
        pts = [occ.addPoint(*xy, 0.0, size) for xy in
               ((0, 0), (g.half_length, 0), (g.half_length, big), (x1, big),
                (x0, w), (0, w))]
        centre = occ.addPoint(x0, w + g.fillet_radius, 0.0, size)
        curves = [occ.addLine(pts[0], pts[1]), occ.addLine(pts[1], pts[2]),
                  occ.addLine(pts[2], pts[3]), occ.addCircleArc(pts[3], centre, pts[4]),
                  occ.addLine(pts[4], pts[5]), occ.addLine(pts[5], pts[0])]
        surface = occ.addPlaneSurface([occ.addCurveLoop(curves)])
        occ.synchronize()
        gmsh.option.setNumber("Mesh.RecombineAll", 1)
        gmsh.option.setNumber("Mesh.Algorithm", 8)
        gmsh.option.setNumber("Mesh.RecombinationAlgorithm", 3)  # full-quad blossom
        gmsh.model.mesh.setRecombine(2, surface)
        gmsh.model.mesh.generate(2)
        tags, coords, _ = gmsh.model.mesh.getNodes(2, surface, includeBoundary=True)
        types, _, conn = gmsh.model.mesh.getElements(2, surface)
        if 3 not in list(types):
            raise RuntimeError("Gmsh produced no quadrilaterals")
        index = {int(t): i for i, t in enumerate(tags)}
        quads = np.array([index[int(t)] for t in conn[list(types).index(3)]]).reshape(-1, 4)
        if len(types) > 1:
            raise RuntimeError("Gmsh left triangles in the recombined mesh")
        nodes = np.asarray(coords, dtype=float).reshape(-1, 3)[:, :2]
        return nodes, quads
    finally:
        gmsh.finalize()
