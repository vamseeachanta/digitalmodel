"""Pressure-only radial nozzle on a closed cylinder. Dimensions in mm."""

import subprocess
from dataclasses import dataclass, fields
from pathlib import Path

import numpy as np

from digitalmodel.common.validate import positive
from digitalmodel.solvers.calculix import nozzle as ccx

from ..paths import StraightSCL
from ..schema import Pressure


@dataclass(frozen=True)
class Vessel:
    diameter: float = 1000  # inside
    t: float = 10
    nozzle_diameter: float = 80  # inside
    tn: float = 10
    projection: float = 100
    half_length: float = 1200

    def __post_init__(self):
        for field in fields(self):
            value = positive(field.name, getattr(self, field.name))
            object.__setattr__(self, field.name, value)

    @property
    def a(self):
        return self.diameter / 2

    @property
    def b(self):
        return self.nozzle_diameter / 2


def _grade_corner(x, u, w, cells, v, n, splits):
    """Bisect the strip next to the sharp edge, keeping the angular mesh."""
    k = n + splits
    # Distances from the corner, in fractions of each adjoining block.
    edges = np.r_[0, 0.5 ** np.arange(splits, 0, -1), 1 : n + 1] / n

    def grade(offset, below, above):
        span = np.where(offset < 0, below, above)
        return (
            np.sign(offset)
            * span
            * np.interp(np.abs(offset) / span, np.linspace(0, 1, k + 1), edges)
        )

    r0 = v.b + v.tn
    radius = np.hypot(x, u)
    # Interior angular midsides can lie on chords. Restore their radii
    # from the endpoints before grading so thin bricks do not invert.
    rings = cells[np.all(radius[cells[:, :4]] <= r0 + v.t + 1e-6, axis=1)]
    for mid, end in [(9, 1), (11, 3), (13, 5), (15, 7)]:
        radius[rings[:, mid]] = radius[rings[:, end]]
    mask = radius <= r0 + v.t + 1e-6
    target = r0 + grade(radius[mask] - r0, v.tn, v.t)
    scale = target / np.hypot(x[mask], u[mask])
    x[mask] *= scale
    u[mask] *= scale
    mask = w <= v.t + 0.1 * v.projection + 1e-6
    w[mask] = v.t + grade(w[mask] - v.t, v.t, 0.1 * v.projection)


def mesh(directory: Path, v: Vessel, n: int, *, splits: int = 0):
    """Mesh in x,u,w then wrap u around the vessel axis, w through the wall."""
    params = dict(
        a=v.a, t=v.t, b=v.b, tn=v.tn, L=v.half_length, projection=v.projection, n=n
    )
    patch = 2 * (v.b + v.tn + v.t)
    if (
        not all(np.isfinite(x) and x > 0 for x in params.values())
        or patch >= min(v.a, v.half_length)
        or type(n) is not int
    ):
        raise ValueError(
            "Need positive dimensions, a fitting nozzle patch and integer n"
        )
    if type(splits) is not int or splits < 0:
        raise ValueError("Corner splits must be a nonnegative integer")
    params["splits"] = splits
    args = [s for key, val in params.items() for s in ("-setnumber", key, str(val))]
    directory.mkdir(parents=True, exist_ok=True)
    subprocess.run(
        [
            "gmsh",
            "-3",
            str(Path(__file__).resolve().with_suffix(".geo")),
            *args,
            "-format",
            "msh2",
            "-o",
            "mesh.msh",
            "-v",
            "2",
        ],
        cwd=directory,
        check=True,
        timeout=60,
    )
    # The .geo exports a single physical group containing only 20-node bricks.
    lines = (directory / "mesh.msh").read_text().splitlines()
    nodes = np.loadtxt(lines[lines.index("$Nodes") + 2 : lines.index("$EndNodes")])
    cells = np.loadtxt(
        lines[lines.index("$Elements") + 2 : lines.index("$EndElements")], dtype=int
    )
    if not np.array_equal(nodes[:, 0], np.arange(1, len(nodes) + 1)) or not np.all(
        cells[:, 1:3] == [17, 2]
    ):
        raise ValueError("Unexpected Gmsh node numbering or element type")
    # Gmsh manual section 10.2 -> CalculiX C3D20R edge order, zero based.
    conn = (
        cells[:, 5:][
            :, [0, 1, 2, 3, 4, 5, 6, 7, 8, 11, 13, 9, 16, 18, 19, 17, 10, 12, 14, 15]
        ]
        - 1
    )
    x, u, w = nodes[:, 1:].T
    if splits:
        _grade_corner(x, u, w, conn, v, n, splits)
    r = v.a + np.minimum(w, v.t)
    # Keep projected y=u within the patch so the bore is cylindrical even
    # through the shell. Outside it, complete the half circumference.
    angle = np.arcsin(patch / r)
    theta = angle + (np.pi - angle) * (u - patch) / (np.pi * v.a - patch)
    y = np.where(u <= patch, u, r * np.sin(theta))
    z = np.where(u <= patch, np.sqrt(r * r - y * y), r * np.cos(theta))
    z += np.maximum(0, w - v.t) * (v.a + v.t + v.projection - z) / v.projection
    return np.column_stack((x, y, z)), conn


def near(x, value):
    return np.isclose(x, value, atol=1e-6, rtol=0)


def pressure_faces(v, xyz, cells, pressure):
    """Internal faces and the two open cuts, with tensile end tractions."""
    pressure = positive("pressure", pressure)
    if xyz.ndim != 2 or xyz.shape[1] != 3 or not np.isfinite(xyz).all():
        raise ValueError("require finite xyz coordinates")
    if (cells.ndim != 2 or cells.shape[1] < 8 or cells.dtype.kind not in "iu"
            or np.any(cells < 0) or np.any(cells >= len(xyz))):
        raise ValueError("invalid cell connectivity")
    x, y, z = xyz.T
    faces = [
        (1, [0, 1, 2, 3], near(np.hypot(y, z), v.a), pressure),
        (6, [3, 0, 4, 7], near(np.hypot(x, y), v.b) & (z > 0), pressure),
        (
            4,
            [1, 2, 6, 5],
            near(x, v.half_length),
            -pressure * v.a**2 / ((v.a + v.t) ** 2 - v.a**2),
        ),
        (
            2,
            [4, 5, 6, 7],
            near(z, v.a + v.t + v.projection),
            -pressure * v.b**2 / ((v.b + v.tn) ** 2 - v.b**2),
        ),
    ]
    for face, corners, mask, load in faces:
        ids = np.flatnonzero(mask[cells[:, corners]].all(axis=1))
        if not len(ids):
            raise ValueError(f"Missing pressure face P{face}")
        yield face, ids, load


def pressure_cards(v, xyz, cells, pressure):
    yield from ccx.pressure_cards(tuple(pressure_faces(v, xyz, cells, pressure)))


def pressure_restraints(v, xyz):
    """Two symmetry planes and one z anchor. Rows use zero-based node indices."""
    x, y, z = xyz.T
    fixed = np.column_stack((near(x, 0), near(y, 0), np.zeros(len(x), bool)))
    anchor = np.flatnonzero(near(x, v.half_length) & near(y, 0) & near(z, -v.a))
    fixed[anchor.item(), 2] = True
    return fixed


def _station_x(v, station):
    return {"far": 0, "crown": v.b + v.tn + v.t, "junction": v.b + v.tn}[station]


def wall_nodes(v, xyz, station):
    x, y, z = xyz.T
    radius = -z if station == "far" else z
    ids = np.flatnonzero(
        near(x, _station_x(v, station))
        & near(y, 0)
        & (radius >= v.a - 1e-6)
        & (radius <= v.a + v.t + 1e-6)
    )
    ids = ids[np.argsort(radius[ids])]
    distance = radius[ids] - v.a
    if len(ids) < 2 or not near(distance[0], 0) or not near(distance[-1], v.t):
        raise ValueError("Incomplete SCL")
    return ids, distance


@dataclass(frozen=True)
class QuarterNozzle:
    """Zero-based C3D20R mesh, load faces, restraints and fixed wall stations."""

    vessel: Vessel
    pressure: Pressure
    layers: int
    splits: int
    nodes_mm: np.ndarray
    elements: np.ndarray

    def __post_init__(self):
        if not isinstance(self.pressure, Pressure) or self.pressure.mpa <= 0:
            raise ValueError("Positive internal pressure with units required")

    @classmethod
    def build(
        cls,
        directory: Path,
        vessel: Vessel,
        pressure: Pressure,
        layers: int,
        *,
        splits: int = 0,
    ):
        if not isinstance(pressure, Pressure) or pressure.mpa <= 0:
            raise ValueError("Positive internal pressure required")
        xyz, cells = mesh(directory, vessel, layers, splits=splits)
        # Count the extruded shell blocks and neck independently of Gmsh tags.
        strips = layers + splits
        shell = (116 * layers**2 + 8 * layers * strips) * strips
        neck = 4 * layers * strips * (strips + 3 * layers)
        if (
            cells.shape != (shell + neck, 20)
            or not np.isfinite(xyz).all()
            or cells.min() < 0
            or cells.max() >= len(xyz)
            or np.any(np.diff(np.sort(cells, axis=1), axis=1) == 0)
        ):
            raise ValueError("Invalid quarter-nozzle topology or coordinates")
        return cls(vessel, pressure, layers, splits, xyz, cells)

    @property
    def fixed(self):
        return pressure_restraints(self.vessel, self.nodes_mm)

    @property
    def faces(self):
        return tuple(
            pressure_faces(self.vessel, self.nodes_mm, self.elements, self.pressure.mpa)
        )

    def deck(self, *, balance=False):
        """Preserve the example deck. A balance run also requests nodal forces."""
        yield from ccx.model_cards(self.nodes_mm, self.elements)
        yield from ccx.boundary_cards(self.fixed)
        yield from ccx.pressure_cards(self.faces)
        if balance:
            yield "*NODE PRINT,NSET=ALL\nRF"
        yield "*NODE FILE\nU\n*EL FILE\nS\n*END STEP"

    def station(self, name):
        """Axial, hoop and outward axes. Both transverse axes reverse at the back."""
        v = self.vessel
        ids, _ = wall_nodes(v, self.nodes_mm, name)
        if len(ids) != 2 * (self.layers + self.splits) + 1:
            raise ValueError("Incomplete quadratic wall sampling")
        sign = -1 if name == "far" else 1
        x = _station_x(v, name)
        path = StraightSCL(
            (x, 0, sign * v.a),
            (x, 0, sign * (v.a + v.t)),
            ((1, 0, 0), (0, sign, 0), (0, 0, sign)),
            "ELASTIC",
            name,
            f"internal pressure {self.pressure.mpa:g} MPa",
        )
        # Wrapping at theta=pi leaves radius-scaled roundoff in y. Project
        # only within that roundoff, keeping the actual radial coordinates
        # and the independent endpoint check in StraightSCL.
        points = self.nodes_mm[ids].copy()
        tolerance = 64 * np.spacing(float(v.a + v.t))
        if np.any(np.abs(points[:, :2] - (x, 0)) > tolerance):
            raise ValueError("Nodes off the declared wall line")
        points[:, :2] = (x, 0)
        return path, ids, points

    @property
    def edge_nodes(self):
        v = self.vessel
        x, y, z = self.nodes_mm.T
        edge = np.flatnonzero(
            near(np.hypot(x, y), v.b + v.tn) & near(np.hypot(y, z), v.a + v.t) & (z > 0)
        )
        if len(edge) != 8 * self.layers + 1:
            raise ValueError("Incomplete corner ring")
        return edge
