"""2-D forced-roll CFD of a hull section (OpenFOAM v2312, interFoam) for roll damping.

Step 2 of the roll damping prediction path: the section of a prismatic hull
is rolled harmonically in a numerical wave tank and the roll moment history is
turned into an equivalent linear damping, which then replaces the empirical
eddy-making and bilge-keel terms where those are least reliable. The method
follows published 2-D Navier-Stokes studies of rolling rectangular and
rounded sections and barge sections with bilge keels (forced roll about a
fixed axis, VOF free surface, moment integrated on the hull, damping from the
component in phase with roll velocity over whole cycles; ITTC recommended
procedure 7.5-02-07-04.5 for the equal-energy linearisation).

Three generic sections are provided, all of the r2 article example (B 30 m,
T 5 m, KG 7 m, so the roll axis at G is 2 m above the waterline; depth 9 m):

* ``box``: sharp bilge corners;
* ``rounded``: quarter-circle bilges of radius 1.5 m (5 % of beam);
* either with bilge keels (``keels=True``): one flat plate per side, 0.45 m
  deep (1.5 % of beam) along the 45 deg bisector of the bilge, starting at
  the corner (box) or at the arc midpoint (rounded). The plate is modelled
  with a thickness of one tenth of its depth (``keel_thickness_ratio``), so
  the mesher can resolve it; the separation is fixed at its tip either way.

Every section is rolled at 10 deg and at the natural period of the r2 box
example (strip-theory natural period, about 8.46 s full scale), so the three
results compare at one frequency and one amplitude.

Scale and turbulence. The case runs at model scale (Froude scale 1:50 by
default, fresh water). The bilge Reynolds number is then of order 3e4 (1e5
for a 1:20 model), the regime of the public 2-D experiments and CFD of
rolling boxes, which used laminar solvers. At sharp corners and bilge keel
tips the separation point is fixed by the geometry, so eddy making and the
keel force depend weakly on Reynolds number; that is the assumption behind
Ikeda's sharp-corner and keel formulas too. ``turbulence="laminar"`` is
therefore the default. ``"kOmegaSST"`` writes k, omega and nut with wall
functions for a full-scale or rounded-bilge check, where the separation
point moves with Reynolds number and laminar flow over-predicts it.
Skin friction is not resolved at model scale either way (no prism layers);
its share of viscous damping depends on the section and scale.

Damping is reported per unit length and as the Froude-invariant
``B44_hat = B44' / (rho B**4 sqrt(g / B))`` (``B44'`` per unit length), so
the model-scale CFD and the full-scale Ikeda prediction compare directly.
The CFD moment includes hydrostatic restoring, added inertia and radiation;
:func:`digitalmodel.hydrodynamics.forced_roll_damping.forced_roll_coefficients`
keeps only the part in phase with roll velocity.

Mesh: blockMesh background slab, snappyHexMesh (castellate and snap) round
an STL of the section, extrudeMesh to a one-cell 2-D mesh. Mesh motion:
``dynamicMotionSolverFvMesh`` with ``displacementLaplacian`` (quadratic
inverse-distance diffusivity from the hull) and the hull points moved by
``solidBodyMotionDisplacement`` with ``oscillatingRotatingMotion``; the tank
stays fixed. Cells grow towards the tank ends (numerical beach) and the tank
is long enough that waves reflected from the ends do not reach the hull
within the simulated time.

Everything here is generic: no vessel, client or project data.
"""

from __future__ import annotations

import functools
import json
import math
import shutil
import stat
import tempfile
from dataclasses import asdict, dataclass
from pathlib import Path
from typing import Literal, Optional, Sequence

import numpy as np

from digitalmodel.common import validate
from digitalmodel.hydrodynamics import roll_damping_hull_library as lib
from digitalmodel.hydrodynamics.forced_roll_damping import (
    ForcedRollCase,
    ForcedRollDataError,
    forced_roll_coefficients,
)

__all__ = [
    "RollSectionCase",
    "r2_box_natural_period",
    "section_polygon",
    "hull_stl",
    "stl_triangles",
    "estimate_cells",
    "write_case",
    "read_moment_dat",
    "section_damping",
    "ikeda_reference",
    "openfoam_available",
    "standard_cases",
    "SEA_WATER_DENSITY",
]

SEA_WATER_DENSITY = 1025.0
FOAM_BASHRC_DEFAULT = "/usr/lib/openfoam/openfoam2312/etc/bashrc"
OPENFOAM_BINARIES = (
    "blockMesh", "snappyHexMesh", "extrudeMesh", "checkMesh", "setFields", "decomposePar",
    "interFoam", "reconstructPar", "foamToVTK", "mpirun",
)

Shape = Literal["box", "rounded"]
MeshLevel = Literal["coarse", "medium"]
Turbulence = Literal["laminar", "kOmegaSST"]


@functools.lru_cache(maxsize=4)
def r2_box_natural_period(amplitude_deg: float = 10.0) -> float:
    """Strip-theory natural roll period (s) of the r2 example box barge."""
    hull = lib.HullForm("box", "box", 100.0, 30.0, 5.0, 7.0)
    return lib.evaluate(hull, math.radians(amplitude_deg)).natural_period


def _graded_count(length: float, small: float, large: float) -> int:
    """Cells in a geometric run from ``small`` to ``large`` covering ``length``."""
    if large <= small * 1.0001:
        return max(1, round(length / small))
    best, err = 2, float("inf")
    for n in range(2, 2000):
        r = (large / small) ** (1.0 / (n - 1))
        total = small * (r**n - 1.0) / (r - 1.0)
        if abs(total - length) < err:
            best, err = n, abs(total - length)
    return best


@dataclass(frozen=True)
class RollSectionCase:
    """One 2-D forced-roll run of a generic hull section.

    Geometry is given at full scale (m); the case is written at
    ``1:scale`` (Froude) with ``rho``, ``nu`` of the model-scale water.
    ``period`` of ``None`` uses the r2 box natural period at ``amplitude_deg``.
    """

    shape: Shape = "box"
    keels: bool = False
    mesh: MeshLevel = "coarse"
    turbulence: Turbulence = "laminar"
    scale: float = 50.0
    beam: float = 30.0
    draft: float = 5.0
    kg: float = 7.0
    depth: float = 9.0
    corner: float = 1.5
    keel_depth: float = 0.45
    keel_thickness_ratio: float = 0.1
    amplitude_deg: float = 10.0
    period: Optional[float] = None
    periods_simulated: int = 8
    skip_cycles: float = 2.0
    rho: float = 998.2
    nu: float = 1.0e-6
    gravity: float = 9.80665
    cores: int = 16
    hours: float = 2.0
    n_between_levels: int = 3

    def __post_init__(self) -> None:
        if not isinstance(self.keels, bool):
            raise ValueError("keels must be a boolean")
        if self.shape not in ("box", "rounded"):
            raise ValueError(f"shape must be 'box' or 'rounded', not {self.shape!r}")
        if self.mesh not in ("coarse", "medium"):
            raise ValueError("mesh must be 'coarse' or 'medium'")
        if self.turbulence not in ("laminar", "kOmegaSST"):
            raise ValueError("turbulence must be 'laminar' or 'kOmegaSST'")
        for name in ("scale", "beam", "draft", "kg", "depth", "amplitude_deg", "rho", "nu", "hours"):
            v = getattr(self, name)
            if not (math.isfinite(v) and v > 0.0):
                raise ValueError(f"{name} must be finite and positive")
        if not (math.isfinite(self.gravity) and self.gravity > 0.0):
            raise ValueError(f"gravity must be finite and > 0, got {self.gravity}")
        if self.period is not None and not (math.isfinite(self.period) and self.period > 0.0):
            raise ValueError(f"period must be None or finite and > 0, got {self.period}")
        for name in ("corner", "keel_depth", "keel_thickness_ratio", "skip_cycles"):
            v = getattr(self, name)
            if not (math.isfinite(v) and v >= 0.0):
                raise ValueError(f"{name} must be finite and >= 0, got {v}")
        if not (math.isfinite(self.periods_simulated) and self.periods_simulated > 0):
            raise ValueError(f"periods_simulated must be finite and > 0, got {self.periods_simulated}")
        for name in ("cores", "n_between_levels"):
            v = getattr(self, name)
            if isinstance(v, bool) or not (math.isfinite(v) and v >= 1 and v == int(v)):
                raise ValueError(f"{name} must be an integer >= 1, got {v}")
        if self.depth <= self.draft:
            raise ValueError("depth must exceed draft")
        if self.shape == "rounded" and not (0.0 < self.corner < min(self.draft, self.beam / 2)):
            raise ValueError("rounded corner must be between 0 and min(draft, beam/2)")
        if self.keels and not (0.0 < self.keel_thickness_ratio < 0.5 and self.keel_depth > 0.0):
            raise ValueError("keel depth must be positive and thickness ratio in (0, 0.5)")
        if self.periods_simulated < self.skip_cycles + 3:
            raise ValueError("simulate at least three cycles after the start-up window")

    # --- naming and scaling ---------------------------------------------------

    @property
    def name(self) -> str:
        return f"{self.shape}{'_keels' if self.keels else ''}_{self.mesh}"

    @property
    def label(self) -> str:
        base = {"box": "Box", "rounded": "Rounded bilge"}[self.shape]
        return base + (" with bilge keels" if self.keels else "")

    def m(self, full: float) -> float:
        """Full-scale length to model scale."""
        return full / self.scale

    @property
    def full_period(self) -> float:
        return self.period if self.period is not None else r2_box_natural_period(self.amplitude_deg)

    @property
    def model_period(self) -> float:
        return self.full_period / math.sqrt(self.scale)

    @property
    def omega(self) -> float:
        """Model-scale roll frequency (rad/s)."""
        return 2.0 * math.pi / self.model_period

    @property
    def amplitude(self) -> float:
        return math.radians(self.amplitude_deg)

    @property
    def roll_axis_height(self) -> float:
        """Model-scale height of the roll axis (G) above the waterline."""
        return self.m(self.kg - self.draft)

    @property
    def keel_thickness(self) -> float:
        return self.keel_depth * self.keel_thickness_ratio

    def forced_roll_case(self) -> ForcedRollCase:
        """Model-scale regime numbers (Re, KC, bilge speed)."""
        return ForcedRollCase(
            beam=self.m(self.beam), draft=self.m(self.draft),
            roll_axis_height=self.roll_axis_height, amplitude=self.amplitude,
            period=self.model_period, corner=self.m(self.corner) if self.shape == "rounded" else 0.0,
            keel_breadth=self.m(self.keel_depth) if self.keels else 0.0,
            nu=self.nu, gravity=self.gravity,
        )

    # --- tank -----------------------------------------------------------------

    @property
    def wavelength(self) -> float:
        return self.gravity * self.model_period**2 / (2.0 * math.pi)

    @property
    def group_velocity(self) -> float:
        """Deep-water group velocity ``g T / (4 pi)`` at the roll period."""
        return self.gravity * self.model_period / (4.0 * math.pi)

    @property
    def end_time(self) -> float:
        return self.periods_simulated * self.model_period

    @property
    def tank_half_length(self) -> float:
        """Half-length so a wave leaving the hull at t = 0 at 1.5 times the
        group velocity cannot return before the end of the run."""
        travel = 1.5 * self.group_velocity * self.end_time / 2.0
        half = self.m(self.beam) / 2.0 + max(travel, 2.0 * self.wavelength)
        # Short periods: keep a graded run outside the uniform central region.
        return math.ceil(max(half, 1.5 * self.central_half_width) * 10.0) / 10.0

    @property
    def water_depth(self) -> float:
        return math.ceil(max(0.5 * self.wavelength, 10.0 * self.m(self.draft)) * 20.0) / 20.0

    @property
    def air_height(self) -> float:
        return round(max(0.4 * self.m(self.beam) * 1.0, 5.0 * self.m(self.depth - self.draft)), 3)

    @property
    def central_half_width(self) -> float:
        """Uniform background over ``|y| <`` this; graded beyond (beach)."""
        return round(max(2.5 * self.m(self.beam), 0.6 * self.wavelength), 3)

    # --- mesh sizes -----------------------------------------------------------

    @property
    def _bump(self) -> int:
        return 1 if self.mesh == "medium" else 0

    @property
    def background_cell(self) -> float:
        """Background cell, 1/30 of the beam (0.02 m for a 0.6 m model)."""
        return self.m(self.beam) / 30.0

    @property
    def levels(self) -> dict:
        b = self._bump
        return {
            "free_surface_far": 1 + b,
            "free_surface_near": 2 + b,
            "hull_box": 2 + b,
            "hull_surface": 4 + b,
            "keel": 6 + b,
        }

    def cell(self, level: int) -> float:
        return self.background_cell / 2**level

    @property
    def min_cell(self) -> float:
        return self.cell(self.levels["keel"] if self.keels else self.levels["hull_surface"])

    def time_step_estimate(self) -> float:
        """Courant 0.5 on the smallest cell at 1.5 times the bilge speed, capped at T/400."""
        u = 1.5 * self.forced_roll_case().bilge_speed
        return min(0.5 * self.min_cell / u, self.model_period / 400.0)

    def summary(self) -> dict:
        fr = self.forced_roll_case()
        dt = self.time_step_estimate()
        full = ForcedRollCase(
            beam=self.beam, draft=self.draft, roll_axis_height=self.kg - self.draft,
            amplitude=self.amplitude, period=self.full_period, nu=1.19e-6,
        )
        return {
            "name": self.name,
            "label": self.label,
            "shape": self.shape,
            "keels": self.keels,
            "mesh": self.mesh,
            "turbulence": self.turbulence,
            "scale": self.scale,
            "full_period": self.full_period,
            "model_period": self.model_period,
            "amplitude_deg": self.amplitude_deg,
            "model_beam": self.m(self.beam),
            "model_draft": self.m(self.draft),
            "roll_axis_height_model": self.roll_axis_height,
            "keel_depth_model": self.m(self.keel_depth) if self.keels else 0.0,
            "keel_thickness_model": self.m(self.keel_thickness) if self.keels else 0.0,
            "wavelength": self.wavelength,
            "tank_length": 2.0 * self.tank_half_length,
            "water_depth": self.water_depth,
            "end_time": self.end_time,
            "background_cell": self.background_cell,
            "hull_cell": self.cell(self.levels["hull_surface"]),
            "keel_cell": self.cell(self.levels["keel"]) if self.keels else None,
            "cells_estimate": estimate_cells(self),
            "time_step_estimate": dt,
            "steps_estimate": int(math.ceil(self.end_time / dt)),
            "Re_bilge_model": fr.reynolds,
            "KC_bilge": fr.keulegan_carpenter,
            "Re_bilge_full": full.reynolds,
            "bilge_speed_model": fr.bilge_speed,
        }


def standard_cases(**overrides) -> list[RollSectionCase]:
    """The six runs: box, rounded and box with keels, coarse and medium."""
    out = []
    for mesh in ("coarse", "medium"):
        for shape, keels in (("box", False), ("rounded", False), ("box", True)):
            out.append(RollSectionCase(shape=shape, keels=keels, mesh=mesh, **overrides))
    return out


# --------------------------------------------------------------------------- geometry

def _keel(base_a, base_b, root, direction, case: RollSectionCase, s: float):
    """Points base_a, tip_a, tip_b, base_b of a keel plate (model scale)."""
    d, t = case.keel_depth * s, case.keel_thickness * s
    dx, dz = direction
    px, pz = -dz, dx  # perpendicular
    tip = (root[0] + d * dx, root[1] + d * dz)
    ta = (tip[0] + 0.5 * t * px * _sgn(base_a, root, px, pz), tip[1] + 0.5 * t * pz * _sgn(base_a, root, px, pz))
    tb = (tip[0] - 0.5 * t * px * _sgn(base_a, root, px, pz), tip[1] - 0.5 * t * pz * _sgn(base_a, root, px, pz))
    return [base_a, ta, tb, base_b]


def _sgn(point, root, px, pz) -> float:
    return 1.0 if (point[0] - root[0]) * px + (point[1] - root[1]) * pz >= 0.0 else -1.0


def section_polygon(case: RollSectionCase, arc_points: int = 24) -> np.ndarray:
    """Closed section outline (model scale, y across, z up, z = 0 at the
    waterline), counter-clockwise, without repeating the first point.

    Starts at the starboard deck edge, runs down the starboard side, along the
    bottom, up the port side and back along the deck.
    """
    if isinstance(arc_points, bool) or not (
        isinstance(arc_points, (int, float)) and math.isfinite(arc_points)
        and arc_points >= 2 and arc_points == int(arc_points)
    ):
        raise ValueError(f"arc_points must be an integer >= 2, got {arc_points}")
    arc_points = int(arc_points)
    s = 1.0 / case.scale
    b2, d, top = case.beam / 2 * s, case.draft * s, (case.depth - case.draft) * s
    pts: list[tuple[float, float]] = []

    def starboard_bilge() -> list[tuple[float, float]]:
        if case.shape == "box":
            corner = (b2, -d)
            if not case.keels:
                return [corner]
            a = case.keel_thickness * s / math.sqrt(2.0)
            direction = (1 / math.sqrt(2), -1 / math.sqrt(2))
            return _keel((b2, -d + a), (b2 - a, -d), corner, direction, case, s)
        c = case.corner * s
        centre = (b2 - c, -d + c)
        if not case.keels:
            angs = np.linspace(0.0, -math.pi / 2, arc_points + 1)
            return [(centre[0] + c * math.cos(t), centre[1] + c * math.sin(t)) for t in angs]
        half = math.asin(0.5 * case.keel_thickness * s / c)
        mid = -math.pi / 4
        before = np.linspace(0.0, mid + half, arc_points // 2 + 1)
        after = np.linspace(mid - half, -math.pi / 2, arc_points // 2 + 1)
        arc_a = [(centre[0] + c * math.cos(t), centre[1] + c * math.sin(t)) for t in before]
        arc_b = [(centre[0] + c * math.cos(t), centre[1] + c * math.sin(t)) for t in after]
        root = (centre[0] + c * math.cos(mid), centre[1] + c * math.sin(mid))
        keel = _keel(arc_a[-1], arc_b[0], root, (math.cos(mid), math.sin(mid)), case, s)
        return arc_a[:-1] + keel + arc_b[1:]

    stbd = starboard_bilge()
    # clockwise in (y, z) going down the starboard side; reversed later
    pts.append((b2, top))
    pts.extend(stbd)
    port = [(-y, z) for (y, z) in reversed(stbd)]
    pts.extend(port)
    pts.append((-b2, top))
    poly = np.array(pts, dtype=float)
    # remove consecutive duplicates
    keep = [0] + [i for i in range(1, len(poly)) if np.hypot(*(poly[i] - poly[i - 1])) > 1e-12]
    poly = poly[keep]
    if _signed_area(poly) < 0.0:
        poly = poly[::-1]
    return poly


def _signed_area(poly: np.ndarray) -> float:
    y, z = poly[:, 0], poly[:, 1]
    return 0.5 * float(np.sum(y * np.roll(z, -1) - np.roll(y, -1) * z))


def _ear_clip(poly: np.ndarray) -> list[tuple[int, int, int]]:
    """Triangulate a simple counter-clockwise polygon by ear clipping."""
    idx = list(range(len(poly)))
    tris: list[tuple[int, int, int]] = []

    def cross(o, a, b):
        return (a[0] - o[0]) * (b[1] - o[1]) - (a[1] - o[1]) * (b[0] - o[0])

    def inside(p, a, b, c):
        return cross(a, b, p) >= -1e-15 and cross(b, c, p) >= -1e-15 and cross(c, a, p) >= -1e-15

    guard = 0
    while len(idx) > 3:
        guard += 1
        if guard > 100000:
            raise RuntimeError("ear clipping failed: polygon not simple")
        n = len(idx)
        for k in range(n):
            i0, i1, i2 = idx[(k - 1) % n], idx[k], idx[(k + 1) % n]
            a, b, c = poly[i0], poly[i1], poly[i2]
            if cross(a, b, c) <= 1e-18:
                continue
            if any(inside(poly[j], a, b, c) for j in idx if j not in (i0, i1, i2)):
                continue
            tris.append((i0, i1, i2))
            idx.pop(k)
            break
        else:
            raise RuntimeError("ear clipping found no ear: polygon not simple")
    tris.append(tuple(idx))
    return tris


def stl_triangles(case: RollSectionCase) -> np.ndarray:
    """Triangles (n, 3, 3) of the section extruded in x across and beyond the
    slab, closed with end caps, outward normals."""
    poly = section_polygon(case)
    h = case.background_cell
    x0, x1 = -h, 2.0 * h
    tris = []
    n = len(poly)
    for i in range(n):
        (ya, za), (yb, zb) = poly[i], poly[(i + 1) % n]
        p00, p01 = (x0, ya, za), (x0, yb, zb)
        p10, p11 = (x1, ya, za), (x1, yb, zb)
        # outward for a counter-clockwise (y, z) outline with x out of the page
        tris.append((p00, p01, p11))
        tris.append((p00, p11, p10))
    for a, b, c in _ear_clip(poly):
        # cap at x1 faces +x; (y, z) counter-clockwise seen from +x is
        # counter-clockwise in the right-handed (y, z) frame
        tris.append(((x1, *poly[a]), (x1, *poly[b]), (x1, *poly[c])))
        tris.append(((x0, *poly[a]), (x0, *poly[c]), (x0, *poly[b])))
    return np.array(tris, dtype=float)


def hull_stl(case: RollSectionCase, solid: str = "hull") -> str:
    """ASCII STL of the closed hull solid."""
    lines = [f"solid {solid}"]
    for tri in stl_triangles(case):
        nrm = np.cross(tri[1] - tri[0], tri[2] - tri[0])
        ln = np.linalg.norm(nrm)
        nrm = nrm / ln if ln > 0 else nrm
        lines.append(f"  facet normal {nrm[0]:.6e} {nrm[1]:.6e} {nrm[2]:.6e}")
        lines.append("    outer loop")
        for p in tri:
            lines.append(f"      vertex {p[0]:.9e} {p[1]:.9e} {p[2]:.9e}")
        lines.append("    endloop")
        lines.append("  endfacet")
    lines.append(f"endsolid {solid}")
    return "\n".join(lines) + "\n"


# --------------------------------------------------------------------------- sizing

def _grading(case: RollSectionCase):
    """Background block counts and multi-grading in y and z."""
    h = case.background_cell
    yc, yh = case.central_half_width, case.tank_half_length
    n_c = max(2, round(2 * yc / h))
    n_o = _graded_count(yh - yc, h, 8.0 * h)
    za = round(2.5 * case.m(case.depth - case.draft), 4)
    zb = -round(max(3.0 * case.m(case.draft), 2.0 * case.m(case.draft) + 0.05), 4)
    n_zc = max(2, round((za - zb) / h))
    n_zb = _graded_count(case.water_depth + zb, h, 4.0 * h)
    n_za = _graded_count(case.air_height - za, h, 2.0 * h)
    return {
        "ny": (n_o, n_c, n_o), "y": (-yh, -yc, yc, yh),
        "nz": (n_zb, n_zc, n_za), "z": (-case.water_depth, zb, za, case.air_height),
    }


def _regions(case: RollSectionCase) -> dict:
    """Refinement boxes (model scale): name -> (ymin, ymax, zmin, zmax, level)."""
    b, d = case.m(case.beam), case.m(case.draft)
    fb = case.m(case.depth - case.draft)
    excursion = case.amplitude * math.hypot(b / 2, d + case.roll_axis_height)
    lv = case.levels
    yc = case.central_half_width
    near = max(0.7 * d, 1.3 * excursion)
    return {
        "freeSurfaceFar": (-yc, yc, -0.4 * near, 0.4 * near + 1e-9, lv["free_surface_far"]),
        "freeSurfaceNear": (-b, b, -near, near, lv["free_surface_near"]),
        "hullBox": (-0.65 * b, 0.65 * b, -2.0 * d, fb + 0.5 * d, lv["hull_box"]),
    }


def _keel_spheres(case: RollSectionCase) -> list[tuple[tuple[float, float], float]]:
    """(centre (y, z), radius) of the refinement sphere round each keel."""
    if not case.keels:
        return []
    poly = section_polygon(case)
    d = case.m(case.keel_depth)
    out = []
    for sign in (1.0, -1.0):
        if case.shape == "box":
            root = (sign * case.m(case.beam) / 2, -case.m(case.draft))
        else:
            c = case.m(case.corner)
            ctr = (sign * (case.m(case.beam) / 2 - c), -case.m(case.draft) + c)
            root = (ctr[0] + sign * c / math.sqrt(2), ctr[1] - c / math.sqrt(2))
        mid = (root[0] + sign * 0.5 * d / math.sqrt(2), root[1] - 0.5 * d / math.sqrt(2))
        out.append((mid, 1.2 * d))
    del poly
    return out


def estimate_cells(case: RollSectionCase) -> int:
    """Rough 2-D cell count after snappyHexMesh and extrusion (an estimate,
    not a mesh: nested refinement areas plus surface bands)."""
    g = _grading(case)
    h0 = case.background_cell
    cells = float(sum(g["ny"]) * sum(g["nz"]))
    regs = sorted(_regions(case).values(), key=lambda r: r[4])
    for y0, y1, z0, z1, lev in regs:
        area = (y1 - y0) * (z1 - z0)
        cells += area / h0**2 * (4**lev - 1) * 0.5  # nested regions overlap; half credit
    poly = section_polygon(case)
    perim = float(np.sum(np.hypot(*(np.roll(poly, -1, axis=0) - poly).T)))
    hull_area = abs(_signed_area(poly))
    lbox, lsurf = case.levels["hull_box"], case.levels["hull_surface"]
    cells -= hull_area / case.cell(lbox) ** 2
    nb = case.n_between_levels
    for lev in range(lbox + 1, lsurf + 1):
        cells += 3.0 * nb * perim / case.cell(lev)
    for _, r in _keel_spheres(case):
        area = math.pi * r * r
        cells += area * (1.0 / case.cell(case.levels["keel"]) ** 2 - 1.0 / case.cell(lsurf) ** 2) * 0.6
    return int(round(cells, -2))


# --------------------------------------------------------------------------- writers

_HEADER = """/*--------------------------------*- C++ -*----------------------------------*\\
  2-D forced-roll section case (digitalmodel.hydrodynamics.roll_cfd_2d)
  OpenFOAM v2312 (ESI)
\\*---------------------------------------------------------------------------*/
FoamFile
{{
    version     2.0;
    format      ascii;
    class       {cls};
    object      {obj};
}}
// * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * //

"""


def _foam(cls: str, obj: str, body: str) -> str:
    return _HEADER.format(cls=cls, obj=obj) + body.strip("\n") + "\n\n// ************************************************************************* //\n"


def _v(*xs: float) -> str:
    return "(" + " ".join(f"{x:.9g}" for x in xs) + ")"


def _block_mesh_dict(case: RollSectionCase) -> str:
    g = _grading(case)
    h = case.background_cell
    y0, y3 = g["y"][0], g["y"][3]
    z0, z3 = g["z"][0], g["z"][3]
    ny, nz = g["ny"], g["nz"]
    nyt, nzt = sum(ny), sum(nz)
    ly = y3 - y0
    lz = z3 - z0
    ygrad = " ".join(
        f"({(g['y'][i + 1] - g['y'][i]) / ly:.6g} {ny[i] / nyt:.6g} {e:g})"
        for i, e in enumerate((0.125, 1, 8))
    )
    zgrad = " ".join(
        f"({(g['z'][i + 1] - g['z'][i]) / lz:.6g} {nz[i] / nzt:.6g} {e:g})"
        for i, e in enumerate((0.25, 1, 2))
    )
    verts = [
        (0, y0, z0), (h, y0, z0), (h, y3, z0), (0, y3, z0),
        (0, y0, z3), (h, y0, z3), (h, y3, z3), (0, y3, z3),
    ]
    body = f"""
scale   1;

// x: one cell (2-D slab, later extruded); y: across the tank; z: up, 0 at the still waterline
vertices
(
{chr(10).join('    ' + _v(*p) for p in verts)}
);

blocks
(
    hex (0 1 2 3 4 5 6 7) (1 {nyt} {nzt})
    simpleGrading
    (
        1
        ({ygrad})
        ({zgrad})
    )
);

edges
(
);

boundary
(
    front
    {{
        type empty;
        faces ((0 4 7 3));      // x = 0
    }}
    back
    {{
        type empty;
        faces ((1 2 6 5));      // x = slab thickness
    }}
    ends
    {{
        type wall;
        faces ((0 1 5 4) (3 7 6 2));    // y = tank ends
    }}
    bottom
    {{
        type wall;
        faces ((0 3 2 1));      // z = tank floor
    }}
    atmosphere
    {{
        type patch;
        faces ((4 5 6 7));
    }}
);
"""
    return _foam("dictionary", "blockMeshDict", body)


def _snappy_dict(case: RollSectionCase) -> str:
    h = case.background_cell
    regs = _regions(case)
    geo = ["    hull\n    {\n        type triSurfaceMesh;\n        file \"hull.stl\";\n    }"]
    ref = []
    for name, (y0, y1, z0, z1, lev) in regs.items():
        geo.append(
            f"    {name}\n    {{\n        type box;\n        min {_v(-h, y0, z0)};\n        max {_v(2 * h, y1, z1)};\n    }}"
        )
        ref.append(f"        {name}\n        {{\n            mode inside;\n            levels ((1e15 {lev}));\n        }}")
    for i, ((yc, zc), r) in enumerate(_keel_spheres(case)):
        name = f"keelZone{i + 1}"
        geo.append(
            f"    {name}\n    {{\n        type sphere;\n        centre {_v(0.5 * h, yc, zc)};\n        radius {r:.9g};\n    }}"
        )
        ref.append(
            f"        {name}\n        {{\n            mode inside;\n            levels ((1e15 {case.levels['keel']}));\n        }}"
        )
    lsurf = case.levels["hull_surface"]
    # a point in the water, away from the hull, not on a face
    g = _grading(case)
    loc = _v(0.37 * h, 0.61 * case.central_half_width + 0.0013, 0.43 * g["z"][1] - 0.0017)
    body = f"""
castellatedMesh true;
snap            true;
addLayers       false;

geometry
{{
{chr(10).join(geo)}
}}

castellatedMeshControls
{{
    maxLocalCells       20000000;
    maxGlobalCells      40000000;
    minRefinementCells  0;
    maxLoadUnbalance    0.10;
    nCellsBetweenLevels {case.n_between_levels};

    features
    (
    );

    refinementSurfaces
    {{
        hull
        {{
            level ({lsurf} {case.levels['keel'] if case.keels else lsurf});
            patchInfo {{ type wall; }}
        }}
    }}

    resolveFeatureAngle 30;

    refinementRegions
    {{
{chr(10).join(ref)}
    }}

    locationInMesh {loc};
    allowFreeStandingZoneFaces false;
}}

snapControls
{{
    nSmoothPatch    3;
    tolerance       2.0;
    nSolveIter      100;
    nRelaxIter      5;
    nFeatureSnapIter 10;
    implicitFeatureSnap true;
    explicitFeatureSnap false;
    multiRegionFeatureSnap false;
}}

addLayersControls
{{
    relativeSizes   true;
    layers          {{ }}
    expansionRatio  1.0;
    finalLayerThickness 0.3;
    minThickness    0.1;
    nGrow           0;
    featureAngle    60;
    nRelaxIter      3;
    nSmoothSurfaceNormals 1;
    nSmoothNormals  3;
    nSmoothThickness 10;
    maxFaceThicknessRatio 0.5;
    maxThicknessToMedialRatio 0.3;
    minMedialAxisAngle 90;
    nBufferCellsNoExtrude 0;
    nLayerIter      50;
}}

meshQualityControls
{{
    maxNonOrtho     65;
    maxBoundarySkewness 20;
    maxInternalSkewness 4;
    maxConcave      80;
    minVol          1e-15;
    minTetQuality   1e-15;
    minArea         -1;
    minTwist        0.02;
    minDeterminant  0.001;
    minFaceWeight   0.05;
    minVolRatio     0.01;
    minTriangleTwist -1;
    nSmoothScale    4;
    errorReduction  0.75;
    relaxed
    {{
        maxNonOrtho 75;
    }}
}}

mergeTolerance 1e-6;
"""
    return _foam("dictionary", "snappyHexMeshDict", body)


def _extrude_dict(case: RollSectionCase) -> str:
    body = f"""
// Rebuild a clean one-cell 2-D mesh from the front patch of the snappy slab
// (same route as the v2312 tutorial mesh/moveDynamicMesh/relativeMotion).
constructFrom   patch;
sourceCase      "<case>/mesh3d";
sourcePatches   (front);
exposedPatchName back;
flipNormals     true;
extrudeModel    linearNormal;
nLayers         1;
expansionRatio  1.0;
linearNormalCoeffs
{{
    thickness   {case.background_cell:.9g};
}}
mergeFaces      false;
mergeTol        0;
"""
    return _foam("dictionary", "extrudeMeshDict", body)


def _control_dict(case: RollSectionCase, mesh_only: bool = False) -> str:
    if mesh_only:
        body = """
application     snappyHexMesh;
startFrom       startTime;
startTime       0;
stopAt          endTime;
endTime         1;
deltaT          1;
writeControl    timeStep;
writeInterval   1;
purgeWrite      0;
writeFormat     binary;
writePrecision  10;
writeCompression off;
timeFormat      general;
timePrecision   6;
runTimeModifiable false;
"""
        return _foam("dictionary", "controlDict", body)
    tp = case.model_period
    body = f"""
application     interFoam;
startFrom       startTime;
startTime       0;
stopAt          endTime;
endTime         {case.end_time:.9g};    // {case.periods_simulated} roll periods
deltaT          {min(1e-4, case.time_step_estimate()):.3g};

// Snapshots every quarter period; purgeWrite keeps only the last period (4)
writeControl    adjustable;
writeInterval   {tp / 4.0:.9g};
purgeWrite      4;
writeFormat     binary;
writePrecision  10;
writeCompression off;
timeFormat      general;
timePrecision   8;
runTimeModifiable no;

adjustTimeStep  yes;
maxCo           0.5;
maxAlphaCo      0.5;
maxDeltaT       {tp / 400.0:.6g};

functions
{{
    rollMoment
    {{
        type            forces;
        libs            (forces);
        patches         (hull);
        rho             rho;
        CofR            {_v(0.0, 0.0, case.roll_axis_height)};
        writeControl    timeStep;
        writeInterval   1;
        log             false;
    }}
}}
"""
    return _foam("dictionary", "controlDict", body)


def _fv_schemes(case: RollSectionCase, mesh_only: bool = False) -> str:
    if mesh_only:
        body = """
ddtSchemes { default steadyState; }
gradSchemes { default Gauss linear; }
divSchemes { default none; }
laplacianSchemes { default Gauss linear corrected; }
interpolationSchemes { default linear; }
snGradSchemes { default corrected; }
"""
        return _foam("dictionary", "fvSchemes", body)
    turb = ""
    if case.turbulence == "kOmegaSST":
        turb = "    div(phi,k)      Gauss upwind;\n    div(phi,omega)  Gauss upwind;\n"
    body = f"""
ddtSchemes
{{
    default         Euler;
}}

gradSchemes
{{
    default         Gauss linear;
}}

divSchemes
{{
    div(rhoPhi,U)   Gauss linearUpwindV grad(U);
    div(phi,alpha)  Gauss vanLeer;
    div(phirb,alpha) Gauss linear;
{turb}    div(((rho*nuEff)*dev2(T(grad(U))))) Gauss linear;
}}

laplacianSchemes
{{
    default         Gauss linear corrected;
}}

interpolationSchemes
{{
    default         linear;
}}

snGradSchemes
{{
    default         corrected;
}}

wallDist
{{
    method          meshWave;
}}
"""
    return _foam("dictionary", "fvSchemes", body)


def _fv_solution(case: RollSectionCase, mesh_only: bool = False) -> str:
    if mesh_only:
        return _foam("dictionary", "fvSolution", "solvers { }\n")
    turb = "(U|k|omega)" if case.turbulence == "kOmegaSST" else "U"
    body = f"""
solvers
{{
    "alpha.water.*"
    {{
        nAlphaCorr      2;
        nAlphaSubCycles 1;
        cAlpha          1;
        MULESCorr       yes;
        nLimiterIter    5;
        solver          smoothSolver;
        smoother        symGaussSeidel;
        tolerance       1e-8;
        relTol          0;
    }}

    "pcorr.*"
    {{
        solver          PCG;
        preconditioner  DIC;
        tolerance       1e-6;
        relTol          0;
    }}

    p_rgh
    {{
        solver          GAMG;
        smoother        DIC;
        tolerance       1e-8;
        relTol          0.01;
    }}

    p_rghFinal
    {{
        $p_rgh;
        relTol          0;
    }}

    "{turb}.*"
    {{
        solver          smoothSolver;
        smoother        symGaussSeidel;
        tolerance       1e-7;
        relTol          0;
    }}

    "cellDisplacement.*"
    {{
        solver          GAMG;
        smoother        GaussSeidel;
        tolerance       1e-8;
        relTol          0;
    }}
}}

PIMPLE
{{
    momentumPredictor   no;
    nOuterCorrectors    2;
    nCorrectors         2;
    nNonOrthogonalCorrectors 1;
    correctPhi          yes;
    moveMeshOuterCorrectors yes;
}}

relaxationFactors
{{
    equations
    {{
        ".*"            1;
    }}
}}
"""
    return _foam("dictionary", "fvSolution", body)


def _dynamic_mesh_dict(case: RollSectionCase) -> str:
    body = """
// Tank fixed; hull points rolled by solidBodyMotionDisplacement (0/pointDisplacement);
// interior points follow by a Laplacian with quadratic inverse-distance diffusivity.
dynamicFvMesh       dynamicMotionSolverFvMesh;
motionSolverLibs    (fvMotionSolvers);
motionSolver        displacementLaplacian;

displacementLaplacianCoeffs
{
    diffusivity     quadratic inverseDistance (hull);
}
"""
    return _foam("dictionary", "dynamicMeshDict", body)


def _transport(case: RollSectionCase) -> str:
    body = f"""
phases          (water air);

water
{{
    transportModel  Newtonian;
    nu              {case.nu:.6g};
    rho             {case.rho:.6g};
}}

air
{{
    transportModel  Newtonian;
    nu              1.48e-05;
    rho             1;
}}

sigma           0;
"""
    return _foam("dictionary", "transportProperties", body)


def _turbulence(case: RollSectionCase) -> str:
    if case.turbulence == "laminar":
        return _foam("dictionary", "turbulenceProperties", "simulationType  laminar;\n")
    body = """
simulationType  RAS;

RAS
{
    RASModel        kOmegaSST;
    turbulence      on;
    printCoeffs     on;
}
"""
    return _foam("dictionary", "turbulenceProperties", body)


def _gravity(case: RollSectionCase) -> str:
    return _foam("uniformDimensionedVectorField", "g",
                 f"dimensions      [0 1 -2 0 0 0 0];\nvalue           (0 0 {-case.gravity:.6g});\n")


def _set_fields(case: RollSectionCase) -> str:
    g = _grading(case)
    h = case.background_cell
    body = f"""
defaultFieldValues
(
    volScalarFieldValue alpha.water 0
);

regions
(
    boxToCell
    {{
        box {_v(-h, g['y'][0] - 1.0, g['z'][0] - 1.0)} {_v(2 * h, g['y'][3] + 1.0, 0.0)};
        fieldValues
        (
            volScalarFieldValue alpha.water 1
        );
    }}
);
"""
    return _foam("dictionary", "setFieldsDict", body)


def _decompose(case: RollSectionCase) -> str:
    return _foam("dictionary", "decomposeParDict",
                 f"numberOfSubdomains {case.cores};\n\nmethod          scotch;\n")


def _field(cls: str, obj: str, dims: str, internal: str, patches: dict) -> str:
    bf = "\n".join(
        f"    {name}\n    {{\n" + "\n".join(f"        {line}" for line in spec) + "\n    }"
        for name, spec in patches.items()
    )
    body = f"""
dimensions      {dims};

internalField   {internal};

boundaryField
{{
    #includeEtc "caseDicts/setConstraintTypes"

{bf}
}}
"""
    return _foam(cls, obj, body)


def _fields(case: RollSectionCase) -> dict[str, str]:
    zero_v = "uniform (0 0 0)"
    out = {
        "alpha.water": _field("volScalarField", "alpha.water", "[0 0 0 0 0 0 0]", "uniform 0", {
            "hull": ["type zeroGradient;"],
            "ends": ["type zeroGradient;"],
            "bottom": ["type zeroGradient;"],
            "atmosphere": ["type inletOutlet;", "inletValue uniform 0;", "value uniform 0;"],
        }),
        "U": _field("volVectorField", "U", "[0 1 -1 0 0 0 0]", zero_v, {
            "hull": ["type movingWallVelocity;", f"value {zero_v};"],
            "ends": ["type slip;"],
            "bottom": ["type slip;"],
            "atmosphere": ["type pressureInletOutletVelocity;", f"value {zero_v};"],
        }),
        "p_rgh": _field("volScalarField", "p_rgh", "[1 -1 -2 0 0 0 0]", "uniform 0", {
            "hull": ["type fixedFluxPressure;", "value uniform 0;"],
            "ends": ["type fixedFluxPressure;", "value uniform 0;"],
            "bottom": ["type fixedFluxPressure;", "value uniform 0;"],
            "atmosphere": ["type totalPressure;", "p0 uniform 0;"],
        }),
        "pointDisplacement": _field("pointVectorField", "pointDisplacement", "[0 1 0 0 0 0 0]", zero_v, {
            "hull": [
                "type solidBodyMotionDisplacement;",
                "solidBodyMotionFunction oscillatingRotatingMotion;",
                "oscillatingRotatingMotionCoeffs",
                "{",
                f"    origin      {_v(0.0, 0.0, case.roll_axis_height)};",
                f"    amplitude   {_v(case.amplitude_deg, 0.0, 0.0)};   // deg, about x",
                f"    omega       {case.omega:.9g};",
                "}",
                f"value {zero_v};",
            ],
            "ends": ["type fixedValue;", f"value {zero_v};"],
            "bottom": ["type fixedValue;", f"value {zero_v};"],
            "atmosphere": ["type fixedValue;", f"value {zero_v};"],
        }),
        "cellDisplacement": _field("volVectorField", "cellDisplacement", "[0 1 0 0 0 0 0]", zero_v, {
            "hull": ["type cellMotion;", f"value {zero_v};"],
            "ends": ["type fixedValue;", f"value {zero_v};"],
            "bottom": ["type fixedValue;", f"value {zero_v};"],
            "atmosphere": ["type fixedValue;", f"value {zero_v};"],
        }),
    }
    if case.turbulence == "kOmegaSST":
        u = max(case.forced_roll_case().bilge_speed, 1e-3)
        k0 = 1.5 * (0.01 * u) ** 2
        om0 = math.sqrt(k0) / (0.09**0.25 * 0.07 * case.m(case.draft))
        far = ["type inletOutlet;", "inletValue $internalField;", "value $internalField;"]
        out["k"] = _field("volScalarField", "k", "[0 2 -2 0 0 0 0]", f"uniform {k0:.6g}", {
            "hull": ["type kqRWallFunction;", "value $internalField;"],
            "ends": ["type zeroGradient;"], "bottom": ["type zeroGradient;"], "atmosphere": far,
        })
        out["omega"] = _field("volScalarField", "omega", "[0 0 -1 0 0 0 0]", f"uniform {om0:.6g}", {
            "hull": ["type omegaWallFunction;", "value $internalField;"],
            "ends": ["type zeroGradient;"], "bottom": ["type zeroGradient;"], "atmosphere": far,
        })
        out["nut"] = _field("volScalarField", "nut", "[0 2 -1 0 0 0 0]", "uniform 0", {
            "hull": ["type nutkWallFunction;", "value uniform 0;"],
            "ends": ["type calculated;", "value uniform 0;"],
            "bottom": ["type calculated;", "value uniform 0;"],
            "atmosphere": ["type calculated;", "value uniform 0;"],
        })
    return out


_ALLRUN = r"""#!/usr/bin/env bash
# 2-D forced-roll section case: mesh, run (time boxed), extract, clean.
# Generated by digitalmodel.hydrodynamics.roll_cfd_2d. Exit codes:
#   0 completed, 3 OpenFOAM binary missing, 4 meshing failed,
#   124 solver time box reached (partial moment history kept), other = solver failed.
set -u
cd "$(dirname "$0")" || exit 1
CORES="${CORES:-@CORES@}"
HOURS="${HOURS:-@HOURS@}"
FOAM_BASHRC="${FOAM_BASHRC:-@BASHRC@}"
mkdir -p results logs

status() { printf '%s\n' "$1" > results/STATUS; }

if [ -z "${WM_PROJECT_DIR:-}" ] && [ -f "$FOAM_BASHRC" ]; then
    set +u; . "$FOAM_BASHRC" > /dev/null 2>&1; set -u
fi
for exe in @BINARIES@; do
    if ! command -v "$exe" > /dev/null 2>&1; then
        echo "missing OpenFOAM binary or MPI launcher: $exe (OpenFOAM v2312 binaries not installed?)" >&2
        status "failed: missing $exe"
        exit 3
    fi
done

run() {  # run <log> <cmd...>
    local log="$1"; shift
    "$@" > "logs/$log.log" 2>&1 || { echo "step failed: $* (see logs/$log.log)" >&2; status "failed: $log"; exit 4; }
}

# 1. Mesh: background slab and snappy in mesh3d/, then extrude a clean 2-D mesh here
( cd mesh3d && blockMesh > ../logs/blockMesh.log 2>&1 && snappyHexMesh -overwrite > ../logs/snappyHexMesh.log 2>&1 ) \
    || { echo "meshing failed (see logs/)" >&2; status "failed: mesh"; exit 4; }
run extrudeMesh extrudeMesh
run checkMesh checkMesh -constant
rm -rf mesh3d/constant/polyMesh            # the 3-D slab is large and no longer needed

# 2. Fields and decomposition
rm -rf 0 && cp -r 0.orig 0
run setFields setFields
run decomposePar decomposePar -force

# 3. Solve, time boxed
timeout --signal=TERM "${HOURS}h" mpirun -np "$CORES" interFoam -parallel > logs/interFoam.log 2>&1
rc=$?

# 4. Extract the roll moment history whatever happened
for f in postProcessing/rollMoment/*/moment*.dat postProcessing/rollMoment/*/force*.dat; do
    [ -f "$f" ] && cp "$f" results/
done
if [ "$rc" -eq 0 ]; then status completed
elif [ "$rc" -eq 124 ]; then status "timed_out"
else status "failed: interFoam exit $rc"
fi

# 5. Snapshots of the last period (purgeWrite keeps four), then clean up
if reconstructPar -newTimes > logs/reconstructPar.log 2>&1; then
    foamToVTK -noZero -fields '(alpha.water U p_rgh)' > logs/foamToVTK.log 2>&1 \
        && rm -rf results/snapshots && mv VTK results/snapshots
fi
rm -rf processor*
for d in [0-9]*; do
    case "$d" in 0|0.orig) continue ;; esac
    [ -d "$d" ] && rm -rf "$d"
done
exit "$rc"
"""


def _allrun(case: RollSectionCase) -> str:
    return (
        _ALLRUN.replace("@CORES@", str(case.cores))
        .replace("@HOURS@", f"{case.hours:g}")
        .replace("@BASHRC@", FOAM_BASHRC_DEFAULT)
        .replace("@BINARIES@", " ".join(OPENFOAM_BINARIES))
    )


def write_case(case: RollSectionCase, root: Path | str, overwrite: bool = False) -> Path:
    """Write the full case under ``root/case.name``; returns the case path.

    An existing case directory may hold finished results. It is replaced only
    with ``overwrite=True``; otherwise ``FileExistsError`` is raised.
    """
    d = Path(root) / case.name
    if not isinstance(overwrite, bool):
        raise ValueError("overwrite must be a boolean")
    if d.exists() and not overwrite:
        raise FileExistsError(f"{d} exists; pass overwrite=True to delete and rewrite it")
    files = {
        "mesh3d/system/controlDict": _control_dict(case, mesh_only=True),
        "mesh3d/system/fvSchemes": _fv_schemes(case, mesh_only=True),
        "mesh3d/system/fvSolution": _fv_solution(case, mesh_only=True),
        "mesh3d/system/blockMeshDict": _block_mesh_dict(case),
        "mesh3d/system/snappyHexMeshDict": _snappy_dict(case),
        "mesh3d/constant/triSurface/hull.stl": hull_stl(case),
        "system/controlDict": _control_dict(case),
        "system/fvSchemes": _fv_schemes(case),
        "system/fvSolution": _fv_solution(case),
        "system/extrudeMeshDict": _extrude_dict(case),
        "system/setFieldsDict": _set_fields(case),
        "system/decomposeParDict": _decompose(case),
        "constant/dynamicMeshDict": _dynamic_mesh_dict(case),
        "constant/transportProperties": _transport(case),
        "constant/turbulenceProperties": _turbulence(case),
        "constant/g": _gravity(case),
        "case.json": json.dumps(
            {"case": asdict(case), "summary": case.summary(), "slab_thickness": case.background_cell},
            indent=2,
        ),
        "Allrun": _allrun(case),
    }
    for name, text in _fields(case).items():
        files[f"0.orig/{name}"] = text
    # Stage on the same filesystem so generation and write failures leave
    # finished runs intact. Keep the old path recoverable until publication.
    d.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=d.parent) as staging:
        new = Path(staging) / "new"
        for rel, text in files.items():
            p = new / rel
            p.parent.mkdir(parents=True, exist_ok=True)
            p.write_text(text, encoding="utf-8", newline="\n")
        allrun = new / "Allrun"
        allrun.chmod(allrun.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP)
        if d.exists():
            if not overwrite or d.is_symlink() or not d.is_dir():
                raise FileExistsError(f"cannot replace {d}")
            # Keep the backup outside automatic cleanup if rollback fails.
            previous = d.rename(Path(staging + ".previous"))
            try:
                new.rename(d)
            except OSError:
                previous.rename(d)
                raise
            shutil.rmtree(previous)
        else:
            new.rename(d)
    return d


# --------------------------------------------------------------------------- post-processing

def read_moment_dat(path: Path | str) -> dict[str, np.ndarray]:
    """Parse an OpenFOAM v2312 ``forces`` ``moment.dat`` (or ``force.dat``).

    v2312 writes ``# Time total_x total_y total_z pressure_x ... viscous_z``
    (``#`` comment header, whitespace-separated values, optional porous
    columns). Single groups of parenthesised vectors are accepted.
    Combined legacy force and moment groups are not moment-only data.
    Duplicate times from a restart keep the last value. A data row that does not
    parse, has fewer than 10 columns or holds a nonfinite value raises
    ForcedRollDataError with its line number, because dropping it would leave a
    time gap in the damping fit (HY-18).
    """
    rows = []
    for number, line in enumerate(Path(path).read_text(encoding="utf-8").splitlines(), 1):
        s = line.strip()
        if not s or s.startswith("#"):
            continue
        if "".join(s.split()).count("((") > 1:
            raise ForcedRollDataError(f"{path}, line {number}: combined force/moment groups")
        vals = s.replace("(", " ").replace(")", " ").split()
        try:
            row = [float(v) for v in vals]
        except ValueError as exc:
            raise ForcedRollDataError(f"{path}, line {number}: {exc}") from exc
        if len(row) < 10:
            raise ForcedRollDataError(
                f"{path}, line {number}: expected at least 10 columns, found {len(row)}")
        if not np.isfinite(row).all():
            raise ForcedRollDataError(f"{path}, line {number}: nonfinite value")
        rows.append(row[:10])
    if not rows:
        raise ForcedRollDataError(f"no data rows in {path}")
    a = np.array(rows)
    # keep the last occurrence of each time, sorted
    _, idx = np.unique(a[::-1, 0], return_index=True)
    a = a[::-1][idx]
    return {"time": a[:, 0], "total": a[:, 1:4], "pressure": a[:, 4:7], "viscous": a[:, 7:10]}


def imposed_roll(case: RollSectionCase, t: Sequence[float]) -> np.ndarray:
    """Roll angle (rad) imposed by ``oscillatingRotatingMotion``: phi_a sin(omega t)."""
    return case.amplitude * np.sin(case.omega * np.asarray(t, dtype=float))


def _hat(b44_per_length: float, rho: float, beam: float, gravity: float) -> float:
    return b44_per_length / (rho * beam**4 * math.sqrt(gravity / beam))


def section_damping(
    case: RollSectionCase,
    t: Sequence[float],
    moment_x: Sequence[float],
    pressure_x: Optional[Sequence[float]] = None,
    viscous_x: Optional[Sequence[float]] = None,
    slab_thickness: Optional[float] = None,
) -> dict:
    """Equivalent linear roll damping of the section from the CFD moment.

    Returns model-scale ``B44'`` per unit length (N m s/rad per m), the
    Froude-invariant ``B44_hat``, the full-scale ``B44'`` (sea water) and,
    when given, the pressure and viscous parts of ``B44_hat``.
    """
    thick = slab_thickness if slab_thickness is not None else case.background_cell
    try:
        thick = validate.positive("slab_thickness", thick)
    except (TypeError, ValueError) as exc:
        raise ForcedRollDataError(str(exc)) from exc
    roll = imposed_roll(case, t)
    co = forced_roll_coefficients(t, roll, np.asarray(moment_x) / thick, case.omega, case.skip_cycles)
    b, g = case.m(case.beam), case.gravity
    hat = _hat(co.damping, case.rho, b, g)
    out = {
        "b44_model_per_m": co.damping,
        "in_phase_model_per_m": co.in_phase,
        "b44_hat": hat,
        "b44_full_per_m": hat * SEA_WATER_DENSITY * case.beam**4 * math.sqrt(g / case.beam),
        "cycles": co.cycles,
        "amplitude_fitted_deg": math.degrees(co.amplitude),
    }
    for key, series in (("pressure", pressure_x), ("viscous", viscous_x)):
        if series is not None:
            part = forced_roll_coefficients(t, roll, np.asarray(series) / thick, case.omega, case.skip_cycles)
            out[f"b44_hat_{key}"] = _hat(part.damping, case.rho, b, g)
    return out


@functools.lru_cache(maxsize=64)
def _ikeda(shape: str, keels: bool, beam: float, draft: float, kg: float, corner: float,
           keel_depth: float, amplitude_deg: float, period: float):
    length = 100.0
    hull = lib.HullForm(
        shape, shape, length, beam, draft, kg,
        corner=corner if shape == "rounded" else 0.0,
        keel_breadth=keel_depth if keels else 0.0,
        keel_length_fraction=1.0 if keels else 0.0,
    )
    res = lib.evaluate(hull, math.radians(amplitude_deg), omega=2.0 * math.pi / period)
    box = lib.evaluate(lib.HullForm("box", "box", length, beam, draft, kg), math.radians(amplitude_deg))
    return res, box, length


def ikeda_reference(case: RollSectionCase) -> dict:
    """Ikeda components per unit length for the same full-scale section, period
    and amplitude: eddy making, skin friction, bilge keels (keel along the whole
    2-D section) and 2-D (Frank) wave damping, with ``B44_hat`` and % of
    critical against the r2 box example and against the section's own value.

    The library is strip theory, so every component is linear in length; it is
    evaluated at 100 m and divided by 100.
    """
    res, box, length = _ikeda(
        case.shape, case.keels, case.beam, case.draft, case.kg, case.corner,
        case.keel_depth, case.amplitude_deg, case.full_period,
    )
    comp = {
        "eddy": res.eddy / length,
        "friction": res.friction / length,
        "bilge_keel": res.bilge_keel / length,
        "wave": res.wave / length,
    }
    comp["viscous"] = comp["eddy"] + comp["friction"] + comp["bilge_keel"]
    comp["total"] = comp["viscous"] + comp["wave"]
    rho, g, b = SEA_WATER_DENSITY, case.gravity, case.beam
    return {
        "per_m": comp,
        "b44_hat": {k: _hat(v, rho, b, g) for k, v in comp.items()},
        "pct_crit_box": {k: 100.0 * v * length / box.b_crit for k, v in comp.items()},
        "pct_crit_own": {k: 100.0 * v * length / res.b_crit for k, v in comp.items()},
        "eddy_method": res.eddy_method,
        "flags": list(res.flags),
        "omega_full": res.omega,
        "natural_period_own": res.natural_period,
    }


def openfoam_available(bashrc: str = FOAM_BASHRC_DEFAULT) -> tuple[bool, str]:
    """Whether the OpenFOAM v2312 solver binaries and an MPI launcher exist."""
    if shutil.which("interFoam") and shutil.which("mpirun"):
        return True, "on PATH"
    root = Path(bashrc).parent.parent
    found = list(root.glob("platforms/*/bin/interFoam"))
    if not found:
        return False, "OpenFOAM v2312 binaries not installed"
    if not shutil.which("mpirun"):
        return False, "MPI launcher (mpirun) not installed"
    return True, str(found[0].parent)
