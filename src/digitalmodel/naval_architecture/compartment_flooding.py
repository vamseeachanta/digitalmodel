# ABOUTME: Geometric compartment flooding by lost buoyancy: damaged equilibrium, damaged GZ,
# ABOUTME: progressive-flooding angle and the added-weight cross-check, fed to the damage screener
"""
Geometric compartment flooding by the lost-buoyancy method (issue #4929).

:mod:`damage_stability_screening` screens a damage case against cited survival criteria, but
until now its inputs came either from supplied added-weight data or from a licensed stability
program. This module computes the damaged condition from geometry, on the same clipper as
:mod:`heeled_hydrostatics`:

* A :class:`ClosedBody` is a closed, outward-oriented triangle surface in the hull frame. Build
  it from a mesh (:func:`closed_body`), as a plain box (:func:`box_body`) or as a box trimmed
  to the hull (:func:`hull_trimmed_box`). A :class:`Compartment` is a body with a
  permeability.
* :func:`float_damaged` finds the equilibrium waterplane at one heel (free or fixed trim) with
  the flooded compartments open to the sea. Lost buoyancy: the buoyant volume is the hull
  volume below the waterplane minus ``mu`` times each compartment's volume below the same
  plane. Displacement and G do not change.
* :func:`damaged_stability` sweeps heel toward the flooded side, finds the damaged equilibrium
  (GZ = 0 crossing; sinkage, trim, heel), the damaged GM, the GZ curve and the immersion angle
  of each downflooding point (the progressive-flooding angle).
* :func:`evaluate_lost_buoyancy_case` feeds that result to the existing cited survival criteria
  (46 CFR 174, MODU Code) in :mod:`damage_stability_screening`.
* :func:`added_weight_equilibrium_from_geometry` solves the same damage by the added-weight
  method (floodwater as weight at the final waterline, iterated), so that the two methods can
  be compared: they give the same final waterplane; GM differs and W GM does not.

Conventions are those of :mod:`heeled_hydrostatics`: hull frame x forward, y to port, z up,
keel at z = 0; heel positive to starboard; trim angle positive by the head; LCG from the aft
perpendicular ``x_ap``. Compartment meshes and downflooding points are in the hull frame.
Results report heel as a magnitude toward the flooded side, as the damage screener expects.

Limits (stated, not hidden)
---------------------------
* Every compartment must lie inside the hull; :func:`hull_trimmed_box` guarantees it, a
  supplied mesh is trusted (its volume and bounds are checked against the hull, not its
  shape). As in mesh_topology, overlapping compartment bounding boxes are refused
  because separate interiors cannot be established by this screen. Shared faces are allowed.
* Compartments flood freely to the external waterplane (open to the sea). Intermediate stages,
  cross-flooding time and air pockets are not modelled.
* The deck and superstructure are whatever the hull mesh says; a downflooding point is
  reported when it reaches the waterplane, flooding through it is not followed further.
* GM at equilibrium is the metacentric value ``I_T / V + n . (B - G)`` in the damaged
  waterplane (I_T about the longitudinal axis through its centroid, n the waterplane normal).
  With asymmetric flooding the product of inertia couples heel and trim; the GZ curve, which is
  solved with free trim at every heel, is exact, the GM is the usual small-angle value.

Validation (tests/naval_architecture/test_compartment_flooding.py): box barge with a midship
compartment (closed-form lost-buoyancy sinkage and GM), an end compartment and a wing
compartment against exact independent prism integrals, a published textbook bilging example,
and the added-weight comparison.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from typing import Optional, Sequence

import numpy as np
from scipy.optimize import minimize_scalar

from .damage_stability_screening import (DamageCaseResult, DamageCriteria, DamageGZAnalysis,
                                         FloodedCompartment, damage_gz_analysis,
                                         evaluate_damage_case)
from .heeled_hydrostatics import (RHO_SEAWATER_T_M3, Waterplane, _check_heel, _check_rho,
                                  _horizontal_x, _plane_normal, _waterplane)
from .hull_fixtures import box_mesh
from .mesh_clipping import (_cap_area_vector, _check_physical_faces, _clip_keep_below,
                            _closure_check)
from .mesh_geometry import (CANONICAL_AXES, UNIT_SCALE, MeshContractError, _SNAP_REL,
                            _axes_matrix, _read_only, _tetra_moments)
from .mesh_validation import TriMesh
from .vessel_stability_screening import GZCurve

__all__ = [
    "ClosedBody", "Compartment", "DownfloodingPoint", "DamagedPosition", "OpeningImmersion",
    "LostBuoyancyResult", "AddedWeightComparison",
    "closed_body", "box_body", "hull_trimmed_box", "body_below",
    "float_damaged", "damaged_stability", "evaluate_lost_buoyancy_case",
    "flooded_compartment_at", "added_weight_equilibrium_from_geometry",
]

_VOLUME_TOL_REL = 1e-11
_LEVER_TOL_REL = 1e-10
_MAX_VOLUME_ITER = 80
_MAX_TRIM_ITER = 60
_MAX_TRIM_STEP_RAD = 0.15
_ROOT_TOL_DEG = 1e-6
_DEFAULT_HEELS = tuple(float(h) for h in np.arange(0.0, 60.0 + 1e-9, 2.5))


# -- closed bodies ---------------------------------------------------------------------------


class ClosedBody:
    """Closed, outward-oriented triangle surface in the hull frame (metres).

    ``artificial`` marks cap faces made by trimming (signed fans, exempt from the degenerate
    face guard). The surface is checked closed (every directed edge has its reverse) and its
    two independent volume integrals must agree; the enclosed volume must be positive.
    """

    def __init__(self, vertices, faces, artificial=None, *, scale_diag: Optional[float] = None):
        v = np.array(vertices, dtype=float, copy=True)
        f = np.array(faces, dtype=np.int64, copy=True)
        if v.ndim != 2 or v.shape[1] != 3 or f.ndim != 2 or f.shape[1] != 3 or f.shape[0] < 4:
            raise MeshContractError("a closed body needs (N, 3) vertices and (M>=4, 3) faces")
        if not np.all(np.isfinite(v)):
            raise MeshContractError("closed body has non-finite vertex coordinates")
        if f.min() < 0 or f.max() >= v.shape[0]:
            raise MeshContractError("closed body face index out of range")
        a = (np.zeros(f.shape[0], bool) if artificial is None
             else np.array(artificial, dtype=bool, copy=True))
        if a.shape != (f.shape[0],):
            raise MeshContractError("artificial flags need one value per face")
        _closure_check(v, f)
        used = v[np.unique(f)]
        diag = float(np.linalg.norm(np.ptp(used, axis=0))) if scale_diag is None \
            else float(scale_diag)
        if not diag > 0.0:
            raise MeshContractError("closed body has zero extent")
        vol, centroid = _tetra_moments(v, f, None)
        if not vol > 0.0:
            raise MeshContractError(f"closed body volume {vol!r} m^3 is not positive "
                                    "(inverted orientation?)")
        self._vertices = _read_only(v)
        self._faces = _read_only(f)
        self._artificial = _read_only(a)
        self._scale_diag = diag
        self._volume = float(vol)
        self._centroid = _read_only(np.asarray(centroid, float))
        self._lo = _read_only(used.min(axis=0))
        self._hi = _read_only(used.max(axis=0))

    @classmethod
    def from_trimesh(cls, mesh: TriMesh) -> "ClosedBody":
        if not isinstance(mesh, TriMesh):
            raise MeshContractError("expected a validated TriMesh")
        return cls(mesh.vertices, mesh.faces, None, scale_diag=mesh.scale_diag)

    vertices = property(lambda self: self._vertices.view())
    faces = property(lambda self: self._faces.view())
    artificial = property(lambda self: self._artificial.view())
    scale_diag = property(lambda self: self._scale_diag)
    volume_m3 = property(lambda self: self._volume)
    centroid = property(lambda self: self._centroid.view())
    bounds = property(lambda self: (self._lo.view(), self._hi.view()))

    def used_vertices(self) -> np.ndarray:
        return self._vertices[np.unique(self._faces)]


def _as_body(obj) -> ClosedBody:
    if isinstance(obj, ClosedBody):
        return obj
    if isinstance(obj, TriMesh):
        return ClosedBody.from_trimesh(obj)
    raise MeshContractError("expected a TriMesh or a ClosedBody")


def closed_body(vertices, faces, *, units: str, axes: Sequence[str],
                flip_normals: bool = False) -> ClosedBody:
    """Validate a compartment or tank mesh with the full :class:`TriMesh` contract.

    Units and axes must be declared as for a hull. Unlike a hull, the body need not touch the
    keel: it is validated shifted to the baseline and returned in place.
    """
    if units not in UNIT_SCALE:
        raise MeshContractError(f"units must be one of {sorted(UNIT_SCALE)}, got {units!r}")
    r = _axes_matrix(axes)
    v = np.array(vertices, dtype=float, copy=True)
    if v.ndim != 2 or v.shape[1] != 3:
        raise MeshContractError(f"vertices must be an (N, 3) array, got shape {v.shape}")
    if not np.all(np.isfinite(v)):
        raise MeshContractError("mesh has non-finite vertex coordinates")
    canon = (v @ r.T) * UNIT_SCALE[units]
    f = np.asarray(faces)
    if f.ndim != 2 or f.shape[1] != 3 or not np.issubdtype(f.dtype, np.integer) \
            or f.min() < 0 or f.max() >= canon.shape[0]:
        raise MeshContractError("faces must be an (M, 3) array of valid vertex indices")
    z0 = float(canon[np.unique(f), 2].min())
    shift = np.array([0.0, 0.0, z0])
    mesh = TriMesh(canon - shift, f, units="m", axes=CANONICAL_AXES, flip_normals=flip_normals)
    return ClosedBody(mesh.vertices + shift, mesh.faces, None, scale_diag=mesh.scale_diag)


def _check_range(name, rng):
    a, b = (float(rng[0]), float(rng[1]))
    if not (math.isfinite(a) and math.isfinite(b)) or not b > a:
        raise MeshContractError(f"{name} range must be finite and increasing, got {rng!r}")
    return a, b


def box_body(x: Sequence[float], y: Sequence[float], z: Sequence[float]) -> ClosedBody:
    """Rectangular box ``x0 <= x <= x1``, ``y0 <= y <= y1``, ``z0 <= z <= z1`` (hull frame)."""
    (x0, x1), (y0, y1), (z0, z1) = (_check_range("x", x), _check_range("y", y),
                                    _check_range("z", z))
    v, f = box_mesh(x1 - x0, y1 - y0, z1 - z0)
    v = v + np.array([0.5 * (x0 + x1), 0.5 * (y0 + y1), z0])
    return ClosedBody(v, f)


def _cap(verts, faces, art, boundary):
    c, _ = _cap_area_vector(verts, boundary)
    ci = verts.shape[0]
    verts = np.vstack([verts, c])
    cap = np.column_stack([np.full(boundary.shape[0], ci), boundary[:, 1], boundary[:, 0]])
    return verts, np.vstack([faces, cap]), np.concatenate([art, np.ones(cap.shape[0], bool)])


def hull_trimmed_box(hull, *, x: Optional[Sequence[float]] = None,
                     y: Optional[Sequence[float]] = None,
                     z: Optional[Sequence[float]] = None) -> ClosedBody:
    """The part of the hull inside a box (any side may be left open with ``None``).

    The hull is cut by each bounding plane in turn and each cut is capped, so the result
    follows the shell where the box reaches outside it. A side compartment is
    ``y=(0, big)`` for port or ``y=(-big, 0)`` for starboard; a double bottom is ``z=(0, h)``.
    Refused if the box misses the hull.
    """
    body = _as_body(hull)
    planes = []
    for axis, rng in enumerate((x, y, z)):
        if rng is None:
            continue
        lo, hi = _check_range("xyz"[axis], rng)
        e = np.zeros(3)
        e[axis] = 1.0
        planes += [(-e, -lo), (e, hi)]
    if not planes:
        raise MeshContractError("hull_trimmed_box needs at least one bounded range")
    verts, faces, art = body.vertices, body.faces, body.artificial
    eps = _SNAP_REL * body.scale_diag
    for n, d in planes:
        verts, faces, art, boundary, _ = _clip_keep_below(verts, faces, art, n, d, eps)
        if faces.shape[0] == 0:
            raise MeshContractError(f"the box misses the hull (nothing below plane {n} = {d})")
        if boundary.shape[0]:
            _check_physical_faces(verts, faces, art)
            verts, faces, art = _cap(verts, faces, art, boundary)
    return ClosedBody(verts, faces, art, scale_diag=body.scale_diag)


@dataclass(frozen=True)
class Compartment:
    """A floodable space: closed body in the hull frame and a permeability in (0, 1]."""

    name: str
    body: ClosedBody
    permeability: float = 1.0

    def __post_init__(self) -> None:
        if not isinstance(self.name, str) or not self.name:
            raise MeshContractError("compartment needs a name")
        if not isinstance(self.body, ClosedBody):
            raise MeshContractError(f"compartment {self.name!r}: body must be a ClosedBody")
        mu = float(self.permeability)
        if not math.isfinite(mu) or not 0.0 < mu <= 1.0:
            raise MeshContractError(f"compartment {self.name!r}: permeability must be in (0, 1]")
        object.__setattr__(self, "permeability", mu)


@dataclass(frozen=True)
class DownfloodingPoint:
    """An unprotected opening (hull frame, metres) whose immersion starts progressive flooding."""

    name: str
    x_m: float
    y_m: float
    z_m: float

    def __post_init__(self) -> None:
        if not all(math.isfinite(float(v)) for v in (self.x_m, self.y_m, self.z_m)):
            raise MeshContractError(f"downflooding point {self.name!r} must be finite")

    @property
    def point(self) -> np.ndarray:
        return np.array([self.x_m, self.y_m, self.z_m], float)


# -- one cut ---------------------------------------------------------------------------------


@dataclass(frozen=True)
class BodyCut:
    """Part of a closed body below the plane ``n . p = d``."""

    state: str                     # "cut", "dry" or "submerged"
    volume_m3: float
    centroid: Optional[np.ndarray]
    waterplane: Optional[Waterplane]


def body_below(body: ClosedBody, normal: Sequence[float], offset_m: float) -> BodyCut:
    """Volume, centroid and waterplane of ``body`` below ``normal . p = offset_m``."""
    n = np.asarray(normal, float)
    d = float(offset_m)
    if n.shape != (3,) or not np.isfinite(n).all() or not math.isfinite(d):
        raise MeshContractError("plane normal and offset_m must be finite 3D plane coefficients")
    length = math.hypot(*n)
    if not length or not math.isfinite(length) or not math.isfinite(d / length):
        raise MeshContractError("plane normal must have finite nonzero length and usable offset")
    n, d = n / length, d / length
    eps = _SNAP_REL * body.scale_diag
    verts, faces, art, boundary, _ = _clip_keep_below(body.vertices, body.faces,
                                                      body.artificial, n, d, eps)
    if faces.shape[0] == 0:
        return BodyCut("dry", 0.0, None, None)
    if boundary.shape[0] == 0:
        return BodyCut("submerged", body.volume_m3, body.centroid, None)
    _check_physical_faces(verts, faces, art)
    wp = _waterplane(verts, boundary, n)
    verts, faces, _ = _cap(verts, faces, art, boundary)
    _closure_check(verts, faces)
    vol, centroid = _tetra_moments(verts, faces, None)
    if not vol > 0.0:
        raise MeshContractError(f"volume below the plane {vol!r} m^3 is not positive")
    return BodyCut("cut", float(vol), centroid, wp)


@dataclass(frozen=True)
class _NetCut:
    volume: float
    centroid: np.ndarray
    hull_state: str
    area: float
    wp_centroid: Optional[np.ndarray]
    i_long: float
    i_trans: float
    flooded: tuple                  # (name, mu * V_below, centroid or None, waterplane or None)


def _net_cut(hull: ClosedBody, comps: Sequence[Compartment], n: np.ndarray, d: float) -> _NetCut:
    h = body_below(hull, n, d)
    vol = h.volume_m3
    mom = np.zeros(3) if h.centroid is None else h.volume_m3 * np.asarray(h.centroid)
    parts = []        # (sign*area, centroid) for waterplanes
    if h.waterplane is not None:
        parts.append((1.0, h.waterplane))
    flooded = []
    for c in comps:
        cut = body_below(c.body, n, d)
        mu = c.permeability
        flooded.append((c.name, mu * cut.volume_m3, cut.centroid, cut.waterplane))
        if cut.volume_m3 > 0.0:
            vol -= mu * cut.volume_m3
            mom = mom - mu * cut.volume_m3 * np.asarray(cut.centroid)
        if cut.waterplane is not None:
            parts.append((-mu, cut.waterplane))
    if not vol > 0.0:
        raise MeshContractError(f"net buoyant volume {vol!r} m^3 is not positive: a compartment "
                                "lies outside the hull or the damage exceeds the hull volume")
    centroid = mom / vol
    if not parts or h.waterplane is None:
        return _NetCut(vol, centroid, h.state, 0.0, None, 0.0, 0.0, tuple(flooded))
    ex = _horizontal_x(n)
    ev = np.cross(n, ex)
    area = sum(s * wp.area_m2 for s, wp in parts)
    if not area > 0.0:
        raise MeshContractError(f"net waterplane area {area!r} m^2 is not positive: a "
                                "compartment waterplane reaches outside the hull")
    f = sum(s * wp.area_m2 * wp.centroid for s, wp in parts) / area
    i_long = i_trans = 0.0
    for s, wp in parts:
        du = float((wp.centroid - f) @ ex)
        dv = float((wp.centroid - f) @ ev)
        i_long += s * (wp.i_long_m4 + wp.area_m2 * du * du)
        i_trans += s * (wp.i_trans_m4 + wp.area_m2 * dv * dv)
    return _NetCut(vol, centroid, h.state, float(area), f, float(i_long), float(i_trans),
                   tuple(flooded))


def _solve_net_offset(hull: ClosedBody, comps, n: np.ndarray, target: float,
                      guess: Optional[float]) -> tuple[float, _NetCut]:
    """Plane offset at which the net buoyant volume is ``target``: safeguarded Newton.

    The net volume is non-decreasing in the offset (its derivative is the net waterplane
    area, non-negative while compartments lie inside the hull), so bisection always holds.
    """
    heights = hull.used_vertices() @ n
    lo, hi = float(heights.min()), float(heights.max())
    d = 0.5 * (lo + hi) if guess is None or not lo < guess < hi else float(guess)
    tol = _VOLUME_TOL_REL * target
    for _ in range(_MAX_VOLUME_ITER):
        cut = _net_cut(hull, comps, n, d)
        f = cut.volume - target
        if cut.hull_state == "cut" and abs(f) <= tol:
            return d, cut
        if f < 0.0:
            lo = d
        else:
            hi = d
        d_new = d - f / cut.area if cut.area > 0.0 else None
        d = d_new if d_new is not None and lo < d_new < hi else 0.5 * (lo + hi)
        if hi - lo <= 1e-15 * hull.scale_diag:
            break
    raise MeshContractError(f"damaged waterplane for volume {target!r} m^3 did not converge "
                            f"(normal {n.tolist()}, last offset {d!r} m)")


# -- equilibrium at one heel -----------------------------------------------------------------


@dataclass(frozen=True)
class DamagedPosition:
    """Equilibrium at one heel with compartments flooded (lost buoyancy).

    Hull-frame positions except ``lcb_m`` (from the aft perpendicular). ``volume_m3`` is the
    net buoyant volume (= displacement / rho). ``flooded_m3`` gives mu x the volume of each
    compartment below the waterplane. Drafts are measured on the ship's vertical at the keel
    line (y = 0): ``draft_aft_m`` at the aft perpendicular, ``draft_fwd_m`` at the forward one.
    """

    heel_deg: float
    trim_angle_deg: float
    trim_by_stern_m: float
    displacement_t: float
    volume_m3: float
    plane_normal: np.ndarray
    plane_offset_m: float
    buoyancy_centre: np.ndarray
    lcb_m: float
    kn_m: float
    waterplane_area_m2: float
    waterplane_centroid: np.ndarray
    i_trans_m4: float
    i_long_m4: float
    draft_aft_m: float
    draft_mid_m: float
    draft_fwd_m: float
    flooded_m3: tuple[tuple[str, float], ...]
    g_m: np.ndarray = field(repr=False)

    def gz_m(self, kg_m: float) -> float:
        return self.kn_m - kg_m * math.sin(math.radians(self.heel_deg))

    def gm_m(self, kg_m: float) -> float:
        """Metacentric height I_T / V + n . (B - G) with G at (LCG, 0, ``kg_m``)."""
        g = np.array([self.g_m[0], 0.0, float(kg_m)])
        return self.i_trans_m4 / self.volume_m3 + float(self.plane_normal @ (self.buoyancy_centre - g))

    def freeboard_m(self, point: Sequence[float]) -> float:
        """Height of a hull-frame point above the waterplane (negative when immersed)."""
        return float(self.plane_normal @ np.asarray(point, float) - self.plane_offset_m)


def _check_comps(hull: ClosedBody, comps) -> tuple[Compartment, ...]:
    comps = tuple(comps)
    names = set()
    lo, hi = hull.bounds
    tol = 1e-9 * hull.scale_diag
    for index, c in enumerate(comps):
        if not isinstance(c, Compartment):
            raise MeshContractError("compartments must be Compartment objects")
        if c.name in names:
            raise MeshContractError(f"duplicate compartment name {c.name!r}")
        names.add(c.name)
        clo, chi = c.body.bounds
        if np.any(clo < lo - tol) or np.any(chi > hi + tol):
            raise MeshContractError(f"compartment {c.name!r} reaches outside the hull bounds")
        for other in comps[:index]:
            olo, ohi = other.body.bounds
            if np.all(np.minimum(chi, ohi) - np.maximum(clo, olo) > tol):
                raise MeshContractError(f"overlapping compartment bounds: {other.name!r}, {c.name!r}")
    if sum(c.body.volume_m3 for c in comps) > hull.volume_m3 * (1.0 + 1e-9):
        raise MeshContractError("compartment volumes exceed the hull volume")
    return comps


def _drafts(n, d, xa, length):
    def at(x):
        return (d - n[0] * x) / n[2] if abs(n[2]) > 1e-12 else math.inf
    return at(xa), at(xa + 0.5 * length), at(xa + length)


def float_damaged(
    hull,
    compartments: Sequence[Compartment],
    displacement_t: float,
    heel_deg: float,
    *,
    lcg_m: float,
    vcg_m: float = 0.0,
    free_trim: bool = True,
    trim_angle_deg: float = 0.0,
    x_ap: Optional[float] = None,
    lpp: Optional[float] = None,
    rho_t_m3: float = RHO_SEAWATER_T_M3,
    trim_vcg_m: Optional[float] = None,
    _start: Optional[tuple[float, float]] = None,
) -> DamagedPosition:
    """Lost-buoyancy equilibrium at ``heel_deg`` with G at (LCG from AP, 0, VCG).

    With no compartments this is the intact :func:`heeled_hydrostatics.float_at`. With free
    trim the trim angle is solved so that the damaged centre of buoyancy and G share a
    vertical; otherwise it is held at ``trim_angle_deg`` (positive by the head). The trim
    balance uses ``trim_vcg_m`` when given (KG with the longitudinal free-surface correction,
    #6198), else ``vcg_m``.
    """
    body = _as_body(hull)
    comps = _check_comps(body, compartments)
    if not isinstance(free_trim, bool):
        raise MeshContractError("free_trim must be a boolean")
    phi = math.radians(_check_heel(heel_deg))
    rho = _check_rho(rho_t_m3)
    lo, hi = body.bounds
    xa = float(lo[0]) if x_ap is None else float(x_ap)
    length = float(hi[0] - lo[0]) if lpp is None else float(lpp)
    if not (math.isfinite(xa) and math.isfinite(length)) or length <= 0.0:
        raise MeshContractError("x_ap must be finite and lpp positive")
    disp = float(displacement_t)
    if not math.isfinite(disp) or disp <= 0.0:
        raise MeshContractError("displacement must be finite and positive")
    target = disp / rho
    reserve = body.volume_m3 - sum(c.permeability * c.body.volume_m3 for c in comps)
    if target >= reserve * (1.0 - 1e-9):
        raise MeshContractError(
            f"displacement {disp!r} t needs {target!r} m^3, at or above the damaged buoyant "
            f"volume {reserve!r} m^3 of the fully immersed hull: the vessel sinks")
    vcg_trim = vcg_m if trim_vcg_m is None else trim_vcg_m
    if not (math.isfinite(lcg_m) and math.isfinite(vcg_m) and math.isfinite(vcg_trim)):
        raise MeshContractError("LCG and VCG must be finite")
    g = np.array([xa + float(lcg_m), 0.0, float(vcg_m)])
    g_trim = np.array([g[0], 0.0, float(vcg_trim)])
    theta = math.radians(float(trim_angle_deg)) if _start is None else _start[0]
    if not math.isfinite(theta) or abs(theta) >= 0.5 * math.pi:
        raise MeshContractError("trim angle must be finite and within +/-90 deg")
    guess = None if _start is None else _start[1]
    lever_tol = _LEVER_TOL_REL * body.scale_diag
    lever = math.nan
    for _ in range(_MAX_TRIM_ITER):
        n = _plane_normal(phi, theta)
        d, cut = _solve_net_offset(body, comps, n, target, guess)
        if not free_trim:
            break
        exh = _horizontal_x(n)
        lever = float((cut.centroid - g_trim) @ exh)
        if abs(lever) <= lever_tol:
            break
        slope = cut.i_long / cut.volume + float(n @ (cut.centroid - g_trim))
        if not slope > 0.0:
            raise MeshContractError(f"no stable free-trim damaged equilibrium at heel "
                                    f"{heel_deg!r} deg: d(lever)/d(trim) = {slope!r} m")
        theta += max(-_MAX_TRIM_STEP_RAD, min(_MAX_TRIM_STEP_RAD, -lever / slope))
        if abs(theta) >= 0.5 * math.pi:
            raise MeshContractError(f"damaged free-trim solution left +/-90 deg at heel "
                                    f"{heel_deg!r}")
        guess = float(_plane_normal(phi, theta) @ cut.wp_centroid)
    else:
        raise MeshContractError(f"damaged free-trim equilibrium did not converge at heel "
                                f"{heel_deg!r} deg (lever {lever!r} m)")
    b = cut.centroid
    et = np.array([0.0, -math.cos(phi), math.sin(phi)])
    t_aft, t_mid, t_fwd = _drafts(n, d, xa, length)
    return DamagedPosition(
        heel_deg=math.degrees(phi), trim_angle_deg=math.degrees(theta),
        trim_by_stern_m=-length * math.tan(theta), displacement_t=disp,
        volume_m3=cut.volume, plane_normal=n, plane_offset_m=d, buoyancy_centre=b,
        lcb_m=float(b[0] - xa), kn_m=float(b @ et), waterplane_area_m2=cut.area,
        waterplane_centroid=cut.wp_centroid, i_trans_m4=cut.i_trans, i_long_m4=cut.i_long,
        draft_aft_m=float(t_aft), draft_mid_m=float(t_mid), draft_fwd_m=float(t_fwd),
        flooded_m3=tuple((name, float(v)) for name, v, _, _ in cut.flooded), g_m=g)


# -- damaged stability sweep -----------------------------------------------------------------


@dataclass(frozen=True)
class OpeningImmersion:
    """First heel (toward the flooded side) at which a downflooding point reaches the water.

    ``immersion_deg`` is None when the point stays above water over the swept range; 0 when it
    is already immersed in the upright damaged condition.
    """

    name: str
    immersion_deg: Optional[float]
    freeboard_at_equilibrium_m: Optional[float]


@dataclass(frozen=True)
class LostBuoyancyResult:
    """Damaged condition by lost buoyancy.

    ``side`` is +1 when the vessel lists to starboard, -1 to port. ``heel_deg`` and ``gz_m`` are
    magnitudes toward that side (heel 0 first, as :class:`GZCurve` needs); the refined
    equilibrium angle is inserted into the tabulation. ``equilibrium`` is None when GZ stays
    negative over the swept range (the vessel capsizes). ``gm_m`` is the metacentric height at
    the equilibrium (or upright when there is none), ``sinkage_m`` the rise of the midship
    keel-line draft over the intact condition.
    """

    displacement_t: float
    kg_fluid_m: float
    side: int
    heel_deg: tuple[float, ...]
    gz_m: tuple[float, ...]
    positions: tuple[DamagedPosition, ...]
    intact: DamagedPosition
    equilibrium: Optional[DamagedPosition]
    equilibrium_heel_deg: Optional[float]
    gm_m: float
    sinkage_m: Optional[float]
    openings: tuple[OpeningImmersion, ...]
    downflooding_angle_deg: Optional[float]
    downflooding_opening: Optional[str]

    @property
    def gz_curve(self) -> GZCurve:
        return GZCurve(heel_deg=self.heel_deg, gz_m=self.gz_m)


def _bracket_root(fun, a, fa, b, fb, tol=_ROOT_TOL_DEG, max_iter=80):
    """Root of ``fun`` in [a, b] with fa < 0 <= fb (Illinois regula falsi, bisection guard)."""
    side = 0
    x = b
    for _ in range(max_iter):
        if b - a <= tol:
            break
        x = (a * fb - b * fa) / (fb - fa)
        if not a < x < b:
            x = 0.5 * (a + b)
        fx = fun(x)
        if fx < 0.0:
            a, fa = x, fx
            if side == -1:
                fb *= 0.5
            side = -1
        else:
            b, fb = x, fx
            if side == 1:
                fa *= 0.5
            side = 1
    return b


def damaged_stability(
    hull,
    compartments: Sequence[Compartment],
    displacement_t: float,
    *,
    lcg_m: float,
    kg_fluid_m: float,
    heel_deg: Sequence[float] = _DEFAULT_HEELS,
    downflooding_points: Sequence[DownfloodingPoint] = (),
    side: str = "auto",
    free_trim: bool = True,
    x_ap: Optional[float] = None,
    lpp: Optional[float] = None,
    rho_t_m3: float = RHO_SEAWATER_T_M3,
    kg_fluid_long_m: Optional[float] = None,
) -> LostBuoyancyResult:
    """Damaged equilibrium, GZ curve and progressive-flooding angle by lost buoyancy.

    ``heel_deg`` are magnitudes (start at 0, strictly increasing, at most 90). ``side`` is
    ``"auto"`` (the side the upright damaged GZ heels toward; starboard when symmetric),
    ``"starboard"`` or ``"port"``. ``kg_fluid_m`` includes the transverse free-surface
    correction of the intact tanks. ``kg_fluid_long_m``, with the longitudinal correction, is
    the VCG for the free-trim balance; it defaults to ``kg_fluid_m``. Each downflooding point
    is tracked over the sweep and the heel at which it reaches the waterplane is refined by
    root finding; the least of these is the progressive-flooding angle.
    """
    body = _as_body(hull)
    comps = _check_comps(body, compartments)
    if not comps:
        raise MeshContractError("a damage case needs at least one compartment")
    heels = [float(h) for h in heel_deg]
    if len(heels) < 3 or heels[0] != 0.0 or any(b <= a for a, b in zip(heels, heels[1:])) \
            or heels[-1] > 90.0:
        raise MeshContractError("heel_deg must start at 0, increase strictly, end at or "
                                "below 90 deg and have at least 3 angles")
    kg = float(kg_fluid_m)
    if not math.isfinite(kg):
        raise MeshContractError("kg_fluid_m must be finite")
    kg_long = kg if kg_fluid_long_m is None else float(kg_fluid_long_m)
    if not math.isfinite(kg_long):
        raise MeshContractError("kg_fluid_long_m must be finite")
    if side not in ("auto", "starboard", "port"):
        raise MeshContractError("side must be 'auto', 'starboard' or 'port'")
    kw = dict(lcg_m=lcg_m, vcg_m=kg, free_trim=free_trim, x_ap=x_ap, lpp=lpp, rho_t_m3=rho_t_m3,
              trim_vcg_m=kg_long)
    points = tuple(downflooding_points)
    if len({p.name for p in points}) != len(points):
        raise MeshContractError("downflooding point names must be unique")

    intact = float_damaged(body, (), displacement_t, 0.0, **kw)
    upright = float_damaged(body, comps, displacement_t, 0.0, **kw)
    tol_gz = 1e-9 * body.scale_diag
    if side == "auto":
        s = -1 if upright.kn_m > tol_gz else 1
    else:
        s = 1 if side == "starboard" else -1

    def solve(mag, start=None):
        return float_damaged(body, comps, displacement_t, s * mag, _start=start, **kw)

    def start_of(p):
        return (math.radians(p.trim_angle_deg), p.plane_offset_m)

    positions = [upright]
    for h in heels[1:]:
        positions.append(solve(h, start_of(positions[-1])))

    def gz_of(p):
        return s * p.gz_m(kg)

    gz = [gz_of(p) for p in positions]

    # equilibrium: first crossing of GZ from negative to non-negative, or a stable upright
    eq_heel = eq_pos = None
    # A coarse first step can lie beyond the angle of loll. Test the
    # local restoring slope before accepting a zero upright lever.
    balanced = abs(gz[0]) <= tol_gz
    if balanced and gz[1] >= 0.0:
        probe = min(0.01, heels[1] / 2)
        near = solve(probe, start_of(upright))
        if gz_of(near) < 0.0 or upright.gm_m(kg) <= 0.0:
            # Retain the negative arm in the curve used for the survival check.
            heels.insert(1, probe)
            positions.insert(1, near)
            gz.insert(1, gz_of(near))
    if balanced and upright.gm_m(kg) > 0.0 and gz[1] > 0.0:
        eq_heel, eq_pos = 0.0, upright
    else:
        for j in range(len(heels) - 1):
            if gz[j] < 0.0 <= gz[j + 1] or (j == 0 and balanced and gz[1] >= 0.0):
                cache = {}

                def f(mag, j=j):
                    p = solve(mag, start_of(positions[j]))
                    cache[mag] = p
                    return gz_of(p)

                eq_heel = _bracket_root(f, heels[j], min(gz[j], -tol_gz), heels[j + 1], gz[j + 1])
                eq_pos = cache.get(eq_heel) or solve(eq_heel, start_of(positions[j]))
                break

    # tabulation with the refined equilibrium inserted
    tab = list(zip(heels, gz, positions))
    if eq_pos is not None and eq_heel not in heels:
        tab.append((eq_heel, gz_of(eq_pos), eq_pos))
        tab.sort(key=lambda r: r[0])

    openings = []
    for pt in points:
        p_xyz = pt.point
        fb = [p.freeboard_m(p_xyz) for _, _, p in tab]
        fb_eq = None if eq_pos is None else eq_pos.freeboard_m(p_xyz)
        if fb[0] <= 0.0:
            openings.append(OpeningImmersion(pt.name, 0.0, fb_eq))
            continue
        ang = None
        for k in range(len(tab) - 1):
            a, b = tab[k][0], tab[k + 1][0]
            start = start_of(tab[k][2])

            def freeboard(mag):
                return solve(mag, start).freeboard_m(p_xyz)

            end = fb[k + 1]
            if end > 0.0:
                # An opening can immerse and emerge between dry endpoints.
                low = minimize_scalar(freeboard, bounds=(a, b), method="bounded",
                                      options={"xatol": _ROOT_TOL_DEG})
                if not low.success:
                    raise MeshContractError("opening freeboard minimum did not converge")
                if low.fun > 0.0:
                    continue
                b, end = low.x, low.fun
            ang = _bracket_root(lambda h: -freeboard(h), a, -fb[k], b, -end)
            break
        openings.append(OpeningImmersion(pt.name, ang, fb_eq))
    immersed = [(o.immersion_deg, o.name) for o in openings if o.immersion_deg is not None]
    df_angle, df_name = min(immersed) if immersed else (None, None)

    gm_ref = eq_pos if eq_pos is not None else upright
    return LostBuoyancyResult(
        displacement_t=float(displacement_t), kg_fluid_m=kg, side=s,
        heel_deg=tuple(r[0] for r in tab), gz_m=tuple(r[1] for r in tab),
        positions=tuple(r[2] for r in tab), intact=intact, equilibrium=eq_pos,
        equilibrium_heel_deg=eq_heel, gm_m=gm_ref.gm_m(kg),
        sinkage_m=None if eq_pos is None else eq_pos.draft_mid_m - intact.draft_mid_m,
        openings=tuple(openings), downflooding_angle_deg=df_angle,
        downflooding_opening=df_name)


def evaluate_lost_buoyancy_case(
    name: str,
    result: LostBuoyancyResult,
    criteria: DamageCriteria,
    *,
    wind_heeling_arm_m: Optional[float] = None,
    limit_angle_deg: Optional[float] = None,
) -> tuple[DamageCaseResult, DamageGZAnalysis]:
    """Screen a lost-buoyancy result against cited survival criteria (46 CFR 174, MODU Code).

    The flooding moment is already inside the damaged GZ curve, so no flooding heeling arm is
    added; a wind heeling arm may be. ``limit_angle_deg`` defaults to the computed
    progressive-flooding angle; a smaller supplied value (e.g. a margin line) governs.
    """
    limit = result.downflooding_angle_deg
    if limit_angle_deg is not None:
        limit_angle_deg = float(limit_angle_deg)
        if not math.isfinite(limit_angle_deg):
            raise MeshContractError("limit_angle_deg must be finite")
        limit = limit_angle_deg if limit is None else min(limit, limit_angle_deg)
    if result.equilibrium_heel_deg is None:
        analysis = DamageGZAnalysis(None, None, None, None, None, None,
                                    bool(wind_heeling_arm_m))
    elif limit is not None and limit <= result.equilibrium_heel_deg and not wind_heeling_arm_m:
        # an opening already immersed at equilibrium: no range and no residual area
        eq = result.equilibrium_heel_deg
        analysis = DamageGZAnalysis(eq, eq, 0.0, 0.0, None, None, False)
    else:
        analysis = damage_gz_analysis(
            result.gz_curve, result.displacement_t, 0.0, wind_heeling_arm_m,
            limit_angle_deg=None if limit is None else max(limit, 1e-9),
            static_heel_deg=result.equilibrium_heel_deg)
    case = evaluate_damage_case(name, "lost_buoyancy", result.displacement_t, result.gm_m,
                                criteria, result.equilibrium_heel_deg,
                                limit_angle_deg=limit, analysis=analysis)
    return case, analysis


# -- added-weight cross-check ----------------------------------------------------------------


def flooded_compartment_at(comp: Compartment, normal: Sequence[float], offset_m: float, *,
                           x_ap: float, rho_t_m3: float = RHO_SEAWATER_T_M3,
                           ) -> Optional[FloodedCompartment]:
    """Floodwater of ``comp`` up to a waterplane as the screener's added-weight input.

    Volume below the plane, its centroid (VCG, LCG from the AP, TCG positive to port) and the
    floodwater free-surface moment ``rho mu I_T`` (t m) about the longitudinal axis through the
    centroid of its surface; ``free_communication`` is set. None when the compartment is dry.
    """
    cut = body_below(comp.body, normal, offset_m)
    if cut.volume_m3 <= 0.0:
        return None
    fsm = 0.0 if cut.waterplane is None else rho_t_m3 * comp.permeability * cut.waterplane.i_trans_m4
    c = np.asarray(cut.centroid)
    return FloodedCompartment(
        name=comp.name, volume_m3=cut.volume_m3, permeability=comp.permeability,
        vcg_m=float(c[2]), lcg_m=float(c[0] - x_ap), tcg_m=float(c[1]), fsm_t_m=fsm,
        free_communication=fsm > 0.0)


@dataclass(frozen=True)
class AddedWeightComparison:
    """The same damage by added weight and by lost buoyancy (upright, free trim).

    Added weight: displacement W' = W + floodwater, G moved to include the floodwater, the
    floodwater free surface as a virtual rise of G, intact hull waterplane. Lost buoyancy: W and
    G unchanged, compartment waterplanes removed. Both float on the same plane; the GMs differ
    and ``W GM_lb = W' GM_aw`` (equal righting moment) is the stated method difference.
    """

    lost_buoyancy: DamagedPosition
    added_weight: DamagedPosition
    floodwater: tuple[FloodedCompartment, ...]
    displacement_aw_t: float
    kg_aw_m: float
    fsc_aw_m: float
    gm_lost_buoyancy_m: float
    gm_added_weight_m: float
    iterations: int

    @property
    def righting_moment_lb_t_m(self) -> float:
        return self.lost_buoyancy.displacement_t * self.gm_lost_buoyancy_m

    @property
    def righting_moment_aw_t_m(self) -> float:
        return self.displacement_aw_t * self.gm_added_weight_m


def added_weight_equilibrium_from_geometry(
    hull,
    compartments: Sequence[Compartment],
    displacement_t: float,
    *,
    lcg_m: float,
    kg_fluid_m: float,
    x_ap: Optional[float] = None,
    lpp: Optional[float] = None,
    rho_t_m3: float = RHO_SEAWATER_T_M3,
    tol_m: float = 1e-10,
    max_iter: int = 200,
) -> AddedWeightComparison:
    """Upright damaged waterplane by the added-weight method, iterated to the final waterline.

    Floodwater fills each compartment to the current waterplane; the intact hull is re-floated
    with that weight added (free trim) until the waterplane moves less than ``tol_m``. Returned
    beside the lost-buoyancy solution of the same case.
    """
    body = _as_body(hull)
    comps = _check_comps(body, compartments)
    if not comps:
        raise MeshContractError("a damage case needs at least one compartment")
    rho = _check_rho(rho_t_m3)
    lo, hi = body.bounds
    xa = float(lo[0]) if x_ap is None else float(x_ap)
    length = float(hi[0] - lo[0]) if lpp is None else float(lpp)
    w, kg, lcg = float(displacement_t), float(kg_fluid_m), float(lcg_m)
    kw = dict(x_ap=xa, lpp=length, rho_t_m3=rho)
    lb = float_damaged(body, comps, w, 0.0, lcg_m=lcg, vcg_m=kg, **kw)

    pos = float_damaged(body, (), w, 0.0, lcg_m=lcg, vcg_m=kg, **kw)
    flood: list = []
    for it in range(1, max_iter + 1):
        flood = [fc for fc in (flooded_compartment_at(c, pos.plane_normal, pos.plane_offset_m,
                                                      x_ap=xa, rho_t_m3=rho) for c in comps)
                 if fc is not None]
        ww = [fc.floodwater_t(rho) for fc in flood]
        w2 = w + sum(ww)
        kg2 = (w * kg + sum(wi * fc.vcg_m for wi, fc in zip(ww, flood))) / w2
        lcg2 = (w * lcg + sum(wi * fc.lcg_m for wi, fc in zip(ww, flood))) / w2
        new = float_damaged(body, (), w2, 0.0, lcg_m=lcg2, vcg_m=kg2,
                            _start=(math.radians(pos.trim_angle_deg), pos.plane_offset_m), **kw)
        moved = abs(new.plane_offset_m - pos.plane_offset_m) + body.scale_diag * float(
            np.linalg.norm(new.plane_normal - pos.plane_normal))
        pos = new
        if moved <= tol_m:
            break
    else:
        raise MeshContractError(f"added-weight iteration did not converge in {max_iter} steps")
    # Free communication removes inertia about the waterplane's flotation
    # axis, including the parallel-axis terms and any shift of that axis.
    net = _net_cut(body, comps, pos.plane_normal, pos.plane_offset_m)
    fsc = rho * (pos.i_trans_m4 - net.i_trans) / w2
    gm_aw = pos.gm_m(kg2) - fsc
    return AddedWeightComparison(
        lost_buoyancy=lb, added_weight=pos, floodwater=tuple(flood), displacement_aw_t=w2,
        kg_aw_m=kg2, fsc_aw_m=fsc, gm_lost_buoyancy_m=lb.gm_m(kg), gm_added_weight_m=gm_aw,
        iterations=it)
