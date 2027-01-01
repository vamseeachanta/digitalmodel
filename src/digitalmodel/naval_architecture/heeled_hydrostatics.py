# ABOUTME: Heeled, free-trim hydrostatics of a closed triangle hull: equilibrium waterplane at
# ABOUTME: heel, KN cross curves and upright KM/MCT/TPC/LCF rows in the stability screener's shapes
"""
Heeled hydrostatics from hull geometry (issue #4925).

Feeds :mod:`digitalmodel.naval_architecture.vessel_stability_screening` from a hull mesh, so a
stability review no longer needs the hydrostatic table and the cross curves (KN) from a licensed
stability program:

* :func:`upright_hydrostatics` / :func:`hydrostatic_table` give the level-keel rows (draft,
  displacement, KM = KB + BM, LCB, LCF, MCT 1 cm, TPC) as screener :class:`HydroRow` objects.
* :func:`float_at` finds the equilibrium waterplane of the hull at one heel angle for a given
  displacement and LCG (free trim, or a fixed trim angle).
* :func:`cross_curves` sweeps heel x displacement and returns a :class:`KNTable` whose
  ``heel_deg`` / ``displacements_t`` / ``kn_m`` fields are the arguments of the screener's
  :func:`~digitalmodel.naval_architecture.vessel_stability_screening.kn_at_displacement`.

Geometry contract
-----------------
The hull is a :class:`~digitalmodel.naval_architecture.mesh_validation.TriMesh`: closed,
consistently outward-oriented, units and axes declared, baseline at z = 0 (keel point K on
z = 0, y = 0). An open, non-manifold or inverted mesh is refused when the ``TriMesh`` is built
and nothing here repairs it. Canonical frame: x forward, y to port, z up. The whole closed mesh
is treated as watertight buoyant volume: deck, superstructure and openings are whatever the
mesh says. Downflooding is not modelled; the screener caps areas at a supplied downflooding
angle.

Every cut is capped with a signed fan, re-checked closed, and its two independent volume
integrals must agree to 1e-9 (the checks of :mod:`mesh_clipping`); any failure raises
:class:`MeshContractError`. A target displacement at or above the enclosed volume of the mesh,
a non-converged equilibrium or a longitudinally unstable trim balance also raise. Nothing
extrapolates silently.

Conventions
-----------
* Heel ``phi`` is a rotation about the ship's x axis, **positive to starboard** (starboard side
  down). Trim angle ``theta`` is positive **by the head** (bow down) inside this module; the
  screener's "trim positive by the stern" values are given as ``trim_by_stern_m``.
* The waterplane in the hull frame is ``n . p = d`` with
  ``n = (-sin theta, sin phi cos theta, cos phi cos theta)``. With this parametrisation the
  earth-horizontal transverse direction is ``e_t = (0, -cos phi, sin phi)`` for every trim, so
  ``KN = (B - K) . e_t`` and ``GZ = KN - KG sin phi`` exactly as the screener's
  :func:`gz_from_kn` assumes (G on the centreline).
* Free trim: the waterplane is rotated in pitch until B lies in the vertical through G
  (``(B - G) . e_xh = 0``, ``e_xh`` the horizontal projection of the ship's x axis). G is at
  (LCG, 0, VCG). Free-trim KN depends on VCG only through ``sin theta``; VCG defaults to the
  keel (K), the usual pole of cross curves. With ``lcg_m=None`` the LCG at each displacement is
  the upright level-keel LCB, so the upright condition floats at level keel.
* Longitudinal positions at the public surface (LCB, LCF, LCG) are metres from the aft
  perpendicular, positive forward, as in the screener. ``x_ap`` is the hull-frame x of the
  aft perpendicular (default: aft end of the mesh) and ``lpp`` the length between
  perpendiculars (default: mesh length).
* MCT 1 cm = displacement x GM_L / (100 L_pp) with GM_L taken as BM_L (KG is not known to a
  hydrostatic table; the error is (KB - KG) / BM_L, typically under 1 %). TPC = rho A_WP / 100.
  Displacements are tonnes at density ``rho_t_m3`` (default 1.025 t/m3 seawater).

Validation (tests/naval_architecture/test_heeled_hydrostatics.py): closed-form box barge (KM,
wall-sided KN, an independent exact 2-D section past deck-edge immersion), the Wigley parabolic
hull (published coefficients and analytic KB, BM_T, BM_L), and the KCS workshop hull
(published displacement and LCB).
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Optional, Sequence

import numpy as np

from digitalmodel.common import validate

from .mesh_clipping import (_cap_area_vector, _check_physical_faces, _clip_keep_below,
                            _closure_check)
from .mesh_geometry import MeshContractError, _SNAP_REL, _tetra_moments
from .mesh_validation import TriMesh
from .vessel_stability_screening import (GZCurve, HydroRow, HydrostaticTable, gz_from_kn,
                                         kn_at_displacement)

__all__ = [
    "RHO_SEAWATER_T_M3", "Waterplane", "Section", "FloatingPosition", "KNTable",
    "section_at", "float_at", "cross_curves", "upright_hydrostatics", "hydrostatic_table",
]

RHO_SEAWATER_T_M3 = 1.025

_VOLUME_TOL_REL = 1e-11
_LEVER_TOL_REL = 1e-10
_MAX_VOLUME_ITER = 80
_MAX_TRIM_ITER = 60
_MAX_TRIM_STEP_RAD = 0.15
_MAX_HEEL_DEG = 90.0


# -- one cut ---------------------------------------------------------------------------------


@dataclass(frozen=True)
class Waterplane:
    """Waterplane integrals in plane axes (e_xh forward, e_v = n x e_xh, n up)."""

    area_m2: float
    centroid: np.ndarray          # F, hull frame
    i_long_m4: float              # second moment about the transverse axis through F
    i_trans_m4: float             # second moment about the longitudinal axis through F
    length_m: float               # extent along e_xh of the physical waterline
    breadth_m: float              # extent along e_v of the physical waterline


@dataclass(frozen=True)
class Section:
    """The submerged body below one plane ``n . p = d`` of the hull frame."""

    normal: np.ndarray
    offset_m: float
    volume_m3: float
    buoyancy_centre: Optional[np.ndarray]
    waterplane: Optional[Waterplane]
    state: str                    # "cut", "dry" or "submerged"


def _unit(v: np.ndarray) -> np.ndarray:
    return v / np.linalg.norm(v)


def _plane_normal(phi: float, theta: float) -> np.ndarray:
    return np.array([-math.sin(theta), math.sin(phi) * math.cos(theta),
                     math.cos(phi) * math.cos(theta)])


def _horizontal_x(normal: np.ndarray) -> np.ndarray:
    ex = np.array([1.0, 0.0, 0.0])
    return _unit(ex - (ex @ normal) * normal)


def _waterplane(verts: np.ndarray, boundary: np.ndarray, normal: np.ndarray) -> Waterplane:
    """Exact polygon integrals over the waterplane from the boundary loop(s) of the cut.

    The cap fan (c, b, a) for each boundary edge a->b has outward normal +n, so the fan
    triangles are signed counter-clockwise in (u, v) and concave or multi-loop waterplanes
    integrate exactly.
    """
    ex = _horizontal_x(normal)
    ev = np.cross(normal, ex)
    c, _ = _cap_area_vector(verts, boundary)
    a3 = verts[boundary[:, 0]] - c
    b3 = verts[boundary[:, 1]] - c
    ua, va = a3 @ ex, a3 @ ev
    ub, vb = b3 @ ex, b3 @ ev
    # triangle (0, b, a) in plane coordinates relative to the fan centre
    s = 0.5 * (ub * va - ua * vb)
    area = float(s.sum())
    if not area > 0.0:
        raise MeshContractError(f"waterplane area {area!r} m^2 is not positive "
                                "(inverted or self-intersecting waterline)")
    su = float((s * (ua + ub)).sum() / 3.0)
    sv = float((s * (va + vb)).sum() / 3.0)
    suu = float((s * (ua * ua + ub * ub + ua * ub)).sum() / 6.0)
    svv = float((s * (va * va + vb * vb + va * vb)).sum() / 6.0)
    uf, vf = su / area, sv / area
    wl = verts[np.unique(boundary)] - c
    return Waterplane(
        area_m2=area,
        centroid=c + uf * ex + vf * ev,
        i_long_m4=suu - area * uf * uf,
        i_trans_m4=svv - area * vf * vf,
        length_m=float(np.ptp(wl @ ex)),
        breadth_m=float(np.ptp(wl @ ev)),
    )


def _total_volume(mesh: TriMesh) -> tuple[float, np.ndarray]:
    vol, centroid = _tetra_moments(mesh.vertices, mesh.faces, None)
    return vol, centroid


def _used_vertices(mesh: TriMesh) -> np.ndarray:
    return mesh.vertices[np.unique(mesh.faces)]


def section_at(mesh: TriMesh, normal: Sequence[float], offset_m: float) -> Section:
    """Submerged body of ``mesh`` below the plane ``normal . p = offset_m`` (normal unit, up).

    Returns state ``"dry"`` (nothing below) or ``"submerged"`` (the plane does not cut the
    hull; only closed components are below) without integrals for the waterplane; raises
    :class:`MeshContractError` if the capped cut fails the closure or volume checks.
    """
    if not isinstance(mesh, TriMesh):
        raise MeshContractError("heeled hydrostatics needs a validated TriMesh")
    n = np.asarray(normal, float)
    if n.shape != (3,) or not np.all(np.isfinite(n)) or abs(np.linalg.norm(n) - 1.0) > 1e-12:
        raise MeshContractError("plane normal must be a finite unit 3-vector")
    d = float(offset_m)
    if not math.isfinite(d):
        raise MeshContractError("plane offset must be finite")
    eps = _SNAP_REL * mesh.scale_diag
    verts, faces, art, boundary, _ = _clip_keep_below(
        mesh.vertices, mesh.faces, np.zeros(mesh.faces.shape[0], bool), n, d, eps)
    if faces.shape[0] == 0:
        return Section(n, d, 0.0, None, None, "dry")
    if boundary.shape[0] == 0:
        vol, centroid = _tetra_moments(verts, faces, None)
        return Section(n, d, vol, centroid, None, "submerged")
    _check_physical_faces(verts, faces, art)
    wp = _waterplane(verts, boundary, n)
    c, _ = _cap_area_vector(verts, boundary)
    ci = verts.shape[0]
    verts = np.vstack([verts, c])
    cap = np.column_stack([np.full(boundary.shape[0], ci), boundary[:, 1], boundary[:, 0]])
    faces = np.vstack([faces, cap])
    _closure_check(verts, faces)
    vol, centroid = _tetra_moments(verts, faces, None)
    if not vol > 0.0:
        raise MeshContractError(f"submerged volume {vol!r} m^3 is not positive")
    return Section(n, d, float(vol), centroid, wp, "cut")


# -- equilibrium -----------------------------------------------------------------------------


def _solve_offset(mesh: TriMesh, normal: np.ndarray, target: float,
                  guess: Optional[float]) -> Section:
    """Plane offset giving ``target`` volume at a fixed normal: safeguarded Newton.

    V(d) is non-decreasing with dV/dd = A_WP, so the bracket [min n.p, max n.p] always holds
    the root; a Newton step leaving the bracket is replaced by bisection.
    """
    heights = _used_vertices(mesh) @ normal
    lo, hi = float(heights.min()), float(heights.max())
    d = 0.5 * (lo + hi) if guess is None or not lo < guess < hi else float(guess)
    tol = _VOLUME_TOL_REL * target
    for _ in range(_MAX_VOLUME_ITER):
        sec = section_at(mesh, normal, d)
        f = sec.volume_m3 - target
        if sec.state == "cut" and abs(f) <= tol:
            return sec
        if f < 0.0:
            lo = d
        else:
            hi = d
        step_ok = False
        if sec.state == "cut" and sec.waterplane.area_m2 > 0.0:
            d_new = d - f / sec.waterplane.area_m2
            step_ok = lo < d_new < hi
        d = d_new if step_ok else 0.5 * (lo + hi)
        if hi - lo <= 1e-15 * mesh.scale_diag:
            break
    raise MeshContractError(
        f"waterplane for volume {target!r} m^3 did not converge "
        f"(normal {normal.tolist()}, last offset {d!r} m)")


def _kg(name: str, value: float) -> float:
    try:
        return validate.finite(name, value)
    except TypeError as exc:
        raise MeshContractError(str(exc)) from exc


@dataclass(frozen=True)
class FloatingPosition:
    """Equilibrium of the hull at one heel for a given displacement and centre of gravity.

    Positions are hull-frame metres except ``lcb_m`` (from the aft perpendicular).
    ``kn_m`` is the righting lever about the keel point K; ``gz_m(kg)`` = KN - KG sin(heel).
    """

    heel_deg: float
    trim_angle_deg: float          # positive by the head
    trim_by_stern_m: float         # screener convention: (T_aft - T_fwd) over L_pp
    displacement_t: float
    volume_m3: float
    plane_normal: np.ndarray
    plane_offset_m: float
    buoyancy_centre: np.ndarray
    lcb_m: float
    kn_m: float
    waterplane: Waterplane
    draft_at_midship_m: float      # vertical immersion of the keel line at x_ap + L_pp / 2
    mesh_digest: str

    def gz_m(self, kg_m: float) -> float:
        kg_m = _kg("kg_m", kg_m)
        return self.kn_m - kg_m * math.sin(math.radians(self.heel_deg))


def _check_heel(heel_deg: float) -> float:
    h = float(heel_deg)
    if not math.isfinite(h) or abs(h) > _MAX_HEEL_DEG:
        raise MeshContractError(f"heel {heel_deg!r} deg must be finite and within +/-90 deg")
    return h


def _longitudinal_frame(mesh: TriMesh, x_ap, lpp):
    lo, hi = mesh.bounds
    xa = float(lo[0]) if x_ap is None else float(x_ap)
    length = float(hi[0] - lo[0]) if lpp is None else float(lpp)
    if not (math.isfinite(xa) and math.isfinite(length)) or length <= 0.0:
        raise MeshContractError("x_ap must be finite and lpp positive")
    return xa, length


def _check_rho(rho: float) -> float:
    rho = float(rho)
    if not math.isfinite(rho) or rho <= 0.0:
        raise MeshContractError("water density must be finite and positive")
    return rho


def float_at(
    mesh: TriMesh,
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
    _start: Optional[tuple[float, float]] = None,
) -> FloatingPosition:
    """Equilibrium waterplane at ``heel_deg`` for ``displacement_t`` with G at (LCG, 0, VCG).

    ``lcg_m`` is from the aft perpendicular, positive forward; ``vcg_m`` above the keel.
    With ``free_trim`` the trim angle is solved so that B and G share a vertical; otherwise it
    is held at ``trim_angle_deg`` (positive by the head) and only the volume is matched.
    """
    if not isinstance(free_trim, bool):
        raise MeshContractError("free_trim must be boolean")
    phi = math.radians(_check_heel(heel_deg))
    rho = _check_rho(rho_t_m3)
    xa, length = _longitudinal_frame(mesh, x_ap, lpp)
    disp = float(displacement_t)
    if not math.isfinite(disp) or disp <= 0.0:
        raise MeshContractError("displacement must be finite and positive")
    target = disp / rho
    v_total, _ = _total_volume(mesh)
    if target >= v_total * (1.0 - 1e-9):
        raise MeshContractError(
            f"displacement {disp!r} t needs {target!r} m^3, at or above the enclosed volume "
            f"{v_total!r} m^3 of the mesh")
    if not (math.isfinite(lcg_m) and math.isfinite(vcg_m)):
        raise MeshContractError("LCG and VCG must be finite")
    g = np.array([xa + float(lcg_m), 0.0, float(vcg_m)])
    theta = math.radians(float(trim_angle_deg)) if _start is None else _start[0]
    if not math.isfinite(theta) or abs(theta) >= 0.5 * math.pi:
        raise MeshContractError("trim angle must be finite and within +/-90 deg")
    guess = None if _start is None else _start[1]
    lever_tol = _LEVER_TOL_REL * mesh.scale_diag

    for _ in range(_MAX_TRIM_ITER):
        n = _plane_normal(phi, theta)
        sec = _solve_offset(mesh, n, target, guess)
        if not free_trim:
            break
        exh = _horizontal_x(n)
        lever = float((sec.buoyancy_centre - g) @ exh)
        # d(lever)/d(theta) at constant volume = I_L,F / V + n.(B - G)  (BM_L - BG along n)
        slope = sec.waterplane.i_long_m4 / sec.volume_m3 + float(n @ (sec.buoyancy_centre - g))
        if not slope > 0.0:
            raise MeshContractError(
                f"no stable free-trim equilibrium at heel {heel_deg!r} deg: "
                f"d(lever)/d(trim) = {slope!r} m")
        if abs(lever) <= lever_tol:
            break
        step = max(-_MAX_TRIM_STEP_RAD, min(_MAX_TRIM_STEP_RAD, -lever / slope))
        theta += step
        if abs(theta) >= 0.5 * math.pi:
            raise MeshContractError(f"free-trim solution left +/-90 deg at heel {heel_deg!r}")
        # rotating about F keeps the volume to first order: warm start through F
        guess = float(_plane_normal(phi, theta) @ sec.waterplane.centroid)
    else:
        raise MeshContractError(
            f"free-trim equilibrium did not converge at heel {heel_deg!r} deg "
            f"(lever {lever!r} m)")

    b = sec.buoyancy_centre
    et = np.array([0.0, -math.cos(phi), math.sin(phi)])
    x_mid = xa + 0.5 * length
    # keel line point (x_mid, 0, z) on the plane: n_x x + n_z z = d
    draft_mid = (sec.offset_m - n[0] * x_mid) / n[2] if abs(n[2]) > 1e-12 else math.inf
    return FloatingPosition(
        heel_deg=math.degrees(phi),
        trim_angle_deg=math.degrees(theta),
        trim_by_stern_m=float(length * n[0] / n[2]) if abs(n[2]) > 1e-12 else math.inf,
        displacement_t=disp,
        volume_m3=sec.volume_m3,
        plane_normal=n,
        plane_offset_m=sec.offset_m,
        buoyancy_centre=b,
        lcb_m=float(b[0] - xa),
        kn_m=float(b @ et),
        waterplane=sec.waterplane,
        draft_at_midship_m=float(draft_mid),
        mesh_digest=mesh.source_digest,
    )


# -- upright table ---------------------------------------------------------------------------


def upright_hydrostatics(
    mesh: TriMesh,
    drafts_m: Sequence[float],
    *,
    x_ap: Optional[float] = None,
    lpp: Optional[float] = None,
    rho_t_m3: float = RHO_SEAWATER_T_M3,
) -> tuple[HydroRow, ...]:
    """Level-keel hydrostatic rows at each draft (above the keel), screener ``HydroRow`` shape.

    KM = KB + I_T / V; LCB, LCF from the aft perpendicular; MCT 1 cm = W BM_L / (100 L_pp);
    TPC = rho A_WP / 100.
    """
    rho = _check_rho(rho_t_m3)
    xa, length = _longitudinal_frame(mesh, x_ap, lpp)
    n = np.array([0.0, 0.0, 1.0])
    rows = []
    for t in drafts_m:
        t = float(t)
        if not math.isfinite(t) or t <= 0.0:
            raise MeshContractError(f"draft {t!r} m must be finite and above the keel")
        sec = section_at(mesh, n, t)
        if sec.state != "cut":
            raise MeshContractError(f"draft {t!r} m does not cut the hull ({sec.state})")
        wp = sec.waterplane
        vol = sec.volume_m3
        disp = rho * vol
        rows.append(HydroRow(
            draft_m=t,
            displacement_t=disp,
            km_m=float(sec.buoyancy_centre[2] + wp.i_trans_m4 / vol),
            lcb_m=float(sec.buoyancy_centre[0] - xa),
            lcf_m=float(wp.centroid[0] - xa),
            mct_t_m_per_cm=disp * (wp.i_long_m4 / vol) / (100.0 * length),
            tpc_t_per_cm=rho * wp.area_m2 / 100.0,
        ))
    return tuple(rows)


def hydrostatic_table(mesh: TriMesh, drafts_m: Sequence[float], **kwargs) -> HydrostaticTable:
    """:func:`upright_hydrostatics` wrapped as the screener's :class:`HydrostaticTable`."""
    return HydrostaticTable(rows=upright_hydrostatics(mesh, drafts_m, **kwargs))


# -- cross curves ----------------------------------------------------------------------------


@dataclass(frozen=True)
class KNTable:
    """Cross curves: ``kn_m[i][j]`` at ``displacements_t[i]`` and ``heel_deg[j]``.

    The three lists are the screener's KN-grid arguments; ``positions`` keeps every solved
    equilibrium for audit (trim, waterplane, LCB at each point).
    """

    heel_deg: tuple[float, ...]
    displacements_t: tuple[float, ...]
    kn_m: tuple[tuple[float, ...], ...]
    lcg_m: tuple[float, ...]
    vcg_m: float
    free_trim: bool
    rho_t_m3: float
    mesh_digest: str
    positions: tuple[tuple[FloatingPosition, ...], ...]

    def kn_at(self, displacement_t: float) -> list[float]:
        return kn_at_displacement(list(self.heel_deg), list(self.displacements_t),
                                  [list(r) for r in self.kn_m], displacement_t)

    def gz_curve(self, displacement_t: float, kg_fluid_m: float) -> GZCurve:
        kg_fluid_m = _kg("kg_fluid_m", kg_fluid_m)
        return gz_from_kn(list(self.heel_deg), self.kn_at(displacement_t), kg_fluid_m)

    def to_dict(self) -> dict:
        """Plain export (e.g. for an external cross-check run)."""
        return {
            "heel_deg": list(self.heel_deg),
            "displacements_t": list(self.displacements_t),
            "kn_m": [list(r) for r in self.kn_m],
            "trim_by_stern_m": [[p.trim_by_stern_m for p in r] for r in self.positions],
            "lcg_m": list(self.lcg_m), "vcg_m": self.vcg_m, "free_trim": self.free_trim,
            "rho_t_m3": self.rho_t_m3, "mesh_digest": self.mesh_digest,
            "convention": "heel positive to starboard; KN about keel point K; "
                          "LCG from aft perpendicular",
        }


def cross_curves(
    mesh: TriMesh,
    displacements_t: Sequence[float],
    heel_deg: Sequence[float],
    *,
    lcg_m: Optional[float | Sequence[float]] = None,
    vcg_m: float = 0.0,
    free_trim: bool = True,
    x_ap: Optional[float] = None,
    lpp: Optional[float] = None,
    rho_t_m3: float = RHO_SEAWATER_T_M3,
) -> KNTable:
    """KN over heel x displacement.

    ``lcg_m`` (from the aft perpendicular) is one value, one per displacement, or ``None`` for
    the level-keel upright LCB at each displacement. Each heel sweep is continued from the
    previous angle's solution.
    """
    rho = _check_rho(rho_t_m3)
    xa, length = _longitudinal_frame(mesh, x_ap, lpp)
    disps = [float(d) for d in displacements_t]
    heels = [_check_heel(h) for h in heel_deg]
    if not disps or not heels:
        raise MeshContractError("cross curves need at least one displacement and one heel")
    if any(b <= a for a, b in zip(disps, disps[1:])):
        raise MeshContractError("displacements must be strictly increasing")
    if any(b <= a for a, b in zip(heels, heels[1:])):
        raise MeshContractError("heel angles must be strictly increasing")
    if lcg_m is None:
        lcgs = [_level_keel_lcb(mesh, d / rho, xa) for d in disps]
    elif isinstance(lcg_m, (int, float)):
        lcgs = [float(lcg_m)] * len(disps)
    else:
        lcgs = [float(v) for v in lcg_m]
        if len(lcgs) != len(disps):
            raise MeshContractError("lcg_m needs one value per displacement")

    grid, positions = [], []
    for disp, lcg in zip(disps, lcgs):
        solved: list = [None] * len(heels)
        start = None
        for i in sorted(range(len(heels)), key=lambda k: abs(heels[k])):
            p = float_at(mesh, disp, heels[i], lcg_m=lcg, vcg_m=vcg_m, free_trim=free_trim,
                         x_ap=xa, lpp=length, rho_t_m3=rho, _start=start)
            start = (math.radians(p.trim_angle_deg), p.plane_offset_m)
            solved[i] = p
        ordered = tuple(solved)
        grid.append(tuple(p.kn_m for p in ordered))
        positions.append(ordered)
    return KNTable(tuple(heels), tuple(disps), tuple(grid), tuple(lcgs), float(vcg_m),
                   free_trim, rho, mesh.source_digest, tuple(positions))


def _level_keel_lcb(mesh: TriMesh, volume: float, xa: float) -> float:
    v_total, _ = _total_volume(mesh)
    if volume >= v_total * (1.0 - 1e-9):
        raise MeshContractError(
            f"volume {volume!r} m^3 is at or above the enclosed volume {v_total!r} m^3")
    sec = _solve_offset(mesh, np.array([0.0, 0.0, 1.0]), volume, None)
    return float(sec.buoyancy_centre[0] - xa)
