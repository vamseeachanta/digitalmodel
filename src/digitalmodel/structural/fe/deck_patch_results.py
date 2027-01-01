"""Solved CalculiX checks for the stiffened deck patch (#6788).

Reads the ASCII FRD written by ``ccx`` for a ``deck_patch`` deck and compares
two results with their criteria:

- Pedestal far field: axial membrane stress at one height, fitted as
  ``a + b cos(theta) + c sin(theta)`` on the inner and outer faces, against
  ``P/A + M y / I`` of a thin ring, A = 2 pi r t, I = pi r^3 t. The section
  moment adds the top shear times the lever arm to the top moment.
- Stiffener web bottom edge: sigma_xx at one (x, web plane), the mean of the
  two web faces, for the mesh-ladder change.
- Plate faces: one stress component at one (x, y) on the top and bottom
  faces, split into membrane and bending parts. For the test deck (two bays,
  one stiffener at y = 500 mm, free edges y = 0 and 1000 mm) the bottom-face
  sigma_yy at the centre of the outer bay (x = 500, y = 250 mm, between the
  free edge and the stiffener) changes by more than 2 % from per_bay 4 to 8,
  and by 2 % or less from 8 to 16, so that point needs the ladder extended to
  16. A bay bounded by two stiffeners is not covered by this check.

The FRD stresses are read at the shell's expanded 3D nodes (the deck's
default ``*NODE FILE`` / ``*EL FILE`` output). Faces lie at mid-surface
+- t/2 along the shell normal, which need not be radial. The mean of the
two faces is the membrane value. Rows written with
``OUTPUT=2D`` are not used here: on CalculiX 2.23 their circumferential mean
for the pedestal differed from P/A, so they are not taken as membrane stress.
"""

from __future__ import annotations

import math
import shutil
import subprocess
from pathlib import Path

import numpy as np

from digitalmodel.common import validate

from .deck_patch import DeckPatch, build_mesh, write_calculix

_TOL = 1e-2   # mm; FRD prints coordinates to 6 significant digits


def _record(line: str, count: int) -> tuple[int, list[float]]:
    if len(line) < 13 + 12 * count:
        raise ValueError("Truncated FRD record")
    return int(line[3:13]), [float(line[13 + 12 * j:25 + 12 * j]) for j in range(count)]


def read_frd_stress(path) -> tuple[np.ndarray, np.ndarray]:
    """Node coordinates (n, 3) mm and stresses (n, 6) MPa of the last STRESS block.

    Accept a path to an ASCII deck-patch FRD with finite coordinates and
    six finite stresses per node. The last STRESS block must cover the
    full coordinate inventory declared by the 2C header. Rows are returned
    in increasing node id.
    """
    nodes, stress, block, closed = {}, None, None, True
    declared = None
    for line in Path(path).read_text(encoding="utf-8").splitlines():
        if line.startswith("    2C"):
            fields = line.split()
            if declared is not None or len(fields) < 2 or not fields[1].isdecimal():
                raise ValueError("invalid FRD coordinate count")
            declared = int(fields[1])
            block = "nodes"
        elif line.startswith(" -4"):
            block = line.split()[1]
            if block == "STRESS":
                stress, closed = {}, False
        elif line.startswith(" -3"):
            if block == "STRESS":
                closed = True
            block = None
        elif line.startswith(" -1") and block == "nodes":
            n, xyz = _record(line, 3)
            if n in nodes:
                raise ValueError("duplicate FRD coordinate node")
            nodes[n] = xyz
        elif line.startswith(" -1") and block == "STRESS":
            n, s = _record(line, 6)
            stress[n] = s
    if not stress:
        raise ValueError("FRD holds no STRESS block")
    if not closed:
        raise ValueError("FRD STRESS block is not terminated (truncated file)")
    if len(nodes) != declared:
        raise ValueError(f"FRD coordinate count mismatch: expected {declared}, got {len(nodes)}")
    if any(n not in nodes for n in stress):
        raise ValueError("FRD stress node without coordinates")
    # Dropping unstressed coordinates can leave a symmetric ring without
    # its peak pair. Check the IDs while the full inventory is available.
    if len(stress) != len(nodes):
        raise ValueError(f"incomplete FRD STRESS coverage: {len(nodes) - len(stress)} "
                         "coordinate nodes lack stresses")
    ids = sorted(nodes)
    xyz = validate.finite_values("xyz", np.array([nodes[n] for n in ids]))
    values = validate.finite_values("stress", np.array([stress[n] for n in ids]))
    return xyz, values


def solve_calculix(patch: DeckPatch, per_bay: int, work_dir, job: str = "deck") -> tuple:
    """Write the deck, run ``ccx`` and return ``read_frd_stress`` of its FRD."""
    if patch.buckling_modes:
        raise ValueError("static stress comparison cannot use a deck with buckling modes")
    ccx = shutil.which("ccx")
    if ccx is None:
        raise RuntimeError("CalculiX (ccx) not found in PATH")
    work_dir = Path(work_dir)
    work_dir.mkdir(parents=True, exist_ok=True)
    write_calculix(patch, build_mesh(patch, per_bay), work_dir / f"{job}.inp")
    run = subprocess.run([str(Path(ccx).absolute()), "-i", job], cwd=work_dir,
                         capture_output=True, text=True, timeout=600,
                         env={"OMP_NUM_THREADS": "1"})
    if run.returncode != 0 or "*ERROR" in run.stdout:
        raise RuntimeError(f"ccx failed with exit status {run.returncode}")
    return read_frd_stress(work_dir / f"{job}.frd")


def _pedestal(patch: DeckPatch):
    if not isinstance(patch, DeckPatch) or patch.pedestal is None:
        raise ValueError("needs a DeckPatch with a pedestal")
    return patch.pedestal


def beam_section_stress(patch: DeckPatch, z: float) -> dict:
    """Thin-ring P/A + M y / I terms (MPa) at height z (mm) above the plate."""
    cx, cy, r, h, t = _pedestal(patch)
    if not (math.isfinite(z) and 0.0 < z < h):
        raise ValueError("z must lie inside the pedestal height")
    fx, fy, fz, mx, my, _ = patch.pedestal_load
    d = h - z                                   # top centre above the section
    area, inertia = 2 * math.pi * r * t, math.pi * r ** 3 * t
    mx_s, my_s = mx - d * fy, my + d * fx       # section moments, N*mm
    return {"axial_mpa": fz / area, "cos_mpa": -my_s * r / inertia,
            "sin_mpa": mx_s * r / inertia, "area_mm2": area, "inertia_mm4": inertia,
            "mx_nmm": mx_s, "my_nmm": my_s}


def pedestal_far_field(patch: DeckPatch, xyz, stress, z: float, *, per_bay=...) -> dict:
    """FE membrane sigma_zz at height z against ``beam_section_stress``.

    Accept a DeckPatch with a pedestal, finite real z strictly inside its
    height (mm), and complete, aligned finite real arrays of coordinates
    (n, 3) in mm and stresses (n, 6) in MPa. For FRD input, use
    ``read_frd_stress`` to check coverage before discarding node IDs.

    Each face is fitted with a + b cos + c sin; the face coefficients are
    averaged (the face values scale with radius, so the mean is mid-surface).
    Relative differences: axial |a - P/A| / |P/A|; bending |(b, c) - beam| /
    |beam| (None when that beam term is zero: pure bending or pure axial); peak |max|sigma| FE - beam| / beam, all over the fitted terms.
    A zero beam peak leaves all peak-normalised measures undefined (None).
    Each node requires exactly one opposite-face match within 1 degree.
    The face midpoint must lie on the projected square grid of build_mesh.
    At a corner level the mid-wall nodes independently give the expected
    number of pairs. At vertical midsides the top ring gives that count.
    Supply the positive whole-number ``per_bay`` used by
    ``build_mesh`` for an independent check of the section height and count
    on isolated face data. Without it, a face-only section may also use
    uniform angles and cannot distinguish a complete coarser mesh from a
    finer one decimated to the same stations.

    Face stresses are averaged at their mean angle. ``node_peak_rel_diff``
    compares their largest magnitude with the beam peak and ``max_node_dev_rel`` is the largest
    |node - beam(theta)| over the beam peak. The fit hides higher harmonics;
    the node values do not. ``node_dev_harmonics_rel`` splits node - beam
    into cos/sin k theta amplitudes, k = 0 .. 4, over the beam peak, and
    ``node_dev_residual_rel`` is the largest part left after them (None with
    fewer than 10 node pairs). For the test deck at per_bay 8 the k = 2 term
    carries most of the deviation. It falls as the base plate stiffens
    (5.89 % at plate_t 10 mm, 0.41 % at 80 mm), so base-plate flexibility is
    its main source on this deck.
    """
    cx, cy, r, h, t = _pedestal(patch)
    z = validate.finite("z", z)
    if per_bay is not ...:
        per_bay = validate.positive("per_bay", per_bay)
        if not per_bay.is_integer():
            raise ValueError("per_bay must be a positive integer")
    beam = beam_section_stress(patch, z)
    xyz = validate.finite_values("xyz", xyz)
    stress = validate.finite_values("stress", stress)
    if xyz.ndim != 2 or xyz.shape[1] != 3 or not len(xyz):
        raise ValueError("xyz must be a nonempty (n, 3) array")
    if stress.ndim != 2 or stress.shape[1] != 6:
        raise ValueError("stress must be an (n, 6) array")
    if len(stress) != len(xyz):
        raise ValueError("xyz and stress need the same number of rows")
    xy = xyz[:, :2] - (cx, cy)
    rho = np.linalg.norm(xy, axis=1)
    # FRD rounds each coordinate to six significant digits.
    rounding = 0.5 * 10.0 ** (np.floor(np.log10(np.maximum(abs(xyz), 1.0))) - 5)
    tol = _TOL + np.hypot(rounding[:, 0], rounding[:, 1])
    level = np.abs(xyz[:, 2] - z) < _TOL + rounding[:, 2]
    if np.any(level & (tol >= t / 2)):
        raise ValueError("ambiguous pedestal face coverage at FRD precision")

    # Account for every row at this height. The expanded solid has a
    # through-thickness node at each corner, but none at edge midsides.
    # Filtering by r +/- t/2 first can discard both faces of a tilted normal.
    inner = np.flatnonzero(level & (rho < r - tol))
    outer = np.flatnonzero(level & (rho > r + tol))
    if not len(inner) and not len(outer):
        raise ValueError(f"no pedestal nodes at z = {z}")
    if (len(inner) < 3 or len(inner) != len(outer)
            or np.any(level & (abs(rho - r) > t / 2 + tol))):
        raise ValueError(f"incomplete pedestal face coverage at z = {z}")
    theta = np.arctan2(xy[:, 1], xy[:, 0])
    gap = np.abs(np.angle(np.exp(1j * (theta[inner, None] - theta[outer]))))
    matches = gap < math.radians(1.0)
    if not (np.all(matches.sum(axis=0) == 1) and np.all(matches.sum(axis=1) == 1)):
        raise ValueError(f"incomplete or ambiguous pedestal face coverage at z = {z}")
    outer = outer[matches.argmax(axis=1)]

    # +/- t/2 along any unit normal cancels at the Cartesian midpoint.
    # The distance between the faces must still be the wall thickness.
    mid = (xy[inner] + xy[outer]) / 2
    error = tol[inner] + tol[outer]
    span = np.linalg.norm(xy[outer] - xy[inner], axis=1)
    if np.any(abs(span - t) > error):
        raise ValueError(f"invalid pedestal face coverage at z = {z}")

    n = len(inner)
    midwall = abs(rho - r) <= tol
    corners = np.count_nonzero(level & midwall)
    top = np.abs(xyz[:, 2] - h) < _TOL + rounding[:, 2]
    top_corners = np.count_nonzero(top & midwall)
    if (n % 4 or (corners and n != 2 * corners)
            or (top_corners and n != top_corners * (2 if corners else 1))):
        raise ValueError(f"incomplete pedestal ring coverage at z = {z}")
    if per_bay is not ...:
        # Same element spans and ceil convention as build_mesh.half_steps.
        # A vertical midside level contains only the circumferential corners.
        size = patch.bay_spacing / per_bay
        along = max(1, math.ceil(2 * (r / 1.2) / size - 1e-9))
        up = max(1, math.ceil(h / size - 1e-9))
        k = round(z / h * (2 * up))
        expected_count = 4 * along * (1 if k % 2 else 2)
        if n != expected_count or not 0 < k < 2 * up or abs(z - h * k / (2 * up)) >= _TOL:
            raise ValueError(f"incomplete pedestal mesh coverage at z = {z}")

    # build_mesh projects equal steps along each side of a square onto
    # the circle. Match one midpoint to each expected station, including
    # the wrap at -pi. Quarter-turn symmetry alone misses repeated holes.
    side = n // 4
    i = np.arange(n)
    grid = np.arctan(2 * (i % side) / side - 1) + (i // side) * math.pi / 2
    angle = np.arctan2(mid[:, 1], mid[:, 0])
    # Cut the sorted circle halfway between the last and first stations.
    start = (grid[-1] - 2 * math.pi + grid[0]) / 2
    order = np.argsort((angle - start) % (2 * math.pi))
    expected = r * np.column_stack((np.cos(grid), np.sin(grid)))
    if np.any(np.linalg.norm(mid[order] - expected, axis=1) > error[order] / 2):
        # Uniformly spaced face-only rings are also used for analytical fields.
        uniform = angle[order[0]] + i * (2 * math.pi / n)
        expected = r * np.column_stack((np.cos(uniform), np.sin(uniform)))
        if per_bay is not ... or corners or top_corners or np.any(
                np.linalg.norm(mid[order] - expected, axis=1) > (error[order] + error[order[0]]) / 2):
            raise ValueError(f"incomplete pedestal ring coverage at z = {z}")

    coefs, residual = [], 0.0
    for sel in (inner, outer):
        th = theta[sel]
        basis = np.c_[np.ones_like(th), np.cos(th), np.sin(th)]
        c, *_ = np.linalg.lstsq(basis, stress[sel, 2], rcond=None)
        coefs.append(c)
        residual = max(residual, float(np.max(np.abs(basis @ c - stress[sel, 2]))))
    th_m = np.angle(np.exp(1j * theta[inner]) + np.exp(1j * theta[outer]))
    s_m = (stress[inner, 2] + stress[outer, 2]) / 2
    beam_m = beam["axial_mpa"] + beam["cos_mpa"] * np.cos(th_m) + beam["sin_mpa"] * np.sin(th_m)
    harmonics, harm_residual = _deviation_harmonics(th_m, s_m - beam_m)
    a, b, c = np.mean(coefs, axis=0)
    bend_fe, bend_beam = math.hypot(b, c), math.hypot(beam["cos_mpa"], beam["sin_mpa"])
    peak_fe, peak_beam = abs(a) + bend_fe, abs(beam["axial_mpa"]) + bend_beam
    return {"z_mm": float(z), "n_nodes": 2 * n,
            "fe_axial_mpa": float(a), "fe_cos_mpa": float(b), "fe_sin_mpa": float(c),
            "beam_axial_mpa": beam["axial_mpa"], "beam_cos_mpa": beam["cos_mpa"],
            "beam_sin_mpa": beam["sin_mpa"],
            "axial_rel_diff": _rel(a - beam["axial_mpa"], beam["axial_mpa"]),
            "bending_rel_diff": _rel(math.hypot(b - beam["cos_mpa"], c - beam["sin_mpa"]), bend_beam),
            "fe_peak_mpa": peak_fe, "beam_peak_mpa": peak_beam,
            "peak_rel_diff": _rel(peak_fe - peak_beam, peak_beam),
            "max_fit_residual_mpa": residual, "n_node_pairs": n,
            "fe_node_peak_mpa": float(np.max(np.abs(s_m))),
            "node_peak_rel_diff": _rel(float(np.max(np.abs(s_m))) - peak_beam, peak_beam),
            "max_node_dev_rel": _rel(float(np.max(np.abs(s_m - beam_m))), peak_beam),
            "node_dev_harmonics_rel": None if harmonics is None or peak_beam == 0
            else tuple(v / peak_beam for v in harmonics),
            "node_dev_residual_rel": None if harm_residual is None
            else _rel(harm_residual, peak_beam)}


_N_HARMONICS = 4


def _deviation_harmonics(theta, deviation):
    """Least-squares amplitudes (MPa) of cos/sin k theta, k = 0 .. 4, and the largest residual.

    The node angles need not be uniform. Fewer than 2 * 4 + 2 pairs: (None, None).
    """
    if len(theta) < 2 * _N_HARMONICS + 2:
        return None, None
    cols = [np.ones_like(theta)]
    for k in range(1, _N_HARMONICS + 1):
        cols += [np.cos(k * theta), np.sin(k * theta)]
    basis = np.column_stack(cols)
    coef, *_ = np.linalg.lstsq(basis, deviation, rcond=None)
    amps = [abs(float(coef[0]))] + [math.hypot(coef[2 * k - 1], coef[2 * k])
                                    for k in range(1, _N_HARMONICS + 1)]
    return amps, float(np.max(np.abs(basis @ coef - deviation)))


def _rel(diff: float, ref: float):
    """|diff| / |ref|; None when the reference term is zero (no relative measure)."""
    return None if ref == 0 else abs(diff) / abs(ref)


def web_bottom_stress(patch: DeckPatch, xyz, stress, x: float, y: float) -> float:
    """Mean sigma_xx (MPa) of the two web faces at the stiffener bottom edge."""
    if not isinstance(patch, DeckPatch):
        raise ValueError("needs a DeckPatch")
    xyz, stress = np.asarray(xyz, float), np.asarray(stress, float)
    sel = ((np.abs(xyz[:, 0] - x) < _TOL) & (np.abs(xyz[:, 2] + patch.web_h) < _TOL)
           & (np.abs(np.abs(xyz[:, 1] - y) - patch.web_t / 2) < _TOL))
    if sel.sum() != 2:
        raise ValueError(f"expected the two web-face nodes at x = {x}, y = {y}")
    return float(np.mean(stress[sel, 0]))


_PLATE_COMPONENTS = {"sxx": 0, "syy": 1, "sxy": 3}


def plate_face_stress(patch: DeckPatch, xyz, stress, x: float, y: float,
                      component: str = "syy") -> dict:
    """Plate stress (MPa) at one (x, y) on the top and bottom faces, z = +- t/2.

    Returns both faces, the membrane part (their mean) and the bending part
    (half of top minus bottom). ``component`` is one of sxx, syy or sxy.

    Accepted inputs: ``patch`` a DeckPatch; ``xyz`` an (n, 3) array of finite
    reals (mm) and ``stress`` an (n, 6) array of finite reals (MPa), n >= 1,
    one row per node (``validate.finite_values``); ``x`` and ``y`` finite real
    scalars, mm (``validate.finite``). Booleans, masked entries, NaN, None,
    time, complex and text values are refused. Exactly one node must lie at
    (x, y, +t/2) and exactly one at (x, y, -t/2), within 0.01 mm; web or
    girder face nodes that share one of those points make it ambiguous and
    are refused.
    """
    if not isinstance(patch, DeckPatch):
        raise ValueError("needs a DeckPatch")
    if not isinstance(component, str) or component not in _PLATE_COMPONENTS:
        raise ValueError(f"component must be one of {sorted(_PLATE_COMPONENTS)}, got {component!r}")
    x, y = validate.finite("x", x), validate.finite("y", y)
    xyz = validate.finite_values("xyz", xyz)
    stress = validate.finite_values("stress", stress)
    if xyz.ndim != 2 or xyz.shape[1] != 3 or len(xyz) == 0:
        raise ValueError(f"xyz must be an (n, 3) array with n >= 1, got shape {xyz.shape}")
    if stress.ndim != 2 or stress.shape[1] != 6:
        raise ValueError(f"stress must be an (n, 6) array, got shape {stress.shape}")
    if len(stress) != len(xyz):
        raise ValueError(f"xyz and stress need the same rows, got {len(xyz)} and {len(stress)}")
    at = (np.abs(xyz[:, 0] - x) < _TOL) & (np.abs(xyz[:, 1] - y) < _TOL)
    half = patch.plate_t / 2
    top = at & (np.abs(xyz[:, 2] - half) < _TOL)
    bottom = at & (np.abs(xyz[:, 2] + half) < _TOL)
    if top.sum() != 1 or bottom.sum() != 1:
        raise ValueError(f"expected the two plate-face nodes at x = {x}, y = {y}, one at "
                         f"z = +{half} and one at z = -{half}; found {int(top.sum())} "
                         f"and {int(bottom.sum())}")
    k = _PLATE_COMPONENTS[component]
    s_top, s_bottom = float(stress[top, k][0]), float(stress[bottom, k][0])
    return {"component": component, "top_mpa": s_top, "bottom_mpa": s_bottom,
            "membrane_mpa": (s_top + s_bottom) / 2, "bending_mpa": (s_top - s_bottom) / 2}
