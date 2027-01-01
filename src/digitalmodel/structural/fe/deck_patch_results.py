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
+- t/2. The mean of the two faces is the membrane value. Rows written with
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

    Rows are the nodes that carry a stress, in increasing node id.
    """
    nodes, stress, block, closed = {}, None, None, True
    for line in Path(path).read_text(encoding="utf-8").splitlines():
        if line.startswith("    2C"):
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
            nodes[n] = xyz
        elif line.startswith(" -1") and block == "STRESS":
            n, s = _record(line, 6)
            stress[n] = s
    if not stress:
        raise ValueError("FRD holds no STRESS block")
    if not closed:
        raise ValueError("FRD STRESS block is not terminated (truncated file)")
    ids = sorted(stress)
    if any(n not in nodes for n in ids):
        raise ValueError("FRD stress node without coordinates")
    return np.array([nodes[n] for n in ids]), np.array([stress[n] for n in ids])


def solve_calculix(patch: DeckPatch, per_bay: int, work_dir, job: str = "deck") -> tuple:
    """Write the deck, run ``ccx`` and return ``read_frd_stress`` of its FRD."""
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
    """Thin-ring P/A + M y / I terms (MPa) at height z (mm) above the plate.

    Domain: ``patch`` is a DeckPatch with a pedestal (its constructor checks
    the pedestal and its load); ``z`` is a real scalar with 0 < z < height.
    Booleans, NaN, None, text and time values are refused by
    ``validate.in_range``.
    """
    cx, cy, r, h, t = _pedestal(patch)
    z = validate.in_range("z (inside the pedestal height)", z, 0.0, h,
                          low_inclusive=False, high_inclusive=False)
    fx, fy, fz, mx, my, _ = patch.pedestal_load
    d = h - z                                   # top centre above the section
    area, inertia = 2 * math.pi * r * t, math.pi * r ** 3 * t
    mx_s, my_s = mx - d * fy, my + d * fx       # section moments, N*mm
    return {"axial_mpa": fz / area, "cos_mpa": -my_s * r / inertia,
            "sin_mpa": mx_s * r / inertia, "area_mm2": area, "inertia_mm4": inertia,
            "mx_nmm": mx_s, "my_nmm": my_s}


def pedestal_far_field(patch: DeckPatch, xyz, stress, z: float) -> dict:
    """FE membrane sigma_zz at height z against ``beam_section_stress``.

    Each face is fitted with a + b cos + c sin; the face coefficients are
    averaged (the face values scale with radius, so the mean is mid-surface).
    Relative differences: axial |a - P/A| / |P/A|; bending |(b, c) - beam| /
    |beam| (None when that beam term is zero: pure bending or pure axial); peak |max|sigma| FE - beam| / beam, all over the fitted terms.
    Node values: inner and outer nodes on one normal are paired by the nearest
    angle (within 1 deg; expanded normals are not exactly radial) and averaged
    at their mean angle; ``node_peak_rel_diff`` compares their largest
    magnitude with the beam peak and ``max_node_dev_rel`` is the largest
    |node - beam(theta)| over the beam peak. The fit hides higher harmonics;
    the node values do not. node - beam is fitted by least squares with
    cos/sin k theta, k = 0 .. 4, at the node angles.
    ``node_dev_harmonics_rel`` gives the amplitude of each harmonic,
    hypot(cos, sin), over the beam peak. That drops the phase, so
    ``node_dev_cos_sin_rel`` also gives the signed (cos, sin) coefficients
    over the beam peak (k = 0: (constant, 0.0)). ``node_dev_residual_rel``
    is the largest part left after the fit. It measures only the part of the
    deviation outside the fitted harmonics. It does not bound the
    discretisation or stress-recovery error: an error shaped like a fitted
    harmonic is absorbed in that harmonic. All three are None with fewer
    than 10 node pairs. For the test deck at per_bay 8 the second harmonic
    carries most of the deviation. It falls as the base plate stiffens
    (5.89 % at plate_t 10 mm, 0.41 % at 80 mm, CalculiX 2.23), so base-plate
    flexibility is its main source on this deck.

    Domain: ``patch`` as for ``beam_section_stress``; ``xyz`` is an (n, 3)
    array of node coordinates (mm) and ``stress`` an (n, 6) array (MPa), as
    ``read_frd_stress`` returns, both real and finite (``validate.finite_values``
    refuses NaN, None, booleans, masked entries, text, time and complex
    values); ``z`` as for ``beam_section_stress``.
    """
    cx, cy, r, _, t = _pedestal(patch)
    beam = beam_section_stress(patch, z)       # validates z
    z = float(z)
    xyz = validate.finite_values("xyz", xyz)
    stress = validate.finite_values("stress", stress)
    if xyz.ndim != 2 or xyz.shape[1] != 3:
        raise ValueError(f"xyz must be an (n, 3) array, got shape {xyz.shape}")
    if stress.shape != (len(xyz), 6):
        raise ValueError(f"stress must be an ({len(xyz)}, 6) array, got shape {stress.shape}")
    rho = np.hypot(xyz[:, 0] - cx, xyz[:, 1] - cy)
    level = np.abs(xyz[:, 2] - z) < _TOL
    coefs, residual, count, faces = [], 0.0, 0, []
    for face in (r - t / 2, r + t / 2):
        sel = level & (np.abs(rho - face) < _TOL)
        if sel.sum() < 3:
            raise ValueError(f"no pedestal nodes at z = {z} on radius {face}")
        th = np.arctan2(xyz[sel, 1] - cy, xyz[sel, 0] - cx)
        basis = np.c_[np.ones_like(th), np.cos(th), np.sin(th)]
        c, *_ = np.linalg.lstsq(basis, stress[sel, 2], rcond=None)
        coefs.append(c)
        residual = max(residual, float(np.max(np.abs(basis @ c - stress[sel, 2]))))
        count += int(sel.sum())
        faces.append((th, stress[sel, 2]))
    (th_in, s_in), (th_out, s_out) = faces
    gap = np.abs(np.angle(np.exp(1j * (th_in[:, None] - th_out[None, :]))))
    pair = np.argmin(gap, axis=1)
    ok = gap[np.arange(len(th_in)), pair] < math.radians(1.0)
    if not ok.any():
        raise ValueError(f"no inner and outer node pairs at z = {z}")
    th_m = np.angle(np.exp(1j * th_in[ok]) + np.exp(1j * th_out[pair[ok]]))
    s_m = (s_in[ok] + s_out[pair[ok]]) / 2
    beam_m = beam["axial_mpa"] + beam["cos_mpa"] * np.cos(th_m) + beam["sin_mpa"] * np.sin(th_m)
    harmonics, harm_residual, signed = _deviation_harmonics(th_m, s_m - beam_m)
    a, b, c = np.mean(coefs, axis=0)
    bend_fe, bend_beam = math.hypot(b, c), math.hypot(beam["cos_mpa"], beam["sin_mpa"])
    peak_fe, peak_beam = abs(a) + bend_fe, abs(beam["axial_mpa"]) + bend_beam
    return {"z_mm": float(z), "n_nodes": count,
            "fe_axial_mpa": float(a), "fe_cos_mpa": float(b), "fe_sin_mpa": float(c),
            "beam_axial_mpa": beam["axial_mpa"], "beam_cos_mpa": beam["cos_mpa"],
            "beam_sin_mpa": beam["sin_mpa"],
            "axial_rel_diff": _rel(a - beam["axial_mpa"], beam["axial_mpa"]),
            "bending_rel_diff": _rel(math.hypot(b - beam["cos_mpa"], c - beam["sin_mpa"]), bend_beam),
            "fe_peak_mpa": peak_fe, "beam_peak_mpa": peak_beam,
            "peak_rel_diff": abs(peak_fe - peak_beam) / peak_beam,
            "max_fit_residual_mpa": residual, "n_node_pairs": int(ok.sum()),
            "fe_node_peak_mpa": float(np.max(np.abs(s_m))),
            "node_peak_rel_diff": abs(float(np.max(np.abs(s_m))) - peak_beam) / peak_beam,
            "max_node_dev_rel": float(np.max(np.abs(s_m - beam_m))) / peak_beam,
            "node_dev_harmonics_rel": None if harmonics is None
            else tuple(v / peak_beam for v in harmonics),
            "node_dev_cos_sin_rel": None if signed is None
            else tuple((c / peak_beam, s / peak_beam) for c, s in signed),
            "node_dev_residual_rel": None if harm_residual is None
            else harm_residual / peak_beam}


_N_HARMONICS = 4


def _deviation_harmonics(theta, deviation):
    """Least-squares fit of cos/sin k theta, k = 0 .. 4: amplitudes, largest residual, signed terms.

    Returns (amplitudes, residual, signed) in the units of ``deviation``:
    amplitude k is hypot(cos_k, sin_k) (k = 0: |constant|); signed holds the
    (cos_k, sin_k) pairs (k = 0: (constant, 0.0)). The node angles need not be
    uniform. Fewer than 2 * 4 + 2 pairs: (None, None, None).

    Domain: ``theta`` (rad) and ``deviation`` are 1-D arrays of one length,
    real and finite (``validate.finite_values``).
    """
    theta = validate.finite_values("theta", theta)
    deviation = validate.finite_values("deviation", deviation)
    if theta.ndim != 1 or deviation.shape != theta.shape:
        raise ValueError(f"theta and deviation must be 1-D of one length, got "
                         f"{theta.shape} and {deviation.shape}")
    if len(theta) < 2 * _N_HARMONICS + 2:
        return None, None, None
    cols = [np.ones_like(theta)]
    for k in range(1, _N_HARMONICS + 1):
        cols += [np.cos(k * theta), np.sin(k * theta)]
    basis = np.column_stack(cols)
    coef, *_ = np.linalg.lstsq(basis, deviation, rcond=None)
    signed = [(float(coef[0]), 0.0)] + [(float(coef[2 * k - 1]), float(coef[2 * k]))
                                        for k in range(1, _N_HARMONICS + 1)]
    amps = [abs(signed[0][0])] + [math.hypot(c, s) for c, s in signed[1:]]
    return amps, float(np.max(np.abs(basis @ coef - deviation))), signed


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
