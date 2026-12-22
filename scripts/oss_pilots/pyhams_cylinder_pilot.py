#!/usr/bin/env python3
"""pyHAMS pilot: heave radiation of a floating cylinder against the analytical solution.

Optional open-source pilot for #5779 (``docs/oss-landscape/hydro-mooring.md``).
pyHAMS 1.3.1 (Apache-2.0, https://github.com/WISDEM/pyHAMS, PyPI ``pyhams``)
wraps the HAMS boundary element solver. It is not a dependency of
digitalmodel and is imported only inside :func:`run_pyhams`.

Case: the case 2.1 geometry of ``hydrodynamics/capytaine/cylinder_benchmark``
(radius 1 m, draft 0.5 m, axis at still water level, density 1000 kg/m3), in
a finite water depth (10 m by default) so that the comparator is the
eigenfunction solution ``hydrodynamics.diffraction.analytical_cylinder``
(heave added mass and damping). Surge coefficients and heave and surge
excitation have no closed form here; :func:`cross_check` compares them, and
heave, with Capytaine 3.1.0 (Apache-2.0, the optional ``fowt`` extra) on the
same panels. Two solvers on one mesh are a representation check, not an
independent validation.

The core dependencies pin numpy < 2, and Capytaine 3.1.0 with its xarray
needed numpy 2 when installed on 22 Dec 2026, so the cross-check runs in its
own environment::

    uv venv cpt && VIRTUAL_ENV=cpt uv pip install pyhams==1.3.1 capytaine==3.1.0
    cpt/bin/python scripts/oss_pilots/pyhams_cylinder_pilot.py --capytaine

Depth sign: ``pyhams.write_control_file`` writes ``-waterDepth``. HAMS
treats a negative depth as infinite depth: on this case the output was
identical for 10 m and 100 m. This pilot therefore passes ``-depth`` so that
HAMS receives the positive finite depth.

Output units: HAMS writes WAMIT non-dimensional coefficients with reference
length 1 m: A_ij / (rho L^3), B_ij / (rho L^3 omega) and, for excitation,
|X_i| / (rho g L^2) per metre of wave amplitude (heading 0, waves along +x).
They are converted to kg, N s/m and N/m here.

Usage::

    python scripts/oss_pilots/pyhams_cylinder_pilot.py [--depth 10] [--mesh 32 6 6]
"""

from __future__ import annotations

import argparse
import contextlib
import math
import os
import sys
import tempfile
import time
from pathlib import Path

RADIUS = 1.0  # m
DRAFT = 0.5  # m
RHO = 1000.0  # kg/m3, as stated for case 2.1
G = 9.81  # m/s2, passed to Capytaine and used to dimension HAMS excitation
OMEGAS = (0.5, 1.0, 1.5, 2.0, 3.0)  # rad/s


def cylinder_panels(radius: float, draft: float, n_theta: int = 32, n_z: int = 6,
                    n_r: int = 6) -> tuple[list[tuple[float, float, float]], list[tuple[int, ...]]]:
    """Wetted surface of a vertical cylinder: side wall and base, 1-based node ids.

    Quadrilaterals on the wall and on base rings, triangles at the centre.
    Vertices are ordered so that the right-hand normal points out of the body.
    """
    if n_theta < 3 or n_z < 1 or n_r < 1:
        raise ValueError("n_theta >= 3, n_z >= 1 and n_r >= 1 are required")
    nodes: list[tuple[float, float, float]] = []

    def node(x: float, y: float, z: float) -> int:
        nodes.append((x, y, z))
        return len(nodes)

    theta = [2 * math.pi * i / n_theta for i in range(n_theta)]
    side = [[node(radius * math.cos(t), radius * math.sin(t), -draft * j / n_z) for t in theta]
            for j in range(n_z + 1)]
    panels: list[tuple[int, ...]] = []
    for j in range(n_z):
        for i in range(n_theta):
            k = (i + 1) % n_theta
            panels.append((side[j][i], side[j + 1][i], side[j + 1][k], side[j][k]))
    rings = [side[n_z]]
    for m in range(1, n_r):
        r = radius * (1 - m / n_r)
        rings.append([node(r * math.cos(t), r * math.sin(t), -draft) for t in theta])
    centre = node(0.0, 0.0, -draft)
    for m in range(n_r - 1):
        for i in range(n_theta):
            k = (i + 1) % n_theta
            panels.append((rings[m][i], rings[m + 1][i], rings[m + 1][k], rings[m][k]))
    for i in range(n_theta):
        panels.append((rings[-1][i], centre, rings[-1][(i + 1) % n_theta]))
    return nodes, panels


def write_pnl(path: Path, nodes, panels) -> None:
    """HAMS ``HullMesh.pnl`` (layout as written by ``pyhams.nemohmesh_to_pnl``), no symmetry."""
    lines = ["    --------------Hull Mesh File---------------", "",
             "    # Number of Panels, Nodes, X-Symmetry and Y-Symmetry",
             f"         {len(panels)}         {len(nodes)}         0         0", "",
             "    #Start Definition of Node Coordinates     ! node_number   x   y   z"]
    lines += [f"{i:>5}{x:>18.8f}{y:>18.8f}{z:>18.8f}" for i, (x, y, z) in enumerate(nodes, 1)]
    lines += ["   #End Definition of Node Coordinates", "",
              "   #Start Definition of Node Relations   ! panel_number  number_of_vertices"
              "   Vertex1_ID   Vertex2_ID   Vertex3_ID   (Vertex4_ID)"]
    lines += [f"{i:>5}{len(p):>5}" + "".join(f"{v:>10}" for v in p) for i, p in enumerate(panels, 1)]
    lines += ["   #End Definition of Node Relations", "",
              "    --------------End Hull Mesh File---------------", ""]
    Path(path).write_text("\n".join(lines), encoding="utf-8")


def panel_normals_and_areas(nodes, panels) -> list[tuple[tuple[float, float, float], float]]:
    """Unit normal (right-hand rule) and area of each planar panel."""
    out = []
    for p in panels:
        pts = [nodes[v - 1] for v in p]
        if len(pts) == 3:
            pts.append(pts[0])
        a = [pts[2][i] - pts[0][i] for i in range(3)]
        b = [pts[3][i] - pts[1][i] for i in range(3)]
        n = (a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0])
        norm = math.sqrt(sum(c * c for c in n))
        out.append((tuple(c / norm for c in n), norm / 2))
    return out


@contextlib.contextmanager
def _chdir(path: Path):
    previous = os.getcwd()
    os.chdir(path)
    try:
        yield
    finally:
        os.chdir(previous)


def run_pyhams(depth: float, omegas=OMEGAS, mesh=(32, 6, 6), threads: int = 4) -> dict:
    """Run HAMS on the cylinder; return heave and surge coefficients in SI units.

    Raises ImportError when pyHAMS is absent.
    """
    import numpy as np
    from pyhams import pyhams as ph

    if not (math.isfinite(depth) and depth > DRAFT):
        raise ValueError("depth must be finite and exceed the draft")
    nodes, panels = cylinder_panels(RADIUS, DRAFT, *mesh)
    with tempfile.TemporaryDirectory() as tmp:
        ph.create_hams_dirs(tmp)
        write_pnl(Path(tmp) / "Input" / "HullMesh.pnl", nodes, panels)
        ph.write_hydrostatic_file(tmp)
        # pyhams writes -waterDepth; HAMS reads a negative depth as infinite.
        ph.write_control_file(tmp, waterDepth=-depth, incFLim=0, iFType=3, oFType=3,
                              numFreqs=len(omegas), freqList=list(omegas), numHeadings=1,
                              headingList=[0.0], refBodyLen=1.0, numThreads=threads)
        start = time.perf_counter()
        with _chdir(Path(tmp)):
            ph.run_hams(tmp)
        seconds = time.perf_counter() - start
        out_dir = Path(tmp) / "Output" / "Wamit_format"
        added, damping, w = ph.read_wamit1(str(out_dir / "Buoy.1"))
        x_mod, _, _, _, w3, headings = ph.read_wamit3(str(out_dir / "Buoy.3"))
    w = np.asarray(w)
    if not (np.allclose(w, sorted(omegas)) and np.allclose(w3, sorted(omegas))):
        raise RuntimeError(f"HAMS frequencies {w} differ from the request {sorted(omegas)}")
    # read_wamit3 indexes excitation by (heading, DOF, frequency); index 0 below
    # must be the one requested heading, 0.
    if not (len(headings) == 1 and abs(float(headings[0])) < 1e-9):
        raise RuntimeError(f"HAMS excitation headings {list(headings)} are not the single heading 0")
    scale = RHO * 1.0**3
    return {
        "omegas": [float(v) for v in w],
        "A33_kg": [float(v) * scale for v in added[2, 2]],
        "B33_Ns_m": [float(v) * scale * om for v, om in zip(damping[2, 2], w)],
        "A11_kg": [float(v) * scale for v in added[0, 0]],
        "B11_Ns_m": [float(v) * scale * om for v, om in zip(damping[0, 0], w)],
        "X3_N_m": [float(v) * RHO * G for v in x_mod[0, 2]],
        "X1_N_m": [float(v) * RHO * G for v in x_mod[0, 0]],
        "panels": len(panels),
        "seconds": seconds,
        "pyhams_version": _version(),
    }


def run_capytaine(depth: float, omegas=OMEGAS, mesh=(32, 6, 6)) -> dict:
    """Same cylinder, panels and units as :func:`run_pyhams`, solved by Capytaine.

    Triangles are passed as quadrilaterals with a repeated last vertex.
    Excitation is diffraction plus Froude-Krylov force, heading 0.
    Raises ImportError when Capytaine is absent.
    """
    import capytaine as cpt
    import numpy as np
    from capytaine.bem.airy_waves import froude_krylov_force

    if not (math.isfinite(depth) and depth > DRAFT):
        raise ValueError("depth must be finite and exceed the draft")
    nodes, panels = cylinder_panels(RADIUS, DRAFT, *mesh)
    faces = [[v - 1 for v in p] + [p[-1] - 1] * (4 - len(p)) for p in panels]
    body = cpt.FloatingBody(mesh=cpt.Mesh(vertices=np.array(nodes), faces=np.array(faces)),
                            dofs=cpt.rigid_body_dofs(rotation_center=(0.0, 0.0, 0.0)))
    solver, out = cpt.BEMSolver(), {k: [] for k in ("A33_kg", "B33_Ns_m", "A11_kg", "B11_Ns_m",
                                                   "X3_N_m", "X1_N_m")}
    env = dict(water_depth=depth, rho=RHO, g=G)
    start = time.perf_counter()
    for om in sorted(omegas):
        for dof, a, b in (("Heave", "A33_kg", "B33_Ns_m"), ("Surge", "A11_kg", "B11_Ns_m")):
            r = solver.solve(cpt.RadiationProblem(body=body, radiating_dof=dof, omega=om, **env))
            out[a].append(float(r.added_masses[dof]))
            out[b].append(float(r.radiation_dampings[dof]))
        problem = cpt.DiffractionProblem(body=body, wave_direction=0.0, omega=om, **env)
        d, fk = solver.solve(problem).forces, froude_krylov_force(problem)
        out["X3_N_m"].append(float(abs(d["Heave"] + fk["Heave"])))
        out["X1_N_m"].append(float(abs(d["Surge"] + fk["Surge"])))
    out.update(omegas=sorted(omegas), panels=len(panels), seconds=time.perf_counter() - start,
               capytaine_version=_version("capytaine"))
    return out


def relative_differences(values, reference, n: int, key: str = "values") -> list:
    """``value / reference - 1`` for exactly ``n`` paired values.

    Raises ValueError when either series does not hold ``n`` values, instead of
    letting ``zip`` drop the unpaired ones.
    """
    values, reference = list(values), list(reference)
    if len(values) != n or len(reference) != n:
        raise ValueError(f"{key}: expected {n} values from each solver, got "
                         f"{len(values)} and {len(reference)}")
    return [a / b - 1 for a, b in zip(values, reference)]


def limit_failures(rel: dict, limits: dict, n: int) -> list:
    """Keys whose series is not ``n`` finite values each below its limit in magnitude.

    ``max(abs(v) for v in values)`` keeps a finite first value when a later
    one is NaN, so each value is checked on its own.
    """
    failed = []
    for key, limit in limits.items():
        values = list(rel.get(key, ()))
        if len(values) != n or not all(math.isfinite(v) and abs(v) < limit for v in values):
            failed.append(key)
    return failed


def cross_check(depth: float = 10.0, omegas=OMEGAS, mesh=(32, 6, 6)) -> dict:
    """Relative difference pyHAMS / Capytaine - 1 for each coefficient and frequency."""
    hams, cpt_out = run_pyhams(depth, omegas, mesh), run_capytaine(depth, omegas, mesh)
    keys = ("A33_kg", "B33_Ns_m", "A11_kg", "B11_Ns_m", "X3_N_m", "X1_N_m")
    n = len(omegas)
    return {"depth_m": depth, "pyhams": hams, "capytaine": cpt_out,
            "rel": {k: relative_differences(hams[k], cpt_out[k], n, k) for k in keys}}


def _version(package: str = "pyhams") -> str:
    from importlib.metadata import PackageNotFoundError, version

    try:
        return version(package)
    except PackageNotFoundError:
        return "unknown"


def analytical_heave(depth: float, omegas=OMEGAS) -> dict:
    """Eigenfunction heave added mass (kg) and damping (N s/m) for the same cylinder."""
    from digitalmodel.hydrodynamics.diffraction.analytical_cylinder import (
        CylinderGeometry,
        heave_added_mass_damping,
    )

    geometry = CylinderGeometry(RADIUS, DRAFT, depth)
    rows = [heave_added_mass_damping(om, geometry, water_density=RHO) for om in omegas]
    return {"omegas": list(omegas), "A33_kg": [r.added_mass for r in rows],
            "B33_Ns_m": [r.damping for r in rows]}


def compare(depth: float = 10.0, omegas=OMEGAS, mesh=(32, 6, 6)) -> dict:
    hams = run_pyhams(depth, omegas, mesh)
    ref = analytical_heave(depth, omegas)
    n = len(omegas)
    return {"depth_m": depth, "pyhams": hams, "analytical": ref,
            "A33_rel": relative_differences(hams["A33_kg"], ref["A33_kg"], n, "A33_kg"),
            "B33_rel": relative_differences(hams["B33_Ns_m"], ref["B33_Ns_m"], n, "B33_Ns_m")}


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--depth", type=float, default=10.0)
    parser.add_argument("--mesh", type=int, nargs=3, default=(32, 6, 6),
                        metavar=("N_THETA", "N_Z", "N_R"))
    parser.add_argument("--capytaine", action="store_true",
                        help="compare with Capytaine instead of the analytical heave solution")
    args = parser.parse_args(argv)
    if args.capytaine:
        out = cross_check(args.depth, mesh=tuple(args.mesh))
        h, c = out["pyhams"], out["capytaine"]
        print(f"pyHAMS {h['pyhams_version']} ({h['seconds']:.1f} s), Capytaine "
              f"{c['capytaine_version']} ({c['seconds']:.1f} s), {h['panels']} panels, "
              f"depth {args.depth} m. Cells: pyHAMS value, difference from Capytaine %.")
        keys = list(out["rel"])
        print("| omega rad/s | " + " | ".join(keys) + " |")
        print("|---:|" + "---:|" * len(keys))
        for i, om in enumerate(h["omegas"]):
            print(f"| {om:.2f} | " + " | ".join(
                f"{h[k][i]:.1f} ({100 * out['rel'][k][i]:+.2f})" for k in keys) + " |")
        return 0
    out = compare(args.depth, mesh=tuple(args.mesh))
    h, r = out["pyhams"], out["analytical"]
    print(f"pyHAMS {h['pyhams_version']}, {h['panels']} panels, depth {args.depth} m, "
          f"{h['seconds']:.1f} s")
    print("| omega rad/s | A33 HAMS kg | A33 analytical kg | diff % | B33 HAMS N s/m | "
          "B33 analytical N s/m | diff % | A11 HAMS kg |")
    print("|---:|---:|---:|---:|---:|---:|---:|---:|")
    for i, om in enumerate(h["omegas"]):
        print(f"| {om:.2f} | {h['A33_kg'][i]:.1f} | {r['A33_kg'][i]:.1f} | "
              f"{100 * out['A33_rel'][i]:+.2f} | {h['B33_Ns_m'][i]:.1f} | {r['B33_Ns_m'][i]:.1f} | "
              f"{100 * out['B33_rel'][i]:+.2f} | {h['A11_kg'][i]:.1f} |")
    return 0


if __name__ == "__main__":
    sys.exit(main())
