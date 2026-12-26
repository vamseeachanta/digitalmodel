# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
# ABOUTME: CalculiX (CAX8) run of the skfem_thick_cylinder case, so that
# ABOUTME: stress_linearization is checked by two solvers against Lame (#5775).
"""CalculiX leg of the ``stress_linearization.linearize`` check (#5775).

The case, Lame reference and intensities come from ``skfem_thick_cylinder``.
This file writes an axisymmetric CAX8 deck of the same cylinder, runs ``ccx``
(tested with CalculiX 2.21), reads the extrapolated nodal stresses on the
mid-height line from the ASCII ``.frd`` and linearizes them.

CAX axes: x radial, y axial, z hoop. The module order is x = hoop,
y = axial, z = radial, so ``module_order`` swaps the normal components and
puts the r-z shear in the yz slot. Both ends hold u_y at every corner and
midside node (plane strain). Units: mm, MPa, N.

Result with CalculiX 2.21 (relative error of the linearized Tresca
intensities against Lame): membrane 2.2e-3, 3.1e-4, -2.0e-4, -3.3e-4 and
membrane+bending 2.7e-3, 4.9e-4, -1.5e-4, -3.2e-4 at 2, 4, 8 and 16 elements
through the wall. The error stops falling at about 3e-4. The likely cause,
not isolated here: CalculiX expands axisymmetric elements into a thin 3D
wedge (C3D20 over a small angle; CalculiX manual, axisymmetric elements), so a
chord-against-arc error of that order remains on every mesh. scikit-fem,
solved in (r, z), reaches
1.5e-5 at 16 elements. The two solvers agree within 1e-3.
"""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tempfile
from dataclasses import asdict
from pathlib import Path

import numpy as np

sys.path.insert(0, str(Path(__file__).resolve().parent))
from skfem_thick_cylinder import Cylinder, Rung, lame_stress, linearized_intensities  # noqa: E402

from digitalmodel.solvers.calculix.result_parser import CalculiXResultParser  # noqa: E402
from digitalmodel.solvers.calculix.stress_linearization import linearize  # noqa: E402

__all__ = ["Cylinder", "linearized_intensities", "write_deck", "ccx_line_stress", "mesh_ladder"]


def write_deck(cyl: Cylinder, n_radial) -> tuple[str, list[int]]:
    """Return the .inp text and the mid-height node ids from inner to outer."""
    if not (isinstance(n_radial, (int, np.integer)) and n_radial >= 1):
        raise ValueError(f"radial element count must be a positive integer, got {n_radial!r}")
    n_r = int(n_radial)
    a, b, L = cyl.inner_radius_mm, cyl.outer_radius_mm, cyl.length_mm
    n_a = max(2, int(round(n_r * L / (b - a))))
    n_a += n_a % 2  # even, so a node row lies at mid-height
    r = np.linspace(a, b, 2 * n_r + 1)
    z = np.linspace(0.0, L, 2 * n_a + 1)
    ids = {}
    nodes = ["*NODE, NSET=NALL"]
    for j, zj in enumerate(z):
        for i, ri in enumerate(r):
            if i % 2 and j % 2:
                continue  # CAX8 has no centre node
            ids[i, j] = len(ids) + 1
            nodes.append(f"{ids[i, j]}, {ri!r}, {zj!r}, 0.0")
    elems, loads = ["*ELEMENT, TYPE=CAX8, ELSET=EALL"], []
    for ej in range(n_a):
        for ei in range(n_r):
            i, j = 2 * ei, 2 * ej
            corners = [(i, j), (i + 2, j), (i + 2, j + 2), (i, j + 2)]
            mids = [(i + 1, j), (i + 2, j + 1), (i + 1, j + 2), (i, j + 1)]
            eid = len(elems)
            elems.append(f"{eid}, " + ", ".join(str(ids[k]) for k in corners + mids))
            if ei == 0:
                loads.append(f"{eid}, P4, {cyl.pressure_mpa!r}")  # face 4-1 at r = a
    ends = [f"{n}, 2, 2" for (i, j), n in ids.items() if j in (0, 2 * n_a)]
    deck = "\n".join(
        nodes
        + elems
        + ["*MATERIAL, NAME=STEEL", "*ELASTIC", f"{cyl.youngs_modulus_mpa!r}, {cyl.poisson!r}"]
        + ["*SOLID SECTION, ELSET=EALL, MATERIAL=STEEL", "*BOUNDARY"]
        + ends
        + ["*STEP", "*STATIC", "*DLOAD"]
        + loads
        + ["*EL FILE", "S", "*END STEP", ""]
    )
    mid = [ids[i, n_a] for i in range(2 * n_r + 1)]
    return deck, mid


def module_order(row: dict) -> np.ndarray:
    """CAX nodal stress dict (sxx radial, syy axial, szz hoop, sxy r-z) to module order."""
    return np.array([row["szz"], row["syy"], row["sxx"], 0.0, row["sxy"], 0.0])


def ccx_line_stress(cyl: Cylinder, n_radial, work_dir, ccx: str | None = None):
    """Run CalculiX; return (r, (n, 6) stresses) on the mid-height line."""
    ccx = ccx or shutil.which("ccx")
    if not ccx:
        raise FileNotFoundError("CalculiX ccx is not on PATH")
    work = Path(work_dir) / f"cyl_{int(n_radial)}"
    work.mkdir(parents=True, exist_ok=True)
    deck, mid = write_deck(cyl, n_radial)
    (work / "cyl.inp").write_text(deck)
    env = {**os.environ, "OMP_NUM_THREADS": "1"}
    subprocess.run([ccx, "-i", "cyl"], cwd=work, env=env, check=True, capture_output=True, timeout=300)
    stresses = CalculiXResultParser("cyl", work).parse_frd_file()["stresses"]
    r = np.linspace(cyl.inner_radius_mm, cyl.outer_radius_mm, len(mid))
    return r, np.array([module_order(stresses[n]) for n in mid])


def mesh_ladder(work_dir, cyl: Cylinder = Cylinder(), rungs=(2, 4, 8, 16)):
    """Linearized CalculiX intensities on a mesh ladder against Lame on a fine line."""
    a = cyl.inner_radius_mm
    r_ref = np.linspace(a, cyl.outer_radius_mm, 4097)
    ref_m, ref_mb = linearized_intensities(r_ref, lame_stress(cyl, r_ref), a)
    out = []
    for n in rungs:
        r, s = ccx_line_stress(cyl, n, work_dir)
        m, mb = linearized_intensities(r, s, a)
        axial = float(linearize(r - a, s).membrane[1])
        out.append(Rung(n, m, mb, m / ref_m - 1, mb / ref_mb - 1, axial))
    return {"lame_membrane_mpa": ref_m, "lame_membrane_bending_mpa": ref_mb}, out


def main() -> int:
    if not shutil.which("ccx"):
        print("CalculiX ccx is not on PATH; this pilot is optional.", file=sys.stderr)
        return 2
    with tempfile.TemporaryDirectory() as tmp:
        ref, rungs = mesh_ladder(tmp)
    print(json.dumps({**ref, "ladder": [asdict(x) for x in rungs]}, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
