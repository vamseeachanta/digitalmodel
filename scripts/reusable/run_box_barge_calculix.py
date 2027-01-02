#!/usr/bin/env python3
"""Run CalculiX on the box barge shell model and compare it with slice 1 (#9477, slice 2).

For each case (still, hogging, sagging) and mesh the script writes
``<case>_<nx>x<ny>x<nz>.inp``, runs ``ccx`` and writes ``comparison.json``.
Each row holds:

- ``fe_deflection_m``: ``side_shell_deflection_m`` of the solved model;
- ``slice1_deflection_m``: ``hull_girder_deflection`` (bending only, E from
  the case and I from the model's hull girder section);
- ``shear_deflection_m``: M_mid / (G A_sides), G = E / (2 (1 + nu)),
  A_sides = 2 D t_side, the shear part that slice 1 leaves out;
- ``reaction_fraction``: the sum of the three support reaction magnitudes
  over the displacement weight (target below 0.1 %).

Example:
    python scripts/reusable/run_box_barge_calculix.py barge.yaml --out run \\
        --mesh 20,4,2 --mesh 40,8,4 --mesh 80,16,6
"""

import argparse
import json
import subprocess
import sys
from pathlib import Path

import numpy as np

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "src"))

from digitalmodel.naval_architecture.box_barge_case import CASES, load_box_barge_case
from digitalmodel.naval_architecture.box_barge_shell_model import (
    build_box_barge_shell_model,
    side_shell_deflection_m,
    write_box_barge_inp,
)
from digitalmodel.naval_architecture.hull_girder_deflection import hull_girder_deflection
from digitalmodel.naval_architecture.hull_girder_screening import G_M_S2
from digitalmodel.solvers.calculix.result_parser import CalculiXResultParser

sys.path.insert(0, str(Path(__file__).resolve().parent))
from write_box_barge_decks import _mesh  # noqa: E402


def run(case_yaml: Path, out: Path, meshes, cases=CASES, pieces_per_strip=20,
        ccx="ccx") -> list[dict]:
    case = load_box_barge_case(case_yaml)
    out.mkdir(parents=True, exist_ok=True)
    rows = []
    for name in cases:
        shell = case.shell_input(name, pieces_per_strip)
        sw = case.wave_bending(name)
        m_mid = float(np.interp(0.5 * shell.length_m, sw.x_m, sw.bending_moment_t_m))
        g_pa = shell.youngs_modulus_pa / (2.0 * (1.0 + shell.poissons_ratio))
        a_sides = 2.0 * shell.depth_m * shell.side_thickness_m
        for n_x, n_y, n_z in meshes:
            model = build_box_barge_shell_model(shell, n_x, n_y, n_z)
            stem = f"{name}_{n_x}x{n_y}x{n_z}"
            write_box_barge_inp(model, out / f"{stem}.inp")
            subprocess.run([ccx, "-i", stem], cwd=out, check=True,
                           stdout=subprocess.DEVNULL, stderr=subprocess.STDOUT)
            parser = CalculiXResultParser(stem, out)
            disp = parser.parse_frd_file()["displacements"]
            uz = [disp[i + 1]["dz"] for i in range(len(model.nodes))]
            weight_n = sw.displacement_t * 1000.0 * G_M_S2
            reaction = sum(np.hypot(np.hypot(r["fx"], r["fy"]), r["fz"])
                           for r in parser.parse_dat_file()["reactions"])
            slice1 = hull_girder_deflection(
                sw, youngs_modulus_pa=shell.youngs_modulus_pa,
                second_moment_m4=model.section["inertia_m4"]).midship_deflection_m
            rows.append({
                "case": name, "mesh": f"{n_x}x{n_y}x{n_z}", "nodes": len(model.nodes),
                "fe_deflection_m": side_shell_deflection_m(model, uz),
                "slice1_deflection_m": slice1,
                "shear_deflection_m": m_mid * 1000.0 * G_M_S2 / (g_pa * a_sides),
                "slice1_midship_moment_t_m": m_mid,
                "reaction_fraction": reaction / weight_n,
            })
    (out / "comparison.json").write_text(
        json.dumps({"case_yaml": case_yaml.name, "rows": rows}, indent=2) + "\n",
        encoding="utf-8")
    return rows


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("case_yaml", type=Path)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--mesh", type=_mesh, action="append", required=True)
    parser.add_argument("--case", choices=CASES, action="append")
    parser.add_argument("--pieces-per-strip", type=int, default=20)
    parser.add_argument("--ccx", default="ccx")
    args = parser.parse_args(argv)
    for r in run(args.case_yaml, args.out, args.mesh, tuple(args.case or CASES),
                 args.pieces_per_strip, args.ccx):
        print(f"{r['case']:8s} {r['mesh']:9s} FE {r['fe_deflection_m']:+.6f} m  "
              f"slice 1 {r['slice1_deflection_m']:+.6f} m  shear {r['shear_deflection_m']:+.6f} m  "
              f"reaction {r['reaction_fraction']:.2e}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
