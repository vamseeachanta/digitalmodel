"""Prepare cases, or reduce completed desk runs, for the #1173 resistance chain.

python scripts/reusable/run_chain.py build "$TMPDIR/chain"
"""

import argparse
import json
import os
import sys
from pathlib import Path

import numpy as np

if __name__ == "__main__":
    sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "src"))
    sys.path.insert(0, str(Path(__file__).resolve().parents[2]))

from digitalmodel.solvers.openfoam.validation import (
    chain_block,
    resistance_chain as chain,
)
from digitalmodel.solvers.openfoam_runtime import resolve_openfoam
from scripts.reusable import dtc_resistance as dtc


def build(root, tutorials):
    tutorial = tutorials / "multiphase/interFoam/RAS/DTCHull"
    resource = tutorials / chain.DTC_RESOURCE
    dtc.check_tutorial(tutorial, resource)
    chain.build(root, tutorial, resource, dtc.ARCHIVE / "functions.txt")


def residuals(path, steps):
    """Read initial residuals, rejecting shifted columns and missing iterations."""
    header = None
    rows = []
    names = ("Time", "p_rgh_initial", "k_initial", "omega_initial")
    for line in path.read_text().splitlines():
        row = line.split()
        if row[:2] == ["#", "Time"]:
            if header or any(row.count(n) != 1 for n in names):
                raise ValueError("Invalid solverInfo header")
            header = row[1:]
            columns = [header.index(n) for n in names]
        elif row and not row[0].startswith("#"):
            if not header or len(row) != len(header):
                raise ValueError("Invalid solverInfo row width")
            rows.append([float(row[i]) for i in columns])
    data = np.array(rows)
    if (
        len(rows) != steps
        or not np.array_equal(data[:, 0], np.arange(1, steps + 1))
        or not np.isfinite(data).all()
        or np.any(data < 0)
    ):
        raise ValueError("Incomplete or invalid residual history")
    return data[:, 1:]


def hull_yplus(path, step):
    for line in path.read_text().splitlines():
        row = line.split()
        if len(row) == 5 and row[1] == "hull" and float(row[0]) == step:
            low, high, mean = map(float, row[2:])
            if 0 <= low <= mean <= high < float("inf"):
                return mean
    raise ValueError(f"Missing or invalid hull y+ at step {step}")


def summary(case, steps):
    post = case / "postProcessing"
    forces = dtc.read_forces(post / "forces/0/force.dat", steps)
    initial = residuals(post / "residuals/0/solverInfo.dat", steps)
    parts = [case.name]
    # All stages have a matched 2,000-step reading. Keep the tutorial tail too.
    for end in sorted({chain.TARGET.end_time, steps}):
        stats = dtc.window_stats(forces[:end], chain.TARGET.averaging_window)
        p, k, omega = initial[end - 100 : end].max(axis=0)
        y = hull_yplus(post / "yPlus/0/yPlus.dat", end)
        parts.append(
            f"step={end} R_N={stats['total_N']:.6f} pressure_N={stats['pressure_N']:.6f} "
            f"viscous_N={stats['viscous_N']:.6f} drift_pct={stats['drift_pct']:.6f} "
            f"p_rgh_peak={p:.6g} k_peak={k:.6g} omega_peak={omega:.6g} yplus_mean={y:.6g}"
        )
    return " ".join(parts)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=("build", "fit", "read", "plan"))
    parser.add_argument("directory", type=Path)
    args = parser.parse_args()
    case = args.directory.resolve()
    if args.action == "build":
        os.environ["OPENFOAM_VERSION"] = "2606"
        build(case, resolve_openfoam().root / "tutorials")
        return
    plan = json.loads((case / "plan.json").read_text())
    if args.action == "plan":
        print(plan["method"], plan["refinement_passes"], plan["disk_gb"])
    elif args.action == "fit":
        if plan["method"] != "fitted":
            parser.error("fit requires a fitted block case")
        chain_block.prepare(
            case, chain.read_surface(case / chain.SURFACE), chain.WATERLINE
        )
    else:
        print(summary(case, plan["steps"]))


if __name__ == "__main__":
    main()
