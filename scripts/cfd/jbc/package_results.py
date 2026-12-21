"""Copy the small, reviewable part of the JBC campaign into the repository.

    python3 scripts/cfd/jbc/package_results.py CASES_DIR REDUCE_DIR STL_DIR DEST

Kept: case dictionaries (system, constant without polyMesh/triSurface,
0.orig), case provenance, timing, run environment, checkMesh verdict and log,
settling log, force histories decimated to every 10th iteration, sampled wake
points, the reduction record, tables, figures and the STL repair record.
Never kept: meshes, STL files, time directories, processor directories.
Standard library only.
"""
from __future__ import annotations

import csv
import json
import shutil
import sys
from pathlib import Path

KEEP_FILES = ("case_provenance.json", "timing.csv", "run_env.txt", "CHECKMESH_VERDICT",
              "log.checkMesh", "settle_watch.log", "self_propulsion.json")
CONSTANT_SKIP = {"polyMesh", "triSurface", "extendedFeatureEdgeMesh"}
DECIMATE = 10


def copy_setup(case: Path, dest: Path) -> None:
    dest.mkdir(parents=True, exist_ok=True)
    shutil.copytree(case / "system", dest / "system", dirs_exist_ok=True)
    shutil.copytree(case / "0.orig", dest / "0.orig", dirs_exist_ok=True)
    (dest / "constant").mkdir(exist_ok=True)
    for item in (case / "constant").iterdir():
        if item.name not in CONSTANT_SKIP and item.is_file():
            shutil.copy2(item, dest / "constant" / item.name)
    for name in KEEP_FILES:
        if (case / name).is_file():
            shutil.copy2(case / name, dest / name)


def force_history(case: Path, out: Path, s0: float, q: float) -> None:
    rows = {}
    for f in sorted(case.glob("postProcessing/forces/*/force.dat"), key=lambda p: float(p.parent.name)):
        for line in f.read_text().splitlines():
            if line.startswith("#") or not line.strip():
                continue
            v = [float(x) for x in line.replace("(", " ").replace(")", " ").split()]
            rows[int(round(v[0]))] = v
    if not rows:
        return
    with out.open("w", newline="", encoding="utf-8") as fh:
        w = csv.writer(fh)
        w.writerow(["iteration", "ct", "cp", "cf", "rt_half_N"])
        for it in sorted(rows):
            if it % DECIMATE and it != max(rows):
                continue
            v = rows[it]
            k = -2.0 / (q * s0)
            w.writerow([it, f"{k * v[1]:.6e}", f"{k * v[4]:.6e}", f"{k * v[7]:.6e}", f"{-v[1]:.6f}"])


def main(cases: Path, reduce_dir: Path, stl_dir: Path, dest: Path) -> int:
    record = json.loads((reduce_dir / "jbc_results.json").read_text())
    s0 = 0.2494 * 7.0 ** 2
    q = 0.5 * 998.2 * 1.179 ** 2
    (dest / "data").mkdir(parents=True, exist_ok=True)
    (dest / "figures").mkdir(parents=True, exist_ok=True)
    for case in sorted(p for p in cases.iterdir() if (p / "system" / "controlDict").is_file()):
        copy_setup(case, dest / "case_setup" / case.name)
        force_history(case, dest / "data" / f"forces_{case.name}.csv", s0, q)
        wake = case / "wake_s4.npz"
        if wake.is_file():
            shutil.copy2(wake, dest / "data" / f"wake_s4_{case.name}.npz")
    for png in reduce_dir.glob("*.png"):
        shutil.copy2(png, dest / "figures" / png.name)
    for name in ("jbc_results.json", "jbc_tables.md"):
        shutil.copy2(reduce_dir / name, dest / name)
    shutil.copy2(stl_dir / "hull_stl_repair.json", dest / "data" / "hull_stl_repair.json")
    (dest / "run_manifest.json").write_text(json.dumps(record.get("run_manifest", {}), indent=1) + "\n")
    size = sum(p.stat().st_size for p in dest.rglob("*") if p.is_file())
    print(f"packaged {dest} ({size / 1e6:.2f} MB)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main(*(Path(a) for a in sys.argv[1:5])))
