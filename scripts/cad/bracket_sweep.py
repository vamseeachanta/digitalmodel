"""Scripted L-bracket design sweep for issue #5906: parameter table -> gmsh -> CalculiX -> ranked table.

Reads a parameter table (one concept per row), meshes and solves every concept, runs the
closed-form beam check and the two-mesh convergence check on one concept, and writes
``results.csv`` and ``results.html`` with per-concept and total wall time.

Needs ``ccx`` on PATH and the gmsh Python API importable. No judgement in the loop.

Usage::

    python scripts/cad/bracket_sweep.py --table examples/cad/bracket_sweep/concepts_30.csv \
        --out examples/cad/bracket_sweep/results --jobs 8
"""

from __future__ import annotations

import argparse
import platform
import shutil
import subprocess
import sys
import tempfile
import time
from pathlib import Path

from digitalmodel.cad import bracket_sweep as bs


def _versions() -> str:
    import gmsh  # noqa: PLC0415

    ccx = shutil.which("ccx")
    out = subprocess.run([ccx, "-v"], capture_output=True, text=True, timeout=30).stdout if ccx else ""
    ccx_v = next((ln.strip().replace("This is ", "") for ln in out.splitlines() if "Version" in ln), "not found")
    ccx_v = ccx_v[0].lower() + ccx_v[1:]
    return f"CalculiX {ccx_v}; gmsh {gmsh.__version__}; {platform.machine()}, {bs.cpu_count()} CPUs"


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--table", required=True, type=Path)
    ap.add_argument("--out", required=True, type=Path)
    ap.add_argument("--jobs", type=int, default=1, help="concurrent concepts (one ccx thread each)")
    ap.add_argument("--load", type=float, default=bs.DEFAULT_LOAD_N, help="tip load, N")
    ap.add_argument("--check-concept", default=None,
                    help="concept for the closed-form and convergence checks (default: largest length/thickness)")
    ap.add_argument("--work-dir", type=Path, default=None, help="ccx work files (default: a temporary directory); one generated directory per "
                    "solve, sweep/<n> and check/h, check/h2, each with an index.csv giving the concept ID")
    a = ap.parse_args(argv)

    concepts = bs.read_concepts(a.table)
    a.out.mkdir(parents=True, exist_ok=True)
    tmp = None
    if a.work_dir is None:
        tmp = tempfile.TemporaryDirectory(prefix="bracket_sweep_")
        work = Path(tmp.name)
    else:
        work = a.work_dir
    try:
        results, sweep_s = bs.run_sweep(concepts, work, load_n=a.load, jobs=a.jobs)
        ranked = bs.rank(results)
        chk = (next(c for c in concepts if c.concept_id == a.check_concept) if a.check_concept
               else max(concepts, key=lambda c: c.length / c.thickness))
        t0 = time.perf_counter()
        check_notes, checks = bs.check_concept(chk, work, load_n=a.load)
        check_s = time.perf_counter() - t0
    finally:
        if tmp is not None:
            tmp.cleanup()

    sum_s = sum(r["wall_s"] for r in results)
    n_ok = sum(r["status"] == "OK" for r in ranked)
    notes = [
        f"Sweep: {len(results)} concepts from {a.table.name}, tip load {a.load:g} N. "
        f"Total wall time {sweep_s:.1f} s with {a.jobs} concurrent job(s); "
        f"sum of per-concept wall times {sum_s:.1f} s (mesh + ccx + read). "
        f"Checks took a further {check_s:.1f} s. {n_ok} of {len(results)} concepts have utilisation <= 1.",
        "Basis: " + bs.BASIS,
        "Peak von Mises: largest nodal value outside the loaded zone (x > length - thickness) and "
        "the fixed-face nodes; nodal stresses are CalculiX extrapolated, averaged values.",
        "Mass from the closed-form volume (l_bracket_volume); mesh_volume_ratio is the straight-sided "
        "tetrahedron volume over that value.",
        "Mesh: gmsh built-in kernel, quadratic tetrahedra (C3D10), global size thickness / 2, "
        "fillet size min(global, fillet_r / 3).",
        *check_notes,
        "Tools: " + _versions(),
    ]
    bs.write_csv(ranked, a.out / "results.csv", notes)
    bs.write_html(ranked, a.out / "results.html", notes)
    for n in notes:
        print(n)
    print(f"wrote {a.out / 'results.csv'} and {a.out / 'results.html'}")
    fails = [k for k, v in checks.items() if v["status"] != "PASS"]
    if fails:
        print(f"CHECK FAILED: {fails}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
