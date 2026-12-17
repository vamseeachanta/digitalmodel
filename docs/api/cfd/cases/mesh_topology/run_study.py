"""Mesh topology study driver: mesh, run and reduce one or many jobs.

A job is (case, topology, level). Cases: ``cavity`` (de Vahl Davis natural
convection, buoyantBoussinesqSimpleFoam) and ``sloshing`` (free-decay tank,
interFoam). Topologies: see ``common/meshgen.py``. Levels set the core cell
size h with a constant refinement ratio of 1.5.

Each job runs serially on one core; ``--jobs`` (at most 6, the shared-host
limit) runs jobs side by side. Case trees go to ``--work-dir`` (outside the
repository); only the reduced result JSON is written to ``results/``.

usage (inside an OpenFOAM v2606 environment, from the repository root):

    uv run python docs/api/cfd/cases/mesh_topology/run_study.py run \\
        --case cavity --topology hex snappy tet poly polyhex --level medium \\
        --work-dir /scratch/mesh_topology --jobs 6
"""

from __future__ import annotations

import argparse
import json
import os
import subprocess
import sys
import time
from concurrent.futures import ProcessPoolExecutor, as_completed
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE / "common"))
import meshgen  # noqa: E402

RESULTS = HERE / "results"
MAX_JOBS = 6

LEVELS = {
    "cavity": {"coarse": 1 / 30, "medium": 1 / 45, "fine": 1 / 67.5},
    "sloshing": {"coarse": 1 / 50, "medium": 1 / 75, "fine": 1 / 112.5},
}
SOLVER = {"cavity": "buoyantBoussinesqSimpleFoam", "sloshing": "interFoam"}


def _case_module(name: str):
    sys.path.insert(0, str(HERE / name))
    import importlib

    mod = importlib.import_module("case")
    sys.path.pop(0)
    sys.modules.pop("case", None)
    return mod


def _sh(cmd: list[str], cwd: Path, log: str) -> None:
    with open(cwd / f"log.{log}", "w", encoding="utf-8") as fh:
        r = subprocess.run(cmd, cwd=cwd, stdout=fh, stderr=subprocess.STDOUT, check=False)
    if r.returncode != 0:
        raise RuntimeError(f"{' '.join(cmd)} failed in {cwd} (see log.{log})")


def compact(obj, sig: int = 6):
    """Round floats to ``sig`` significant digits so committed JSON stays small."""
    if isinstance(obj, float):
        return float(f"{obj:.{sig}g}")
    if isinstance(obj, dict):
        return {k: compact(v, sig) for k, v in obj.items()}
    if isinstance(obj, (list, tuple)):
        return [compact(v, sig) for v in obj]
    return obj


def run_job(case_name: str, topology: str, level: str, work_dir: str) -> dict:
    mod = _case_module(case_name)
    h = LEVELS[case_name][level]
    case = Path(work_dir) / case_name / f"{topology}_{level}"
    if case.exists():
        subprocess.run(["rm", "-rf", "--", str(case)], check=True)
    t0 = time.time()
    mesh = meshgen.build(case, topology, mod.spec(h))
    mesh_s = time.time() - t0
    mod.write_case(case)
    row = {"case": case_name, "topology": topology, "level": level, "h": h,
           "mesh": mesh, "mesh_time_s": round(mesh_s, 2)}
    try:
        if case_name == "sloshing":
            _sh(["setFields"], case, "setFields")
        _sh([SOLVER[case_name]], case, SOLVER[case_name])
        res = mod.analyze(case)
        # keep every 4th profile sample (201 of 801 points per line)
        for key in ("_profiles",):
            if key in res:
                res[key] = {k: (v[::4] if k.startswith(("vertical", "horizontal")) else v)
                            for k, v in res[key].items()}
        row["result"] = res
        row["status"] = "completed"
    except Exception as exc:  # keep failed runs: robustness is a result
        row["status"] = "failed"
        row["error"] = str(exc)[-2000:]
        log = case / f"log.{SOLVER[case_name]}"
        if log.is_file():
            row["log_tail"] = log.read_text(errors="replace")[-1500:]
    out = RESULTS / case_name / f"{topology}_{level}.json"
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text(json.dumps(compact(row), indent=1) + "\n")
    return row


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    sub = ap.add_subparsers(dest="cmd", required=True)
    r = sub.add_parser("run")
    r.add_argument("--case", required=True, choices=sorted(LEVELS))
    r.add_argument("--topology", nargs="+", required=True, choices=meshgen.TOPOLOGIES)
    r.add_argument("--level", nargs="+", default=["medium"], choices=["coarse", "medium", "fine"])
    r.add_argument("--work-dir", required=True)
    r.add_argument("--jobs", type=int, default=1)
    a = ap.parse_args()
    if a.jobs > MAX_JOBS:
        raise SystemExit(f"--jobs is capped at {MAX_JOBS} on the shared host")
    os.environ.setdefault("OMP_NUM_THREADS", "1")
    if "WM_PROJECT_VERSION" not in os.environ:
        raise SystemExit("source the OpenFOAM v2606 bashrc first")
    jobs = [(a.case, t, lv, a.work_dir) for lv in a.level for t in a.topology]
    with ProcessPoolExecutor(max_workers=a.jobs) as pool:
        futs = {pool.submit(run_job, *j): j for j in jobs}
        for f in as_completed(futs):
            j = futs[f]
            try:
                row = f.result()
                res = row.get("result", {})
                print(f"{j[0]} {j[1]} {j[2]}: {row['status']} cells={row['mesh']['cells']} "
                      f"wall={res.get('wall_time_s')}", flush=True)
            except Exception as exc:
                print(f"{j}: driver error {exc}", flush=True)


if __name__ == "__main__":
    main()
