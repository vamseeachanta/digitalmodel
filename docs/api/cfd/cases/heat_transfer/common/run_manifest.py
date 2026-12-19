"""Write run_manifest.json for a finished OpenFOAM run.

Records hardware (CPU model, cores used), OpenFOAM version and install path,
mesh size (from a checkMesh log) and solver wall time (from the solver log).
No host name or user name is recorded.

usage: python run_manifest.py <run_dir> <out_json> --solver-log log.X --checkmesh-log log.checkMesh
       --cores N [--note TEXT] [--extra key=value ...]
"""

from __future__ import annotations

import argparse
import json
import os
import platform
import re
import subprocess
from datetime import datetime, timezone
from pathlib import Path


def cpu_model() -> str:
    try:
        for line in Path("/proc/cpuinfo").read_text(encoding="utf-8").splitlines():
            if line.startswith("model name"):
                return line.split(":", 1)[1].strip()
    except OSError:
        pass
    return platform.processor() or "unknown"


def mesh_cells(log: Path) -> int | None:
    if not log.is_file():
        return None
    total = 0
    found = False
    text = log.read_text(encoding="utf-8", errors="replace")
    for m in re.finditer(r"^\s*cells:\s+(\d+)", text, re.M):
        total += int(m.group(1))
        found = True
    return total if found else None


def wall_time(log: Path) -> float | None:
    if not log.is_file():
        return None
    text = log.read_text(encoding="utf-8", errors="replace")
    hits = re.findall(r"ClockTime = ([\d.]+) s", text)
    return float(hits[-1]) if hits else None


def iterations(log: Path) -> int | None:
    if not log.is_file():
        return None
    text = log.read_text(encoding="utf-8", errors="replace")
    hits = re.findall(r"^Time = (\S+)", text, re.M)
    return len(hits) or None


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("run_dir", type=Path)
    ap.add_argument("out_json", type=Path)
    ap.add_argument("--solver-log", action="append", default=[])
    ap.add_argument("--checkmesh-log", action="append", default=[])
    ap.add_argument("--cores", type=int, required=True)
    ap.add_argument("--note", default="")
    ap.add_argument("--extra", action="append", default=[])
    a = ap.parse_args()

    of_dir = os.environ.get("DM_OPENFOAM_DIR") or os.environ.get("WM_PROJECT_DIR", "")
    try:
        commit = subprocess.run(["git", "rev-parse", "--short", "HEAD"], capture_output=True,
                                text=True, cwd=Path(__file__).parent, check=False).stdout.strip()
    except OSError:
        commit = ""
    runs = []
    for log in a.solver_log:
        p = a.run_dir / log
        runs.append({"log": log, "wall_time_s": wall_time(p), "iterations": iterations(p)})
    cells = {log: mesh_cells(a.run_dir / log) for log in a.checkmesh_log}
    manifest = {
        "written_utc": datetime.now(timezone.utc).isoformat(timespec="seconds"),
        "hardware": {"cpu_model": cpu_model(), "logical_cpus_on_host": os.cpu_count(),
                     "mpi_ranks_used": a.cores, "os": platform.platform()},
        "openfoam": {"version": os.environ.get("WM_PROJECT_VERSION", "unknown"),
                     "install_dir": of_dir, "distribution": "OpenCFD (openfoam.com)",
                     "policy": "newest installed OpenCFD release, resolved at run time"},
        "mesh_cells": cells,
        "solver_runs": runs,
        "repo_commit_at_run": commit,
        "note": a.note,
    }
    for kv in a.extra:
        k, _, v = kv.partition("=")
        manifest.setdefault("extra", {})[k] = v
    a.out_json.parent.mkdir(parents=True, exist_ok=True)
    a.out_json.write_text(json.dumps(manifest, indent=2) + "\n")
    print(f"wrote {a.out_json}")


if __name__ == "__main__":
    main()
