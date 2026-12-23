"""Extract the kept results of one rerun and write its manifest.

Called by rerun_case.sh; standard library only, so it runs on any host that
runs OpenFOAM. Two modes:

    rerun_extract.py --case WORK --out OUT --np N --rc RC --wall S
                     --peak-bytes B --proc-bytes B --template DIR
    rerun_extract.py --finalise OUT --after-bytes B

The first writes OUT/manifest.json, OUT/summary.json and OUT/forces.csv.gz
from the scratch case. The second adds the disk use after clean-up.
"""

from __future__ import annotations

import argparse
import gzip
import json
import os
import platform
import re
import statistics
import subprocess
from datetime import datetime, timezone
from pathlib import Path


def _latest(pp: Path, name: str, fname: str) -> Path | None:
    """Return the data file of a function object, latest start time first."""
    base = pp / name
    if not base.is_dir():
        return None
    starts = sorted(
        (d for d in base.iterdir() if d.is_dir()),
        key=lambda d: float(d.name) if re.fullmatch(r"[0-9.eE+-]+", d.name) else -1,
    )
    for d in reversed(starts):
        if (d / fname).is_file():
            return d / fname
    return None


def read_table(path: Path) -> tuple[list[str], list[list[float]]]:
    """Read an OpenFOAM postProcessing .dat table into a header and rows."""
    header: list[str] = []
    rows: list[list[float]] = []
    for line in path.read_text(encoding="utf-8", errors="replace").splitlines():
        if line.startswith("#"):
            cols = line[1:].split()
            if cols and cols[0] == "Time":
                header = cols
            continue
        vals = line.replace("(", " ").replace(")", " ").split()
        try:
            rows.append([float(v) for v in vals])
        except ValueError:
            continue
    return header, rows


def force_stats(case: Path, out_dir: Path, window_frac: float = 0.10, min_window: int = 200) -> dict:
    """Mean, half-range and drift of the force components over the final window."""
    path = _latest(case / "postProcessing", "forces", "force.dat")
    if path is None:
        return {"status": "no force.dat"}
    header, rows = read_table(path)
    if not rows:
        return {"status": "empty force.dat"}
    if not header or len(header) != len(rows[0]):
        header = ["Time"] + [f"c{i}" for i in range(1, len(rows[0]))]
    n = len(rows)
    w = min(n, max(min_window, int(window_frac * n)))
    tail = rows[-w:]
    out: dict = {"source": str(path.relative_to(case)), "samples": n, "window": w,
                 "window_start": tail[0][0], "window_end": tail[-1][0], "components": {}}
    for j, name in enumerate(header[1:], start=1):
        vals = [r[j] for r in tail]
        half = len(vals) // 2
        m1, m2 = statistics.fmean(vals[:half]), statistics.fmean(vals[half:])
        mean = statistics.fmean(vals)
        out["components"][name] = {
            "mean": mean,
            "half_range": (max(vals) - min(vals)) / 2,
            "half_range_pct": abs((max(vals) - min(vals)) / 2 / mean) * 100 if mean else None,
            "drift_pct": abs((m2 - m1) / mean) * 100 if mean else None,
        }
    with gzip.open(out_dir / "forces.csv.gz", "wt", encoding="utf-8") as fh:
        fh.write(",".join(header) + "\n")
        for r in rows:
            fh.write(",".join(f"{v:.6g}" for v in r) + "\n")
    return out


def yplus_stats(case: Path) -> dict:
    path = _latest(case / "postProcessing", "yPlus", "yPlus.dat")
    if path is None:
        return {"status": "no yPlus.dat"}
    last: dict = {}
    for line in path.read_text(encoding="utf-8", errors="replace").splitlines():
        parts = line.split()
        if line.startswith("#") or len(parts) < 5:
            continue
        last[parts[1]] = {"time": float(parts[0]), "min": float(parts[2]),
                          "max": float(parts[3]), "average": float(parts[4])}
    return last


def residual_tail(case: Path) -> dict:
    """Initial residuals at the first and last iteration (solverInfo has text columns)."""
    path = _latest(case / "postProcessing", "residuals", "solverInfo.dat")
    if path is None:
        return {"status": "no solverInfo.dat"}
    header: list[str] = []
    rows: list[list[str]] = []
    for line in path.read_text(encoding="utf-8", errors="replace").splitlines():
        if line.startswith("#"):
            cols = line[1:].split()
            if cols and cols[0] == "Time":
                header = cols
        elif line.strip():
            rows.append(line.split())
    if not rows or len(header) != len(rows[-1]):
        return {"status": "unparsed", "source": str(path.relative_to(case))}

    def initial(row: list[str]) -> dict:
        return {h[: -len("_initial")]: float(v) for h, v in zip(header, row) if h.endswith("_initial")}

    return {"source": str(path.relative_to(case)), "first": initial(rows[0]),
            "final": initial(rows[-1]), "iterations": len(rows)}


def log_facts(case: Path) -> dict:
    clocks: dict = {}
    build = arch = None
    for log in sorted(case.glob("log.*")):
        text = log.read_text(encoding="utf-8", errors="replace")
        m = re.findall(r"ClockTime = ([0-9.]+) s", text)
        if m:
            clocks[log.name[4:]] = float(m[-1])
        b = re.search(r"^Build\s*:\s*(.+)$", text, re.M)
        a = re.search(r"^Arch\s*:\s*(.+)$", text, re.M)
        build = build or (b.group(1).strip() if b else None)
        arch = arch or (a.group(1).strip() if a else None)
    return {"clock_s": clocks, "build": build, "arch": arch}


def mesh_cells(case: Path) -> int | None:
    owner = case / "constant" / "polyMesh" / "owner"
    if not owner.is_file():
        return None
    with owner.open("rb") as fh:
        head = fh.read(4096).decode("latin-1")
    m = re.search(r"nCells:\s*(\d+)", head)
    return int(m.group(1)) if m else None


def hardware() -> dict:
    hw = {"host": platform.node(), "os": platform.platform(), "logical_cpus": os.cpu_count()}
    try:
        lscpu = subprocess.run(["lscpu"], capture_output=True, text=True, check=False).stdout
        for key in ("Model name", "Socket(s)", "Core(s) per socket", "Thread(s) per core"):
            m = re.search(rf"^{re.escape(key)}:\s*(.+)$", lscpu, re.M)
            if m:
                hw[key.lower().replace("(s)", "s").replace(" ", "_")] = m.group(1).strip()
        mem = Path("/proc/meminfo").read_text(encoding="utf-8").split("\n")[0].split()[1]
        hw["ram_gb"] = round(int(mem) / 1024**2, 1)
    except OSError:
        pass
    return hw


def decomposition(case: Path, ranks: int) -> dict:
    """Method, ranks and partition hash from ``decomposition-record.json`` (#4832).

    Without a record (serial run, or recording failed) the method is read from
    ``system/decomposeParDict`` and the partition hash is ``None``, so the run
    reads as not comparable.
    """
    rec_path = case / "decomposition-record.json"
    if rec_path.is_file():
        rec = json.loads(rec_path.read_text(encoding="utf-8"))
        return {"method": rec["method"], "ranks": rec["number_of_subdomains"],
                "partition_sha256": rec["partition_sha256"], "mesh_sha256": rec["mesh_sha256"],
                "record": "decomposition-record.json"}
    method = None
    dp = case / "system" / "decomposeParDict"
    if dp.is_file():
        m = re.search(r"^\s*method\s+(\w+)\s*;", dp.read_text(encoding="utf-8", errors="replace"),
                      re.MULTILINE)
        method = m.group(1) if m else None
    return {"method": method, "ranks": ranks, "partition_sha256": None, "record": None}


def main() -> None:
    if args.finalise:
        out = Path(args.finalise)
        man = json.loads((out / "manifest.json").read_text(encoding="utf-8"))
        man["disk"]["kept_bytes"] = args.after_bytes
        man["disk"]["reduction_factor"] = (
            round(man["disk"]["peak_bytes"] / args.after_bytes, 1) if args.after_bytes else None)
        (out / "manifest.json").write_text(json.dumps(man, indent=2) + "\n", encoding="utf-8")
        return
    case, out = Path(args.case), Path(args.out)
    logs = log_facts(case)
    manifest = {
        "schema": "dm-cfd-rerun-manifest/1",
        "written_utc": datetime.now(timezone.utc).isoformat(timespec="seconds"),
        "template": args.template,
        "template_md5": "template-md5.txt",
        "openfoam": {"version": os.environ.get("WM_PROJECT_VERSION"),
                     "dir": os.environ.get("WM_PROJECT_DIR"),
                     "build": logs["build"], "arch": logs["arch"]},
        "hardware": hardware(),
        "decomposition": decomposition(case, args.np),
        "mesh_cells": mesh_cells(case),
        "allrun_rc": args.rc,
        "wall_s": {"allrun": args.wall, **logs["clock_s"]},
        "disk": {"peak_bytes": args.peak_bytes, "processor_bytes": args.proc_bytes},
    }
    summary = {"forces": force_stats(case, out), "yPlus": yplus_stats(case),
               "residuals": residual_tail(case)}
    (out / "manifest.json").write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")
    (out / "summary.json").write_text(json.dumps(summary, indent=2) + "\n", encoding="utf-8")


if __name__ == "__main__":
    p = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    p.add_argument("--case")
    p.add_argument("--out")
    p.add_argument("--np", type=int)
    p.add_argument("--rc", type=int)
    p.add_argument("--wall", type=int)
    p.add_argument("--peak-bytes", type=int)
    p.add_argument("--proc-bytes", type=int)
    p.add_argument("--template")
    p.add_argument("--finalise")
    p.add_argument("--after-bytes", type=int)
    args = p.parse_args()
    main()
