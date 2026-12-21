"""2-D forced-roll CFD of three generic sections against the Ikeda components.

Writes six OpenFOAM v2312 cases (box, rounded bilge, box with bilge keels;
coarse and medium mesh) with :mod:`digitalmodel.hydrodynamics.roll_cfd_2d`,
optionally runs them one after another (each time boxed), and writes
``results.json`` with, per case, the run status, the regime numbers, the CFD
equivalent linear damping (``B44_hat``, Froude invariant) and the Ikeda
prediction for the same section, period and amplitude.

Usage::

    python run_roll_cfd_2d.py --work /scratch/roll2d               # write cases, Ikeda only
    python run_roll_cfd_2d.py --work /scratch/roll2d --run --cores 16 --hours 2
    python run_roll_cfd_2d.py --work /scratch/roll2d --collect      # re-read finished runs

Existing case directories are kept: a completed case is not run again, and a
directory holding different settings stops the script. ``--overwrite`` deletes
and rewrites them.

Without OpenFOAM binaries every case is reported as ``not_run`` with the
reason, and the Ikeda references are still written.
"""

from __future__ import annotations

import argparse
import json
import math
import os
import subprocess
import time
from pathlib import Path

from digitalmodel.hydrodynamics import roll_cfd_2d as rc


def _status(case_dir: Path) -> str:
    f = case_dir / "results" / "STATUS"
    return f.read_text(encoding="utf-8").strip() if f.exists() else "not_run"


def _cfd(case: rc.RollSectionCase, case_dir: Path) -> dict | None:
    f = case_dir / "results" / "moment.dat"
    if not f.exists():
        return None
    try:
        m = rc.read_moment_dat(f)
        return rc.section_damping(
            case, m["time"], m["total"][:, 0], m["pressure"][:, 0], m["viscous"][:, 0]
        )
    except Exception as exc:  # partial or empty history: report, do not hide
        return {"error": f"{type(exc).__name__}: {exc}"}


def _saved_case(case_dir: Path) -> rc.RollSectionCase | None:
    f = case_dir / "case.json"
    if not f.exists():
        return None
    return rc.RollSectionCase(**json.loads(f.read_text(encoding="utf-8"))["case"])


def _prepare(case: rc.RollSectionCase, work: Path, overwrite: bool) -> Path:
    case_dir = work / case.name
    if case_dir.exists() and not overwrite:
        if _saved_case(case_dir) != case:
            raise SystemExit(f"{case_dir} holds different settings; use --overwrite to replace it")
        return case_dir
    return rc.write_case(case, work, overwrite=overwrite)


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--work", type=Path, required=True, help="work directory for the cases")
    ap.add_argument("--out", type=Path, default=None, help="results.json path (default: work/results.json)")
    ap.add_argument("--run", action="store_true", help="run each case (needs OpenFOAM v2312 and MPI)")
    ap.add_argument("--collect", action="store_true", help="do not rewrite cases; read existing results")
    ap.add_argument("--overwrite", action="store_true", help="delete and rewrite existing case directories")
    ap.add_argument("--cores", type=int, default=16)
    ap.add_argument("--hours", type=float, default=2.0, help="time box per run")
    ap.add_argument("--scale", type=float, default=50.0)
    ap.add_argument("--only", nargs="*", default=None, help="case names to include")
    args = ap.parse_args(argv)

    cases = rc.standard_cases(cores=args.cores, hours=args.hours, scale=args.scale)
    if args.only:
        cases = [c for c in cases if c.name in set(args.only)]
    args.work = args.work.resolve()  # Allrun is started inside the case directory
    if args.collect:  # analyse each run with the settings it was written with
        cases = [_saved_case(args.work / c.name) or c for c in cases]
    args.work.mkdir(parents=True, exist_ok=True)
    have_foam, foam_note = rc.openfoam_available()

    rows = []
    for case in cases:
        case_dir = args.work / case.name
        if not args.collect:
            _prepare(case, args.work, args.overwrite)
        reason = ""
        wall = None
        if args.run and _status(case_dir) == "completed":
            reason = "already completed (--overwrite to run again)"
        elif args.run and have_foam:
            t0 = time.time()
            proc = subprocess.run(["bash", str(case_dir / "Allrun")], cwd=case_dir,
                                  env={**os.environ, "CORES": str(args.cores), "HOURS": f"{args.hours:g}"})
            wall = time.time() - t0
            reason = f"Allrun exit {proc.returncode}"
        elif args.run:
            reason = foam_note
        elif not have_foam:
            reason = foam_note
        status = _status(case_dir)
        if status == "not_run" and not reason:
            reason = "not requested (--run not given)"
        ik = rc.ikeda_reference(case)
        cfd = _cfd(case, case_dir)
        row = {
            "case": case.name,
            "label": case.label,
            "mesh": case.mesh,
            "status": status,
            "reason": reason,
            "wall_time_s": wall,
            "summary": case.summary(),
            "ikeda": ik,
            "cfd": cfd,
        }
        if cfd and "b44_hat" in cfd:
            row["ratio_cfd_to_ikeda_total"] = cfd["b44_hat"] / ik["b44_hat"]["total"]
            row["cfd_pct_crit_box"] = cfd["b44_hat"] / ik["b44_hat"]["total"] * ik["pct_crit_box"]["total"]
        rows.append(row)

    out = args.out or args.work / "results.json"
    text = json.dumps({
        "generator": "examples/hydrodynamics/roll_damping/cfd_2d/run_roll_cfd_2d.py",
        "openfoam": {"available": have_foam, "note": foam_note},
        "amplitude_deg": cases[0].amplitude_deg if cases else None,
        "full_period": cases[0].full_period if cases else None,
        "b44_hat_definition": "B44' / (rho B^4 sqrt(g/B)), B44' per unit length",
        "cases": rows,
    }, indent=2, default=lambda o: None if isinstance(o, float) and not math.isfinite(o) else str(o))
    out.write_text(text, encoding="utf-8")
    for r in rows:
        ik = r["ikeda"]
        cfd = r["cfd"] or {}
        print(f"{r['case']:<20} {r['status']:<12} cells~{r['summary']['cells_estimate']:>7}  "
              f"Ikeda B44_hat {ik['b44_hat']['total']:.5f} ({ik['pct_crit_box']['total']:.2f} % crit)  "
              f"CFD {cfd.get('b44_hat', float('nan')):.5f}  {r['reason']}")
    print(f"wrote {out}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
