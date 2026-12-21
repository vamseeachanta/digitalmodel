"""Stop a running JBC solve once its resistance has settled.

    python3 scripts/cfd/jbc/settle_watch.py CASE_DIR [--min-iter 6000] [--window 2000] [--tol-pct 0.5]

Declared criterion (fixed before any result was seen): at least MIN_ITER
iterations, and the mean total resistance over the last WINDOW iterations
differs from the mean over the WINDOW before it by less than TOL_PCT percent.
When met, ``stopAt writeNow`` is set in controlDict (runTimeModifiable), so
the solver writes the fields and ends. The decision is logged to
CASE/settle_watch.log with both window means. Standard library only.
"""
from __future__ import annotations

import argparse
import re
import time
from pathlib import Path


def resistance_history(case: Path) -> list[float]:
    vals: dict[float, float] = {}
    for f in sorted(case.glob("postProcessing/forces/*/force.dat")):
        for line in f.read_text().splitlines():
            if line.startswith("#") or not line.strip():
                continue
            v = line.replace("(", " ").replace(")", " ").split()
            vals[float(v[0])] = -float(v[1])
    return [vals[k] for k in sorted(vals)]


def settled(r: list[float], min_iter: int, window: int, tol_pct: float) -> tuple[bool, str]:
    if len(r) < max(min_iter, 2 * window):
        return False, f"{len(r)} iterations"
    last = sum(r[-window:]) / window
    prev = sum(r[-2 * window:-window]) / window
    change = 100 * (last - prev) / last
    return abs(change) < tol_pct, f"{len(r)} it, last {last:.4f} N, prev {prev:.4f} N, change {change:+.3f} %"


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("case", type=Path)
    ap.add_argument("--min-iter", type=int, default=6000)
    ap.add_argument("--window", type=int, default=2000)
    ap.add_argument("--tol-pct", type=float, default=0.5)
    ap.add_argument("--poll-s", type=int, default=300)
    a = ap.parse_args()
    log = a.case / "settle_watch.log"
    while True:
        if (a.case / "RUN_DONE").exists() or (a.case / "RUN_FAILED").exists():
            return 0
        try:
            ok, msg = settled(resistance_history(a.case), a.min_iter, a.window, a.tol_pct)
        except (OSError, ValueError, IndexError) as exc:
            ok, msg = False, f"read error {exc}"
        with log.open("a") as fh:
            fh.write(f"{time.strftime('%Y-%m-%dT%H:%M:%S')} {'SETTLED' if ok else 'running'} {msg}\n")
        if ok:
            cd = a.case / "system" / "controlDict"
            text = re.sub(r"^stopAt\s+\w+;", "stopAt          writeNow;", cd.read_text(), flags=re.M)
            cd.write_text(text)
            return 0
        time.sleep(a.poll_s)


if __name__ == "__main__":
    raise SystemExit(main())
