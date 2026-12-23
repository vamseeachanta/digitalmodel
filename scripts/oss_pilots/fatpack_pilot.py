# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
# ABOUTME: Optional pilot that runs fatpack (ISC) beside digitalmodel.fatigue on
# ABOUTME: pinned worked examples. Cross-check only; not used in production numbers.
"""fatpack pilot: rainflow counting and DNV-RP-C203 bilinear damage.

fatpack (https://github.com/Gunnstein/fatpack, ISC licence, PyPI ``fatpack``)
is an optional cross-check. It is not a dependency of digitalmodel. Install it
into the test environment only:

    uv run --no-project --python 3.12 --no-sources \
        --with 'assetutilities @ git+https://github.com/vamseeachanta/assetutilities.git@v0.2.1' \
        --with 'wkhtmltopdf==0.2' --with-editable '.[test]' --with fatpack==0.8.3 \
        python scripts/oss_pilots/fatpack_pilot.py

Conventions compared:

* ``digitalmodel.fatigue.rainflow_count`` (pyLife FourPointDetector) retains
  the residue as half cycles on exact (unclassified) turning points.
* ``fatpack.find_rainflow_ranges`` classifies the signal into ``k`` load
  classes (default 64) and closes the residue as full cycles (repeating
  history). Those two choices are reported separately below.
* :func:`fatpack_cycle_count` uses fatpack's rainflow core on exact turning
  points and keeps the residue as half cycles, matching our convention.

S-N curve: DNV-RP-C203 (2011) Table 2-1 values held in
``digitalmodel.fatigue.c203_sn_tables``. fatpack's ``BiLinearEnduranceCurve``
anchors the second slope at the knee, so its m2 = 5 segment is rebuilt from
log a1 and the knee cycles, not from the tabulated (rounded) log a2.

Units: MPa and cycles.
"""

from __future__ import annotations

import json
import math
import sys
import time
from dataclasses import asdict, dataclass

import numpy as np

from digitalmodel.fatigue import c203_sn_tables as c203
from digitalmodel.fatigue.counting_contract import (
    CONTRACT_EXACT,
    CycleCount,
    check_counting_contract,
    check_exact_distribution,
    reversals_with_endpoints,
    ResidualPolicy,
)

FATPACK_VERSION_TESTED = "0.8.3"


def _fatpack():
    import fatpack  # optional; ImportError reaches the caller

    return fatpack


def fatpack_cycle_count(signal) -> CycleCount:
    """Count cycles with fatpack's rainflow core on exact turning points.

    Closed cycles come from ``fatpack.find_rainflow_cycles``; the first-pass
    residue is counted as half cycles (residual policy RETAIN).
    """
    fp = _fatpack()
    rev = reversals_with_endpoints(signal)
    if rev.size < 2:
        empty = np.array([], dtype=float)
        return CycleCount(ranges=empty, counts=empty.copy(), means=empty.copy())
    cycles, residue = fp.find_rainflow_cycles(rev)
    cycles = np.asarray(cycles, dtype=float).reshape(-1, 2)
    residue = np.asarray(residue, dtype=float)
    half = np.column_stack((residue[:-1], residue[1:])) if residue.size > 1 else np.empty((0, 2))
    pairs = np.vstack((cycles, half))
    counts = np.concatenate((np.ones(len(cycles)), np.full(len(half), 0.5)))
    return CycleCount(
        ranges=np.abs(pairs[:, 1] - pairs[:, 0]),
        counts=counts,
        means=pairs.mean(axis=1),
    )


def dnv_c203_air_curve(detail: str):
    """fatpack bilinear curve for a DNV-RP-C203 (2011) Table 2-1 class in air."""
    fp = _fatpack()
    row = c203.BILINEAR[detail]
    nd = c203.N_KNEE_AIR
    sd = 10 ** ((row.log_a1_air - math.log10(nd)) / row.m1)
    return fp.BiLinearEnduranceCurve(sd, Nc=nd, Nd=nd, m1=row.m1, m2=row.m2)


def fatpack_damage(curve, ranges, counts) -> float:
    ranges = np.asarray(ranges, dtype=float)
    counts = np.asarray(counts, dtype=float)
    keep = ranges > 0
    return float(np.sum(counts[keep] / curve.get_endurance(ranges[keep])))


def ours_damage(detail: str, ranges, counts) -> float:
    import pandas as pd

    from digitalmodel.fatigue.damage import miner_damage
    from digitalmodel.fatigue.sn_curves import get_sn_curve

    hist = pd.DataFrame({"stress_range": np.asarray(ranges, float), "cycles": np.asarray(counts, float)})
    hist = hist[hist["stress_range"] > 0]
    return float(miner_damage(hist, get_sn_curve(detail, "air"))["damage"].sum())


@dataclass
class Row:
    case: str
    quantity: str
    digitalmodel: float
    fatpack: float
    rel_diff: float
    t_ours_ms: float | None = None
    t_fatpack_ms: float | None = None


def _rel(a: float, b: float) -> float:
    return abs(b - a) / abs(a) if a else float("nan")


def _timed(fn, repeat: int = 3):
    best, out = math.inf, None
    for _ in range(repeat):
        t0 = time.perf_counter()
        out = fn()
        best = min(best, time.perf_counter() - t0)
    return out, best * 1e3


def broadband_signal(n: int = 100_000, seed: int = 10, scale: float = 20.0) -> np.ndarray:
    """Seeded Gaussian stress history (MPa), mean 0, standard deviation ``scale``."""
    return np.random.default_rng(seed).normal(size=n) * scale


def run_pilot() -> list[Row]:
    fp = _fatpack()
    from digitalmodel.fatigue.rainflow import rainflow_count

    rows: list[Row] = []

    # Case 1: pinned hand value, tests/fatigue/test_c203_variable_amplitude.py:
    # 1e7 cycles at 46 MPa on E air, D = 1e7 / (10^15.350 / 46^5) = 0.920003.
    d_hand = 1e7 / (10**15.350 / 46.0**5)
    d_ours = ours_damage("E", [46.0], [1e7])
    d_fp = fatpack_damage(dnv_c203_air_curve("E"), [46.0], [1e7])
    rows.append(Row("E air, 1e7 x 46 MPa (hand 0.920003)", "Miner D", d_ours, d_fp, _rel(d_ours, d_fp)))
    rows.append(Row("E air, 1e7 x 46 MPa (hand 0.920003)", "hand vs fatpack", d_hand, d_fp, _rel(d_hand, d_fp)))

    # Case 2: D air at 100 MPa, N = 10^12.164 / 100^3 = 1,458,814 cycles.
    n_ours = 1.0 / ours_damage("D", [100.0], [1.0])
    n_fp = float(dnv_c203_air_curve("D").get_endurance(100.0))
    rows.append(Row("D air, 100 MPa (hand 1,458,814)", "allowable N", n_ours, n_fp, _rel(n_ours, n_fp)))

    # Case 3: ASTM E1049 Fig. 6 history, CONTRACT_EXACT (hand table).
    sig = np.asarray(CONTRACT_EXACT["signal"], dtype=float)
    cc = fatpack_cycle_count(sig)
    viol = check_exact_distribution(cc, CONTRACT_EXACT["expected"]) + check_counting_contract(
        cc, sig, ResidualPolicy.RETAIN
    )
    df = rainflow_count(sig)
    n_ours, n_fp = float(df["cycles"].sum()), float(cc.counts.sum())
    rows.append(Row("ASTM Fig. 6 history", f"sum of cycles ({len(viol)} contract violations)",
                    n_ours, n_fp, _rel(n_ours, n_fp)))

    # Case 4: seeded broadband history, D air, 1e5 samples.
    y = broadband_signal()
    df, t_ours_count = _timed(lambda: rainflow_count(y))
    cc, t_fp_count = _timed(lambda: fatpack_cycle_count(y))
    d_ours = ours_damage("D", df["stress_range"], df["cycles"])
    d_fp = fatpack_damage(dnv_c203_air_curve("D"), cc.ranges, cc.counts)
    rows.append(Row("broadband 1e5 pts, D air", "cycle count", float(df["cycles"].sum()),
                    float(cc.counts.sum()), _rel(float(df["cycles"].sum()), float(cc.counts.sum())),
                    t_ours_count, t_fp_count))
    d_mixed = ours_damage("D", cc.ranges, cc.counts)
    rows.append(Row("broadband 1e5 pts, D air", "Miner D, fatpack counts on digitalmodel curve",
                    d_ours, d_mixed, _rel(d_ours, d_mixed)))
    rows.append(Row("broadband 1e5 pts, D air", "Miner D (exact reversals, half residue)",
                    d_ours, d_fp, _rel(d_ours, d_fp)))
    s_k64 = fp.find_rainflow_ranges(y)  # default: 64 classes, residue closed as full cycles
    d_k64 = fatpack_damage(dnv_c203_air_curve("D"), s_k64, np.ones_like(s_k64))
    rows.append(Row("broadband 1e5 pts, D air", "Miner D (fatpack default k=64, full residue)",
                    d_ours, d_k64, _rel(d_ours, d_k64)))
    return rows


def to_markdown(rows: list[Row]) -> str:
    out = ["| Case | Quantity | digitalmodel | fatpack | Rel. diff | t ours (ms) | t fatpack (ms) |",
           "|---|---|---:|---:|---:|---:|---:|"]
    for r in rows:
        t1 = f"{r.t_ours_ms:.1f}" if r.t_ours_ms is not None else ""
        t2 = f"{r.t_fatpack_ms:.1f}" if r.t_fatpack_ms is not None else ""
        out.append(f"| {r.case} | {r.quantity} | {r.digitalmodel:.6g} | {r.fatpack:.6g} | {r.rel_diff:.2e} | {t1} | {t2} |")
    return "\n".join(out)


def main(argv: list[str] | None = None) -> int:
    argv = sys.argv[1:] if argv is None else argv
    try:
        fp = _fatpack()
    except ImportError:
        print("fatpack is not installed; the pilot is optional. See the module docstring.")
        return 0
    rows = run_pilot()
    print(f"fatpack {fp.__version__}")
    if "--json" in argv:
        print(json.dumps([asdict(r) for r in rows], indent=2))
    else:
        print(to_markdown(rows))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
