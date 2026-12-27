# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
# ABOUTME: Matched cases for pilot P15: fatpack (ISC) and digitalmodel.fatigue compute
# ABOUTME: the same rainflow counts, S-N endurances and Miner sums from the same input.
"""fatpack matched cases (pilot P15): rainflow, DNV-RP-C203 S-N and Miner sums.

fatpack (https://github.com/Gunnstein/fatpack, ISC licence, PyPI ``fatpack``)
is optional. It is not a dependency of digitalmodel. Run with::

    uv run --no-project --python 3.12 --no-sources \
        --with 'assetutilities @ git+https://github.com/vamseeachanta/assetutilities.git@v0.2.1' \
        --with 'wkhtmltopdf==0.2' --with-editable '.[test]' --with fatpack==1.3.0 \
        python scripts/oss_pilots/fatpack_matched_cases.py [--timing] [--long N]

Independence. The fatpack side uses its own rainflow kernel
(``fatpack.find_rainflow_cycles``) on turning points found by
:func:`exact_reversals` below, which is written here and shares no code with
``digitalmodel``. fatpack's own ``find_reversals`` always classifies the signal
into ``k`` load classes, so it cannot give exact ranges; it is used only for
the "fatpack default" rows.

Hand references. :func:`astm_three_point_rows` is a third counter, also
written here: the ASTM E1049-85 Sec. 5.4.4 three-point rule on the same
reversals, residue as half cycles. It gives the hand Miner sums for the
broadband cases (:func:`hand_miner`, tabulated segments).

Conventions. ``digitalmodel.fatigue.rainflow_count`` counts closed loops as
full cycles and the residue as half cycles (ASTM E1049-85 Sec. 5.4.4).
:func:`fatpack_exact` does the same with fatpack's kernel. fatpack's default
``find_rainflow_ranges`` classifies into ``k`` classes (default 5000 since
fatpack 1.0, 64 before) and closes the residue as full cycles (repeated
history); that convention is reported separately.

S-N curves. DNV-RP-C203 (2011) Tables 2-1 (in air), 2-2 (seawater with
cathodic protection) and 2-3 (free corrosion), values from
``digitalmodel.fatigue.c203_sn_tables``. The fatpack curve keeps the first
segment (log a1, m1) and the tabulated knee cycles; its second segment is
rebuilt from the knee, not from the tabulated log a2.

Units: MPa and cycles.
"""

from __future__ import annotations

import json
import math
import sys
import time
from dataclasses import asdict, dataclass

import numpy as np

from digitalmodel.common import validate
from digitalmodel.fatigue import c203_sn_tables as c203

FATPACK_VERSION_TESTED = "1.3.0"

#: ASTM E1049-85 (Reapproved 2017) Fig. 6 history and its Sec. 5.4.4 table,
#: range -> cycles. Hand count shown in the report.
ASTM_FIG6 = [-2.0, 1.0, -3.0, 5.0, -1.0, 3.0, -4.0, 4.0, -2.0]
ASTM_FIG6_TABLE = {3.0: 0.5, 4.0: 1.5, 6.0: 0.5, 8.0: 1.0, 9.0: 0.5}

#: Pathological histories and their hand counts ((range, mean) -> cycles).
#: constant, one point: no reversal, so no range to count.
#: two points (0, 10): one half cycle, range 10, mean (0 + 10) / 2 = 5.
#: monotonic 0..9: one half cycle, range 9, mean (0 + 9) / 2 = 4.5.
#: plateau [0, 5, 5, 5, -3, -3, 2, 2]: reversals 0, 5, -3, 2; no closed loop;
#: halves (5, 2.5), (8, 1) and (5, -0.5). The two range-5 halves have
#: different means and stay separate.
PATHOLOGICAL = {
    "constant (10 x 5.0)": ([5.0] * 10, {}),
    "one point": ([3.0], {}),
    "two points (0, 10)": ([0.0, 10.0], {(10.0, 5.0): 0.5}),
    "monotonic 0..9": ([float(i) for i in range(10)], {(9.0, 4.5): 0.5}),
    "plateaus": ([0.0, 5.0, 5.0, 5.0, -3.0, -3.0, 2.0, 2.0],
                 {(5.0, -0.5): 0.5, (5.0, 2.5): 0.5, (8.0, 1.0): 0.5}),
    "empty": ([], {}),
}


def _fatpack():
    import fatpack  # optional; ImportError reaches the caller

    return fatpack


# ---------------------------------------------------------------------------
# Counting
# ---------------------------------------------------------------------------


def exact_reversals(y) -> np.ndarray:
    """Turning points of ``y`` with both end points; plateaus collapse to one point.

    Written independently of ``digitalmodel``; refuses non-finite input.
    """
    y = np.asarray(y, dtype=float).ravel()
    if not np.all(np.isfinite(y)):
        raise ValueError("history must be finite")
    if y.size == 0:
        return y
    keep = np.concatenate(([True], np.diff(y) != 0))
    y = y[keep]
    if y.size < 3:
        return y if y.size == 2 else y[:0]  # one distinct value: no reversal
    d = np.sign(np.diff(y))
    turn = np.concatenate(([True], d[1:] != d[:-1], [True]))
    return y[turn]


def fatpack_exact(y) -> list[tuple[float, float, float]]:
    """(range, mean, count) rows from fatpack's kernel; residue as half cycles.

    With fewer than two reversals (empty, one point, constant) this adapter
    returns no cycle before calling fatpack; those rows credit the adapter,
    not fatpack's kernel.
    """
    fp = _fatpack()
    rev = exact_reversals(y)
    if rev.size < 2:
        return []
    cycles, residue = fp.find_rainflow_cycles(rev)
    cycles = np.asarray(cycles, dtype=float).reshape(-1, 2)
    rows = [(abs(b - a), (a + b) / 2.0, 1.0) for a, b in cycles]
    rows += [(abs(b - a), (a + b) / 2.0, 0.5) for a, b in zip(residue[:-1], residue[1:])]
    return rows


def astm_three_point_rows(y) -> list[tuple[float, float, float]]:
    """Independent hand count: ASTM E1049-85 Sec. 5.4.4 three-point rule.

    X is the newest range, Y the one before it. X < Y: read on. X >= Y and Y
    holds the start point: Y is a half cycle, drop the start point. Otherwise
    Y is a full cycle, drop both its points. The residue gives half cycles.
    """
    pts: list[float] = []
    rows: list[tuple[float, float, float]] = []
    for v in exact_reversals(y).tolist():
        pts.append(v)
        while len(pts) >= 3:
            x, yr = abs(pts[-1] - pts[-2]), abs(pts[-2] - pts[-3])
            if x < yr:
                break
            a, b = pts[-3], pts[-2]
            if len(pts) == 3:
                rows.append((yr, (a + b) / 2.0, 0.5))
                pts.pop(0)
            else:
                rows.append((yr, (a + b) / 2.0, 1.0))
                del pts[-3:-1]
    rows += [(abs(b - a), (a + b) / 2.0, 0.5) for a, b in zip(pts[:-1], pts[1:])]
    return rows


def fatpack_exact_full_residue(y) -> np.ndarray:
    """Ranges with the residue closed on itself (repeated history), exact reversals."""
    fp = _fatpack()
    rev = exact_reversals(y)
    if rev.size < 2:
        return np.array([])
    cycles, residue = fp.find_rainflow_cycles(rev)
    out = [np.abs(np.diff(np.asarray(cycles, float).reshape(-1, 2), axis=1)).ravel()]
    if residue.size >= 2:
        c2, _ = fp.find_rainflow_cycles(fp.concatenate_reversals(residue, residue))
        out.append(np.abs(np.diff(np.asarray(c2, float).reshape(-1, 2), axis=1)).ravel())
    return np.concatenate(out)


def ours_rows(y) -> list[tuple[float, float, float]]:
    from digitalmodel.fatigue.rainflow import rainflow_count

    df = rainflow_count(np.asarray(y, dtype=float))
    return list(zip(df["stress_range"].astype(float), df["mean_stress"].astype(float),
                    df["cycles"].astype(float)))


def table(rows, decimals: int = 9) -> dict[float, float]:
    """Aggregate (range, mean, count) rows to range -> total cycles."""
    out: dict[float, float] = {}
    for r, _m, n in rows:
        key = round(float(r), decimals)
        out[key] = out.get(key, 0.0) + float(n)
    return dict(sorted(out.items()))


def table_with_means(rows, decimals: int = 9) -> dict[tuple[float, float], float]:
    out: dict[tuple[float, float], float] = {}
    for r, m, n in rows:
        key = (round(float(r), decimals), round(float(m), decimals))
        out[key] = out.get(key, 0.0) + float(n)
    return dict(sorted(out.items()))


def tables_equal(a: dict, b: dict) -> bool:
    return a.keys() == b.keys() and all(math.isclose(a[k], b[k], abs_tol=1e-12) for k in a)


# ---------------------------------------------------------------------------
# Histories
# ---------------------------------------------------------------------------


def gaussian(n: int, seed: int, sd: float = 20.0) -> np.ndarray:
    return np.random.default_rng(seed).normal(size=n) * sd


def random_histories() -> dict[str, np.ndarray]:
    """Seeded histories in MPa."""
    t = np.arange(20_000) * 0.05
    rng = np.random.default_rng(7)
    return {
        "gaussian 1e3, seed 1": gaussian(1_000, 1),
        "gaussian 1e4, seed 2": gaussian(10_000, 2),
        "gaussian 1e5, seed 10": gaussian(100_000, 10),
        "uniform 1e4, seed 3": np.random.default_rng(3).uniform(-50, 50, 10_000),
        "integer-valued 1e4 (ties), seed 4": np.random.default_rng(4).integers(-5, 6, 10_000).astype(float),
        "sine 0.1 Hz + noise 2e4, seed 7": 40 * np.sin(2 * np.pi * 0.1 * t) + rng.normal(size=t.size) * 5,
        "random walk 1e4, seed 5": np.cumsum(np.random.default_rng(5).normal(size=10_000)),
        "alternating +-1, 1000 pts": np.tile([1.0, -1.0], 500),
    }


# ---------------------------------------------------------------------------
# S-N curves and damage
# ---------------------------------------------------------------------------

ENVIRONMENTS = ("air", "seawater_cp", "free_corrosion")


def _first_segment(detail: str, env: str) -> tuple[float, float, float]:
    """(log a1, m1, knee cycles) for ``env``; knee is inf for free corrosion."""
    if env == "free_corrosion":
        return c203.FREE_CORROSION[detail].log_a, c203.M_FREE_CORROSION, math.inf
    row = c203.BILINEAR[detail]
    if env == "air":
        return row.log_a1_air, row.m1, c203.N_KNEE_AIR
    if env == "seawater_cp":
        return row.log_a1_cp, row.m1, c203.N_KNEE_SEAWATER_CP
    raise ValueError(env)


def hand_endurance(detail: str, env: str, s: float) -> float:
    """N from the tabulated segments: first segment while N <= knee, else second."""
    log_a1, m1, nd = _first_segment(detail, env)
    n1 = 10 ** (log_a1 - m1 * math.log10(s))
    if n1 <= nd:
        return n1
    row = c203.BILINEAR[detail]
    return 10 ** (row.log_a2 - row.m2 * math.log10(s))


def hand_miner(detail: str, env: str, ranges, counts) -> float:
    """Miner sum on the tabulated segments (:func:`hand_endurance`); zero ranges skipped."""
    return float(sum(float(n) / hand_endurance(detail, env, float(r))
                     for r, n in zip(ranges, counts) if float(r) > 0))


def fatpack_curve(detail: str, env: str):
    fp = _fatpack()
    log_a1, m1, nd = _first_segment(detail, env)
    if env == "free_corrosion":
        nc = 1e7
        return fp.LinearEnduranceCurve(10 ** ((log_a1 - math.log10(nc)) / m1), m=m1, Nc=nc)
    sd = 10 ** ((log_a1 - math.log10(nd)) / m1)
    return fp.BiLinearEnduranceCurve(sd, Nc=nd, Nd=nd, m1=m1, m2=c203.BILINEAR[detail].m2)


def ours_endurance(detail: str, env: str, s) -> np.ndarray:
    from digitalmodel.fatigue.sn_curves import get_sn_curve

    return np.asarray(get_sn_curve(detail, env).cycles(np.atleast_1d(np.asarray(s, float))), float)


def ours_miner(detail: str, env: str, ranges, counts) -> float:
    import pandas as pd

    from digitalmodel.fatigue.damage import miner_damage
    from digitalmodel.fatigue.sn_curves import get_sn_curve

    hist = pd.DataFrame({"stress_range": np.asarray(ranges, float), "cycles": np.asarray(counts, float)})
    hist = hist[hist["stress_range"] > 0]
    return float(miner_damage(hist, get_sn_curve(detail, env)).attrs["total_damage"])


def fatpack_miner(detail: str, env: str, ranges, counts) -> float:
    s = np.column_stack((np.asarray(ranges, float), np.asarray(counts, float)))
    s = s[s[:, 0] > 0]
    return float(fatpack_curve(detail, env).find_miner_sum(s))


def stress_grid(detail: str, env: str) -> np.ndarray:
    """Stress ranges spanning both segments: 0.5x to 5x the anchor stress.

    The anchor is where the first segment, extended where needed, reaches
    1e7 cycles. In air that is the knee stress. With cathodic protection the
    knee is at 1e6 cycles, so the anchor lies on the extrapolated first
    segment: F with CP 10^((11.455 - 7) / 3) = 30.549 MPa, against
    41.515 MPa on the curve at 1e7 cycles and 65.816 MPa at the knee. The
    grid crosses the knee in both bilinear environments (knee at 2.154 x the
    anchor with CP for m1 = 3, 1.778 x for m1 = 4); free corrosion has no knee.
    """
    log_a1, m1, _ = _first_segment(detail, env)
    s7 = 10 ** ((log_a1 - 7.0) / m1)
    return s7 * np.array([0.5, 0.8, 0.95, 1.05, 1.5, 2.0, 3.0, 5.0])


#: Miner hand case: three blocks on class D in air (MPa, cycles).
#: 2e5 x 120 MPa, 1e6 x 60 MPa: first segment, N = 10^12.164 / S^3.
#: 5e7 x 30 MPa: below the 52.63 MPa fatigue limit, N = 10^15.606 / 30^5.
#: Terms 0.236904731 + 0.148065457 + 0.301006780 = 0.685976968.
MINER_HAND_BLOCKS = ((120.0, 2e5), (60.0, 1e6), (30.0, 5e7))


def miner_hand_d_air() -> float:
    a1, a2 = 10**12.164, 10**15.606
    return 2e5 * 120.0**3 / a1 + 1e6 * 60.0**3 / a1 + 5e7 * 30.0**5 / a2


# ---------------------------------------------------------------------------
# Report rows
# ---------------------------------------------------------------------------


@dataclass
class Row:
    group: str
    case: str
    quantity: str
    reference: str
    digitalmodel: str
    fatpack: str
    agree: bool
    note: str = ""


def _fmt_table(t: dict) -> str:
    return ", ".join(f"{k:g}: {v:g}" for k, v in t.items()) or "none"


def _fmt_means(t: dict) -> str:
    return ", ".join(f"({r:g}, {m:g}): {v:g}" for (r, m), v in t.items()) or "none"


def astm_contract_table() -> dict[tuple[float, float], float]:
    """(range, mean) -> cycles from ``counting_contract.CONTRACT_EXACT`` (hand-derived literals)."""
    from digitalmodel.fatigue.counting_contract import CONTRACT_EXACT

    assert list(CONTRACT_EXACT["signal"]) == ASTM_FIG6
    return table_with_means(CONTRACT_EXACT["expected"])


def counting_rows() -> list[Row]:
    rows: list[Row] = []
    ref = astm_contract_table()
    ours = table_with_means(ours_rows(ASTM_FIG6))
    theirs = table_with_means(fatpack_exact(ASTM_FIG6))
    rows.append(Row("counting", "ASTM E1049 Fig. 6", "(range, mean): cycles", _fmt_means(ref),
                    _fmt_means(ours), _fmt_means(theirs),
                    tables_equal(ours, ref) and tables_equal(theirs, ref)))
    fp = _fatpack()
    for name, y in random_histories().items():
        a, b = ours_rows(y), fatpack_exact(y)
        ta, tb = table_with_means(a), table_with_means(b)
        same = tables_equal(ta, tb)
        ca, cb = sum(r[2] for r in a), sum(r[2] for r in b)
        rows.append(Row("counting", name, "cycles; (range, mean, count) table", "",
                        f"{ca:g}", f"{cb:g}", same, "tables identical" if same else "tables differ"))
    for name, (y, hand) in PATHOLOGICAL.items():
        try:
            ta = table_with_means(ours_rows(y))
            sa = _fmt_means(ta)
        except ValueError as exc:
            ta, sa = None, f"ValueError: {exc}"
        tb = table_with_means(fatpack_exact(y))
        adapter = exact_reversals(y).size < 2
        ok_a = ta is not None and tables_equal(ta, hand)
        ok_b = tables_equal(tb, hand)
        note = "" if ok_a else "digitalmodel differs from the hand count"
        same = ta is not None and tables_equal(ta, tb)
        note = note if ok_b else note + "; fatpack differs from the hand count"
        if adapter:
            note = "; ".join(x for x in (note, "fatpack side: the adapter returns no cycle "
                                         "before fatpack's kernel is called") if x)
        rows.append(Row("pathological", name, "(range, mean): cycles", _fmt_means(hand), sa, _fmt_means(tb),
                        same, note))
    for name, y in {"NaN inside": [0.0, 5.0, float("nan"), -3.0, 2.0],
                    "inf inside": [0.0, float("inf"), 1.0]}.items():
        try:
            ours_rows(y)
            sa = "counted"
        except ValueError as exc:
            sa = f"ValueError ({exc})"
        with np.errstate(invalid="ignore"):  # find_reversals turns inf into NaN
            try:
                sb = ", ".join(f"{v:g}" for v in fp.find_rainflow_ranges(np.asarray(y)))
            except ValueError as exc:
                sb = f"ValueError ({exc})"
            rev = fp.find_reversals(np.asarray(y))[0]
        rows.append(Row("pathological", name, "refusal", "refuse non-finite input", sa,
                        f"find_rainflow_ranges: {sb}; find_reversals returns {list(rev)}",
                        sa.startswith("ValueError") and sb.startswith("ValueError"),
                        "both refuse; fatpack find_reversals returns NaN reversals without an error"))
    return rows


#: Relative tolerance for "digitalmodel and fatpack agree" on S-N and Miner values.
AGREE_RTOL = 1e-9


def sn_rows() -> list[Row]:
    """One row per class and environment: endurance on :func:`stress_grid`."""
    rows: list[Row] = []
    for env in ENVIRONMENTS:
        for detail in c203.CLASSES:
            s = stress_grid(detail, env)
            hand = np.array([hand_endurance(detail, env, v) for v in s])
            ours = ours_endurance(detail, env, s)
            fpn = np.asarray(fatpack_curve(detail, env).get_endurance(s), float)
            ro, rf = ours / hand - 1, fpn / hand - 1
            same = bool(np.all(np.abs(ours / fpn - 1) <= AGREE_RTOL))
            rows.append(Row("S-N", f"{detail} {env}", "difference N / N_hand - 1 (min, max)",
                            "tabulated segments",
                            f"{ro.min():+.3e}, {ro.max():+.3e}", f"{rf.min():+.3e}, {rf.max():+.3e}",
                            same, "" if same else "curve convention at the knee (#5433)"))
    return rows


#: Broadband Miner cases (class, environment).
BROADBAND_CASES = (("D", "air"), ("E", "air"), ("F", "seawater_cp"), ("F", "free_corrosion"))


def miner_rows() -> list[Row]:
    rows: list[Row] = []
    r, n = zip(*MINER_HAND_BLOCKS)
    hand = miner_hand_d_air()
    d_o, d_f = ours_miner("D", "air", r, n), fatpack_miner("D", "air", r, n)
    rows.append(Row("Miner", "D air, 3 blocks", "Miner sum", f"{hand:.6f} (hand)", f"{d_o:.6f}",
                    f"{d_f:.6f}", math.isclose(d_o, d_f, rel_tol=AGREE_RTOL),
                    f"vs hand: digitalmodel {d_o / hand - 1:+.3e}, fatpack {d_f / hand - 1:+.3e}"))
    y = gaussian(100_000, 10)
    a, b, h = ours_rows(y), fatpack_exact(y), astm_three_point_rows(y)
    ra, na = [x[0] for x in a], [x[2] for x in a]
    rb, nb = [x[0] for x in b], [x[2] for x in b]
    for detail, env in BROADBAND_CASES:
        d_h = hand_miner(detail, env, [x[0] for x in h], [x[2] for x in h])
        d_o = ours_miner(detail, env, ra, na)
        d_mixed = ours_miner(detail, env, rb, nb)
        d_f = fatpack_miner(detail, env, rb, nb)
        rows.append(Row("Miner", f"gaussian 1e5 seed 10, {detail} {env}", "Miner sum",
                        f"{d_h:.12f} (hand: three-point count, tabulated segments)",
                        f"{d_o:.12f}", f"{d_f:.12f}", math.isclose(d_o, d_f, rel_tol=AGREE_RTOL),
                        f"vs hand: digitalmodel {d_o / d_h - 1:+.5%}, fatpack {d_f / d_h - 1:+.5%}; "
                        f"fatpack counts on digitalmodel's curve {d_mixed / d_o - 1:+.1e}"))
    return rows


def timing(lengths=(10_000, 100_000, 1_000_000), repeat: int = 3, compare: bool = True) -> list[dict]:
    """Best-of-``repeat`` run times (one run above 1e6 samples).

    The timed calls discard their results. With ``compare`` the two
    (range, mean, count) tables are computed again outside the timer and
    compared; ``tables_identical`` records the outcome.
    """
    from digitalmodel.fatigue.rainflow import rainflow_count

    fp = _fatpack()
    out = []
    for n in lengths:
        y = gaussian(n, 10)
        rep = repeat if n <= 1_000_000 else 1

        def best(fn):
            t = math.inf
            for _ in range(rep):
                t0 = time.perf_counter()
                fn()
                t = min(t, time.perf_counter() - t0)
            return t

        out.append({
            "n": n,
            "digitalmodel_rainflow_count_s": best(lambda: rainflow_count(y)),
            "fatpack_exact_s": best(lambda: fatpack_exact(y)),
            "fatpack_default_k64_s": best(lambda: fp.find_rainflow_ranges(y, k=64)),
        })
        if compare:
            out[-1]["tables_identical"] = tables_equal(table_with_means(ours_rows(y)),
                                                       table_with_means(fatpack_exact(y)))
    return out


def all_rows() -> list[Row]:
    return counting_rows() + sn_rows() + miner_rows()


def astm_fatpack_default(k=None) -> tuple[np.ndarray, np.ndarray]:
    """fatpack's binned call on the ASTM history: (binned ranges, exact full-residue ranges).

    ``k`` is the number of load classes, a positive whole number (Python or
    NumPy integer, or a whole float); ``None`` (default) uses fatpack's own
    default, 5000 in fatpack 1.x and 64 in 0.8.x. Booleans, NaN, text and
    fractional values are refused.
    """
    fp = _fatpack()
    kwargs = {}
    if k is not None:
        kf = validate.positive("k", k)
        if not kf.is_integer():
            raise ValueError(f"k must be a whole number, got {k!r}")
        kwargs["k"] = int(kf)
    return (np.sort(fp.find_rainflow_ranges(np.asarray(ASTM_FIG6), **kwargs)),
            np.sort(fatpack_exact_full_residue(ASTM_FIG6)))


def registered_paths_nonfinite() -> dict[str, str]:
    """Every registered counting path on ``[0, 5, NaN, -3, 2]`` (MPa).

    Not a fatpack comparison: the pathological NaN case run on the seven
    paths of ``COUNTING_PATHS``. Expected: refusal. The ``pypi_rainflow``
    adapter calls ``rainflow.extract_cycles`` directly and still counts NaN.
    The entry point named in #5966, ``TimeSeriesComponents.count_cycles``,
    refuses non-finite input since #6086 and is tested on its own.
    """
    from digitalmodel.fatigue.counting_contract import COUNTING_PATHS

    y = np.array([0.0, 5.0, np.nan, -3.0, 2.0])
    out = {}
    for key, path in COUNTING_PATHS.items():
        try:
            cc = path.count(y)
            out[key] = "counted: " + _fmt_table(table(zip(cc.ranges, cc.ranges, cc.counts)))
        except ValueError:
            out[key] = "ValueError"
    return out


def summary(rows: list[Row]) -> str:
    return f"{sum(r.agree for r in rows)} of {len(rows)} agree"


def to_markdown(rows: list[Row]) -> str:
    out = ["| Group | Case | Quantity | Reference | digitalmodel | fatpack | Agree |",
           "|---|---|---|---|---|---|---|"]
    for r in rows:
        out.append(f"| {r.group} | {r.case} | {r.quantity} | {r.reference} | {r.digitalmodel} | "
                   f"{r.fatpack} | {'yes' if r.agree else 'no'} |")
    return "\n".join(out)


def main(argv: list[str] | None = None) -> int:
    argv = sys.argv[1:] if argv is None else argv
    try:
        fp = _fatpack()
    except ImportError:
        print("fatpack is not installed; the matched cases are optional. See the module docstring.")
        return 0
    rows = all_rows()
    print(f"fatpack {fp.__version__}; {summary(rows)}")
    binned, full = astm_fatpack_default()
    print(f"ASTM Fig. 6, fatpack default call (binned, full residue): {binned.tolist()}; "
          f"exact full residue: {full.tolist()}")
    if "--json" in argv:
        print(json.dumps([asdict(r) for r in rows], indent=2, default=str))
    else:
        print(to_markdown(rows))
        for r in rows:
            if r.note:
                print(f"- {r.case}: {r.note}")
    for key, verdict in registered_paths_nonfinite().items():
        print(f"- NaN case, path {key}: {verdict}")
    if "--timing" in argv:
        lengths = [10_000, 100_000, 1_000_000]
        if "--long" in argv:
            lengths.append(int(float(argv[argv.index("--long") + 1])))
        print(json.dumps(timing(lengths), indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
