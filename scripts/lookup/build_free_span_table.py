#!/usr/bin/env python
"""Build the free-span (DNV-RP-F105 screening) lookup table, check it, time it, chart it.

Usage:
    python scripts/lookup/build_free_span_table.py [--out reports/lookup/free_span]
        [--docs docs/lookup/free_span] [--max-cells 150000] [--no-chart]

Writes the table (CSV, Parquet when pyarrow imports, meta JSON), the full
violation list and the tangency probe rows to ``--out`` (ignored by git), and
``summary.json`` plus the chart ``free_span_allowable_vs_current.png`` to ``--docs``.
"""

from __future__ import annotations

import argparse
import collections
import json
import math
import random
import statistics
import sys
import time
import warnings
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.lookup import check, lookup, save, spread  # noqa: E402
from digitalmodel.lookup import free_span as fs  # noqa: E402

PROBE_OD = (0.1, 0.3, 1.0)
PROBE_E = (0.0, 0.5, 1.5)


def _finite(obj):
    """Copy of ``obj`` with non-finite floats as strings, so the JSON stays strict."""
    if isinstance(obj, float) and not math.isfinite(obj):
        return str(obj)
    if isinstance(obj, dict):
        return {k: _finite(v) for k, v in obj.items()}
    if isinstance(obj, (list, tuple)):
        return [_finite(v) for v in obj]
    return obj


def _counts_by_cause(report, table):
    out = collections.defaultdict(collections.Counter)
    for v in report.violations:
        out[v.invariant][fs.classify(v, table)] += 1
    return {k: dict(c) for k, c in out.items()}


def _probe_summary(rows):
    found = [r for r in rows if math.isfinite(r["L_IL_check"]) and r["gov"] != "no_span"]
    missed = [r for r in found if r["L_IL"] > r["L_IL_check"] * (1 + fs.LIMIT_REL_TOL)]
    changed = [r for r in missed if r["L_allow"] > r["L_IL_check"] * (1 + fs.LIMIT_REL_TOL)]
    ratios = [r["U_over_tangency"] for r in missed]
    example = min(missed, key=lambda r: abs(r["U_over_tangency"] - 1.0)) if missed else None
    return {
        "rows": len(rows),
        "rows_with_in_line_window": len(found),
        "module_limit_longer_than_check": len(missed),
        "finite_module_limit_at_tangency": sum(
            r["U_over_tangency"] == 1.0 and math.isfinite(r["L_IL"]) for r in rows
        ),
        "of_which_allowable_span_changed": len(changed),
        "U_over_tangency_range_missed": [min(ratios), max(ratios)] if ratios else None,
        "example": example,
    }


def _random_points(n, seed, with_L):
    rng = random.Random(seed)
    pts = []
    for _ in range(n):
        p = {
            "od_m": 10 ** rng.uniform(-1.0, 0.0),
            "S_kN": rng.uniform(-2000.0, 2000.0),
            "e_D": rng.uniform(0.0, 1.5),
            "Uc": 10 ** rng.uniform(math.log10(0.05), math.log10(1.5)),
            "Uw": rng.uniform(0.0, 1.0),
        }
        if with_L:
            p["L_m"] = 10 ** rng.uniform(math.log10(2.0), math.log10(400.0))
        pts.append(p)
    return pts


def _time_lookups(table, output, *, with_L, n=2000, seed=105):
    """Lookup time, module call time and interpolation error of ``output`` (trusted points)."""
    pts = _random_points(n, seed, with_L)
    t0 = time.perf_counter()
    for p in pts:
        lookup(table, p, [output])
    t_lookup = (time.perf_counter() - t0) / n
    t0 = time.perf_counter()
    for p in pts:
        if with_L:
            try:
                fs.SpanNaturalFrequency(fs.span_input(**p)).compute()
            except ValueError:
                pass
        else:
            fs._module_limits.__wrapped__(p["od_m"], p["S_kN"], p["e_D"], p["Uc"], p["Uw"], "pp")
    t_direct = (time.perf_counter() - t0) / n
    cell = fs.free_span_cell if with_L else fs.allowable_cell
    errs = []
    flag_trusted = 0
    refused = []  # passed every other test, refused only by the table's length check
    for p in pts:
        lr = lookup(table, p, [output])
        if lr.checks_failed and not (lr.outside_grid or lr.flag_boundary or lr.nonfinite_mix
                                     or lr.bool_mix):
            refused.append(p)
        if not lr.trusted:
            continue
        flag_trusted += 1
        if with_L and not all(lr.flags.get(f"stable_{k}") for k in fs.BCS):
            continue  # trusted, but buckled at every corner: no frequency to compare
        v, d = lr.values[output], cell(**p)[output]
        if math.isfinite(v) and math.isfinite(d) and d > 0:
            errs.append(abs(v - d) / d)
    errs.sort()
    return {
        "output": output,
        "points": n,
        "lookup_us": t_lookup * 1e6,
        "module_call_us": t_direct * 1e6,
        "module_call": "SpanNaturalFrequency.compute, pinned-pinned" if with_L
                       else "SpanAllowableLength.limits, pinned-pinned",
        "trusted_points": flag_trusted,
        "refused_by_length_check": len(refused),
        "error_points": len(errs),
        "error_points_rule": "trusted, every support stable at every corner, finite values"
                             if with_L else "trusted, finite values",
        "rel_error_median": statistics.median(errs) if errs else None,
        "rel_error_p99_rule": "sorted errors at index int(0.99 (n - 1))",
        "rel_error_p99": errs[int(0.99 * (len(errs) - 1))] if errs else None,
        "rel_error_max": errs[-1] if errs else None,
    }


def _nearest(vals, x):
    return min(vals, key=lambda v: abs(v - x))


def _chart(table, path):
    """Allowable span against current from the allowable-span table."""
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    ax_ = table.axes
    od = _nearest(ax_["od_m"], 0.3)
    e = _nearest(ax_["e_D"], 0.5)
    xs = [10 ** (math.log10(0.05) + (math.log10(1.5) - math.log10(0.05)) * i / 200)
          for i in range(201)]
    colors = {"pp": "#1f77b4", "fp": "#2ca02c", "ff": "#d62728"}
    fig, ax = plt.subplots(figsize=(7.0, 4.2), dpi=110)
    shown = []
    for S, style in ((0.0, "-"), (-500.0, "--")):
        S = _nearest(ax_["S_kN"], S)
        shown.append(S)
        for k, c in colors.items():
            vals, lo, hi = [], [], []
            for x in xs:
                p = {"od_m": od, "S_kN": S, "e_D": e, "Uc": x, "Uw": 0.0}
                s = spread(table, p, f"L_allow_{k}", ring=1, hold=("od_m", "S_kN", "e_D", "Uw"))
                vals.append(s["value"])
                lo.append(s["min"])
                hi.append(s["max"])
            if style == "-":
                ax.fill_between(xs, lo, hi, color=c, alpha=0.15, linewidth=0)
            ax.plot(xs, vals, style, color=c, linewidth=1.5,
                    label=f"{fs.BCS[k].value}, S = {S:g} kN")
    ax.set_xlabel("current Uc, m/s (Uw = 0)")
    ax.set_ylabel("allowable span, m")
    ax.set_xscale("log")
    ax.set_yscale("log")
    ax.set_title(
        f"Free-span screening on main: OD {od:g} m, wall OD/20, e/D {e:g}\n"
        "line = estimate, band = min-max over neighbouring Uc cells (S = 0)",
        fontsize=9,
    )
    ax.legend(fontsize=7, loc="upper right", framealpha=0.95)
    ax.grid(alpha=0.3, which="both")
    fig.tight_layout()
    fig.savefig(path, dpi=110)
    plt.close(fig)
    return {"path": str(path), "od_m": od, "e_D": e, "S_kN": shown,
            "bytes": Path(path).stat().st_size}


def _grid_summary(table, report, base_axes, t_build, sizes):
    return {
        "base_axes": {k: len(v) for k, v in base_axes.items()},
        "base_cells": math.prod(len(v) for v in base_axes.values()),
        "axes": {k: len(v) for k, v in table.axes.items()},
        "cells": len(table),
        "function_calls": table.meta["function_calls"],
        "refine_passes": table.meta["refine_passes"],
        "refine_capped": table.meta["refine_capped"],
        "build_seconds": t_build,
        "file_bytes": sizes,
        "invariants_checked": len(report.checked),
        "violations": {k: n for k, n in report.counts().items() if n},
        "violations_by_cause": _counts_by_cause(report, table),
        "violating_cells": len(report.cells()),
        "governing_pp": dict(collections.Counter(r["gov_pp"] for r in table)),
    }


def _build(name, builder, invariants, base_axes, out, max_cells):
    t0 = time.perf_counter()
    table = builder(max_cells=max_cells)
    t_build = time.perf_counter() - t0
    paths = save(table, out / f"{name}_table")
    sizes = {k: Path(p).stat().st_size for k, p in paths.items()}
    report = check(table, invariants)
    (out / f"{name}_violations.json").write_text(
        json.dumps([v.__dict__ for v in report.violations], indent=0, default=str),
        encoding="utf-8",
    )
    return table, report, _grid_summary(table, report, base_axes, t_build, sizes)


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "free_span"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "free_span"))
    ap.add_argument("--max-cells", type=int, default=150_000)
    ap.add_argument("--no-chart", action="store_true")
    args = ap.parse_args(argv)
    warnings.simplefilter("ignore")
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    # Base grids alone first, so a break the refinement hides is still seen.
    base_a = check(fs.build_table(refine=False), fs.free_span_invariants())
    base_b = check(fs.build_allowable_table(refine=False), fs.allowable_invariants())

    onset, onset_report, onset_sum = _build(
        "onset", fs.build_table, fs.free_span_invariants(), fs.base_grid(), out, args.max_cells)
    onset_sum.update({
        "base_violations": {k: n for k, n in base_a.counts().items() if n},
        "axis_values": onset.axes,
        "cells_stable_pp": sum(1 for r in onset if r["stable_pp"]),
        "cells_pass_pp": sum(1 for r in onset if r["pass_pp"]),
        "cells_beyond_L_D_140": sum(1 for r in onset if r["beyond_L_D_140"]),
        "timing": _time_lookups(onset, "fn_pp", with_L=True),
    })
    del onset_report
    allow, allow_report, allow_sum = _build(
        "allowable", fs.build_allowable_table, fs.allowable_invariants(), fs.allowable_grid(),
        out, args.max_cells)
    allow_sum.update({
        "base_violations": {k: n for k, n in base_b.counts().items() if n},
        "axis_values": allow.axes,
        "timing": _time_lookups(allow, "L_allow_pp", with_L=False),
    })
    probes = fs.tangency_probes(PROBE_OD, PROBE_E)
    (out / "tangency_probes.json").write_text(json.dumps(probes, indent=0, default=str),
                                               encoding="utf-8")
    summary = {
        "function": "digitalmodel.subsea.pipeline.free_span",
        "fixed": {"wall": onset.meta["wall"], "other_inputs": onset.meta["other_inputs"],
                  "boundary_conditions": onset.meta["boundary_conditions"]},
        "cells_total": len(onset) + len(allow),
        "onset_table": onset_sum,
        "allowable_table": allow_sum,
        "tangency_probes": _probe_summary(probes),
    }
    del onset
    if not args.no_chart:
        summary["chart"] = _chart(allow, docs / "free_span_allowable_vs_current.png")
        summary["chart"]["path"] = "free_span_allowable_vs_current.png"
    summary = _finite(summary)
    (docs / "summary.json").write_text(
        json.dumps(summary, indent=1, allow_nan=False) + "\n", encoding="utf-8"
    )
    brief = {k: v for k, v in summary.items() if k not in ("onset_table", "allowable_table")}
    for k in ("onset_table", "allowable_table"):
        brief[k] = {a: b for a, b in summary[k].items() if a != "axis_values"}
    print(json.dumps(brief, indent=1))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
