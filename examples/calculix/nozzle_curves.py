"""Native step 10 curves for the six public NPS rows.

    python -m examples.calculix.nozzle_curves run WORKDIR OUT.json
    python -m examples.calculix.nozzle_curves plot OUT.json FIGURE.svg TABLE.md

`run` needs gmsh and ccx on PATH and solves the six sizes in parallel.
`plot` reads only the JSON and writes the figure and the Markdown table.
The allowable is a stated input (default 100 MPa), not a code value.
"""

import json
from argparse import ArgumentParser
from concurrent.futures import ProcessPoolExecutor
from pathlib import Path

from matplotlib.figure import Figure

from digitalmodel.fea.mesh_machine.catalog import PUBLIC_DIMENSIONS, PUBLIC_SOURCE
from digitalmodel.fea.mesh_machine.nozzle_curves import (
    PRESSURES_MPA,
    SizeResult,
    UtilizationCurve,
    run_size,
)
from digitalmodel.fea.mesh_machine.schema import Allowable

SERIES = {"far": "#257de0", "crown": "#f47230", "junction": "#00b894"}
TEXT, MUTED = "#191919", "#666666"


def _one(args):
    workdir, key = args
    nps, sch = key
    size = run_size(workdir / f"nps{nps}-sch{sch}", PUBLIC_DIMENSIONS[key])
    return size.to_dict()


def run(workdir: Path, out: Path) -> None:
    keys = list(PUBLIC_DIMENSIONS)
    with ProcessPoolExecutor(len(keys)) as pool:
        sizes = list(pool.map(_one, [(workdir, k) for k in keys]))
    report = {
        "source": PUBLIC_SOURCE,
        "pressures_mpa": list(PRESSURES_MPA),
        "stress_intensity": "Tresca of linearised tensors; categories not assigned",
        "sizes": sizes,
    }
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text(json.dumps(report, indent=1, allow_nan=False) + "\n", encoding="utf-8")


def _label(size):
    row = size.row
    return f"NPS {row.nps} Sch {row.schedule}"


def plot(data: Path, figure_path: Path, table_path: Path, allowable: Allowable):
    report = json.loads(data.read_text(encoding="utf-8"))
    sizes = [SizeResult.from_dict(s) for s in report["sizes"]]
    figure = Figure(figsize=(10, 6.2), layout="constrained")
    grid = figure.subplots(2, 3, sharex=True, sharey=True).ravel()
    ymax = 0.0
    rows = []
    for axes, size in zip(grid, sizes, strict=True):
        axes.set_title(_label(size), color=TEXT, fontsize=10)
        axes.grid(color="#e6e6e6", linewidth=0.8)
        axes.set_axisbelow(True)
        for side in ("top", "right"):
            axes.spines[side].set_visible(False)
        p = [pt.pressure_mpa for pt in size.points]
        if size.status != "REFERENCE_MATCH":
            axes.text(
                0.5,
                0.5,
                "not established:\njunction SCL mesh screen\n"
                + str(size.diagnostics.get("local_scl_stop_reason", "")).split(" (")[0],
                ha="center",
                va="center",
                color=MUTED,
                transform=axes.transAxes,
            )
            rows.append((size, None))
            continue
        curve = UtilizationCurve(size, allowable)
        ratios = [curve.at(x) for x in p]
        for name, color in SERIES.items():
            mb = [r[name][1] for r in ratios]
            m = [r[name][0] for r in ratios]
            axes.plot(p, mb, color=color, lw=2, marker="o", ms=4, label=f"{name} M+B")
            axes.plot(p, m, color=color, lw=2, ls="--", label=f"{name} M")
            ymax = max(ymax, *mb, *m)
        axes.axhline(1, color=MUTED, lw=1, ls=":")
        rows.append((size, curve))
    for axes in grid[3:]:
        axes.set_xlabel("Internal pressure p (MPa)", color=TEXT)
    for axes in grid[::3]:
        axes.set_ylabel(f"SI / S, S = {allowable.mpa:g} MPa", color=TEXT)
    grid[0].set_ylim(0, 1.05 * max(ymax, 1))
    qualified = [ax for ax, (_, c) in zip(grid, rows, strict=True) if c]
    handles, labels = (qualified or grid)[0].get_legend_handles_labels()
    figure.legend(handles, labels, loc="outside lower center", ncols=6, frameon=False)
    figure.suptitle(
        "Stress intensity ratio vs pressure: radial nozzles on a 1000 mm ID, "
        "10.000 mm wall shell\nNative CalculiX 2.21 at the far, crown and junction "
        "SCLs; M = membrane, M+B = membrane+bending; S is a stated input",
        fontsize=10,
        color=TEXT,
    )
    figure_path.parent.mkdir(parents=True, exist_ok=True)
    figure.savefig(figure_path)
    table_path.write_text(_table(rows, allowable), encoding="utf-8")


def _table(rows, allowable):
    s = allowable.mpa
    lines = [
        "| Size | OD (mm) | Wall (mm) | d/D | Status | Remote err (%) | "
        "SI/p far M, M+B | SI/p crown M, M+B | SI/p junction M, M+B | "
        f"Governing at 2 MPa | p at SI = S = {s:g} MPa |",
        "|---|---:|---:|---:|---|---:|---|---|---|---|---|",
    ]
    for size, curve in rows:
        row, d = size.row, size.diagnostics
        top = max(size.points, key=lambda pt: pt.pressure_mpa)
        per = {
            st.station: f"{st.membrane_si / top.pressure_mpa:.1f}, "
            f"{st.combined_si / top.pressure_mpa:.1f}"
            for st in top.stations
        }
        if curve is None:
            gov = crossing = "not established"
        else:
            name, kind, ratio = curve.governing(top.pressure_mpa)
            gov = f"{name} {kind}, {ratio:.3f}"
            worst = max(max(st.membrane_si, st.combined_si) for st in top.stations)
            p1 = s * top.pressure_mpa / worst
            low, high = curve.valid_range_mpa
            crossing = f"{p1:.3f}" if low <= p1 <= high else "outside run range"
        lines.append(
            f"| NPS {row.nps} Sch {row.schedule} | {row.od_mm:.3f} | "
            f"{row.nominal_wall_mm:.3f} | {size.validity['nozzle_od_to_shell_id']:.3f} | {size.status} | "
            f"{d.get('remote_error_max_pct', float('nan')):.2f} | {per['far']} | "
            f"{per['crown']} | {per['junction']} | {gov} | {crossing} |"
        )
    return "\n".join(lines) + "\n"


if __name__ == "__main__":
    parser = ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="command", required=True)
    a = sub.add_parser("run")
    a.add_argument("workdir", type=Path)
    a.add_argument("out", type=Path)
    b = sub.add_parser("plot")
    b.add_argument("data", type=Path)
    b.add_argument("figure", type=Path)
    b.add_argument("table", type=Path)
    b.add_argument("--allowable-mpa", type=float, default=100.0)
    args = parser.parse_args()
    if args.command == "run":
        run(args.workdir, args.out)
    else:
        stated = Allowable(
            value=args.allowable_mpa,
            unit="MPa",
            provenance="stated input for illustration, not a code allowable",
        )
        plot(args.data, args.figure, args.table, stated)
