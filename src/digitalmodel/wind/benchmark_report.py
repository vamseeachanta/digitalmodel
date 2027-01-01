"""Tables, CSV files and figures of ``docs/domains/wind/benchmark-structures.md``.

``python -m digitalmodel.wind.benchmark_report`` recalculates the four benchmark
cases, rewrites the generated blocks of the page between ``<!-- generated:KEY -->``
markers, and writes the CSV files and figures next to it.
"""

from __future__ import annotations

import argparse
import csv
import math
import re
from pathlib import Path

from digitalmodel._output_paths import validate_output_paths
from digitalmodel.wind import benchmarks as bm
from digitalmodel.wind.sources import Register, load_register
from digitalmodel.wind.vortex import scruton_number

PAGE = Path("docs/domains/wind/benchmark-structures.md")
FIGURES = "figures"
BLUE, ORANGE, INK, MUTED, GRID = "#257de0", "#f47230", "#191919", "#666666", "#dddddd"
_PERIOD = {3.0: "3 s", 5.0: "5 s", 30.0: "30 s", 60.0: "1 min", 600.0: "10 min", 3600.0: "1 h"}
DECREMENTS = [0.006 * 10 ** (k / 40.0) for k in range(0, 61)]  #: sweep of the cross-wind figure


def _markdown(header: list[str], rows: list[list[str]]) -> str:
    align = ["---"] + ["---:"] * (len(header) - 1)
    return "\n".join("| " + " | ".join(r) + " |" for r in [header, align, *rows])


def case_table(result: bm.CaseResult, steps: tuple[str, ...] = bm.STEPS) -> str:
    low = min(row["F_kN"] for row in result.table.rows)
    rows = [[row["basis"], _PERIOD[row["period_s"]], f"{row['F_kN']:.1f}", f"{row['F_kN'] / low:.2f}",
             *(f"{row[s]:.2f}" for s in steps)] for row in result.table.rows]
    rows.append(["**max/min**", "", "", f"**{result.ratio:.2f}**",
                 *(f"{result.step_range(s):.2f}" for s in steps)])
    rows.append(["**share of the spread**", "", "", "**100 %**",
                 *(f"{100 * result.shares[s] + 0.0:.0f} %".replace("-0 %", "0 %") for s in steps)])
    return _markdown(["Basis", "Averaging period", "Force (kN)", "Force / lowest", *(s.capitalize() for s in steps)],
                     rows)


def vortex_table(reg: Register) -> str:
    rows = [[r["basis"], _PERIOD[r["period_s"]], f"{r['U_z_m_s']:.1f}", f"{r['f_s_Hz']:.2f}",
             f"{r['U_cr_m_s']:.2f}", f"{r['Vr']:.1f}", f"{r['Sc']:.2f}", "yes" if r["lock_in"] else "no"]
            for r in bm.stack_vortex_table(reg=reg).rows]
    return _markdown(["Basis", "Averaging period", "Speed at the top (m/s)", "Shedding frequency there (Hz)",
                      "Critical speed (m/s)", "Reduced velocity", "Scruton number", "Shall be investigated"], rows)


def crosswind_table(reg: Register) -> str:
    along = next(r for r in bm.run_stack(reg=reg).table.rows if r["basis"] == "EN 1991-1-4")["M_base_kNm"]
    rows = [["Along-wind, EN 1991-1-4, at the design wind", "", "", f"{along:.0f}", "1.00"]]
    for r in bm.stack_crosswind(reg=reg):
        rows.append([f"Cross-wind, {r.approach}, at {r.critical_speed:.1f} m/s", f"{r.amplitude:.2f}",
                     f"{r.base_shear / 1e3:.0f}", f"{r.base_moment / 1e3:.0f}",
                     f"{r.base_moment / 1e3 / along:.2f}"])
    rows[0][2] = f"{next(r for r in bm.run_stack(reg=reg).table.rows if r['basis'] == 'EN 1991-1-4')['F_kN']:.0f}"
    return _markdown(["Load case", "Tip amplitude (m)", "Base shear (kN)", "Base moment (kN m)",
                      "Moment / along-wind"], rows)


def shielding_table(reg: Register) -> str:
    runs = {rule: bm.run_pipe_rack(reg=reg, shielding=rule).table.rows for rule in bm.SHIELDING_RULES}
    labels = {"none": "No shielding (kN)", "DNV Table 5-1": "DNV Table 5-1 on all planes behind the first (kN)",
              "windward plane only": "Windward plane only (kN)"}
    rows = []
    for k, row in enumerate(runs["none"]):
        none, only = row["F_kN"], runs["windward plane only"][k]["F_kN"]
        rows.append([row["basis"], *(f"{runs[rule][k]['F_kN']:.1f}" for rule in bm.SHIELDING_RULES),
                     f"{none / only:.1f}"])
    return _markdown(["Basis", *(labels[r] for r in bm.SHIELDING_RULES), "None / windward only"], rows)


def mislabel_table(reg: Register) -> str:
    table = bm.ship_mislabel_table(reg=reg)
    return _markdown(["60 kn read as", *table.columns],
                     [[str(r["60 kn read as"]), *(f"{r[c]:.2f}" for c in table.columns)] for r in table.rows])


def summary_table(results: dict[str, bm.CaseResult]) -> str:
    rows = []
    for r in results.values():
        forces = {row["basis"]: row["F_kN"] for row in r.table.rows}
        rows.append([r.title, f"{forces[r.min_basis]:.0f} ({r.min_basis})", f"{forces[r.max_basis]:.0f} ({r.max_basis})",
                     f"{r.ratio:.2f}", f"{r.governing_step} ({100 * r.shares[r.governing_step]:.0f} %)"])
    return _markdown(["Structure", "Lowest force (kN)", "Highest force (kN)", "Max/min", "Largest step (share)"], rows)


def blocks(reg: Register | None = None) -> dict[str, str]:
    reg = reg or load_register()
    results = bm.run_all(reg)
    return {
        "summary": summary_table(results),
        "stack": case_table(results["stack"], bm.STEPS[:-1]),
        "vortex": vortex_table(reg),
        "crosswind": crosswind_table(reg),
        "pipe_rack": case_table(results["pipe_rack"]),
        "shielding": shielding_table(reg),
        "ship": case_table(results["ship"], (bm.GUST,)),
        "mislabel": mislabel_table(reg),
        "topsides": case_table(results["topsides"], bm.STEPS[:-1]),
    }


def render(text: str, parts: dict[str, str]) -> str:
    """Replace each generated block; every key must be present exactly once."""
    # A second opening marker inside a match could swallow handwritten text.
    markers = re.findall(r"<!--\s*(/?)generated:([^\s]+?)\s*-->", text)
    seen = set()
    for i in range(0, len(markers), 2):
        closing, key = markers[i]
        if closing or key in seen or markers[i+1:i+2] != [("/", key)]:
            raise ValueError(f"unpaired or duplicate generated block {key!r}")
        seen.add(key)
    for key, body in parts.items():
        key = re.escape(key)
        pattern = re.compile(rf"(<!-- generated:{key} -->\n).*?(<!-- /generated:{key} -->)", re.S)
        text, count = pattern.subn(lambda m: f"{m.group(1)}{body}\n{m.group(2)}", text)
        if count != 1:
            raise ValueError(f"block {key!r} found {count} times")
    return text


# --------------------------------------------------------------------- figures


def _style(ax, title: str, xlabel: str, ylabel: str = "") -> None:
    ax.set_title(title, fontsize=13, fontweight="bold", color=INK, loc="left")
    ax.set_xlabel(xlabel, fontsize=12, fontweight="bold", color=INK)
    ax.set_ylabel(ylabel, fontsize=12, fontweight="bold", color=INK)
    ax.tick_params(labelsize=11, colors=INK, length=0)
    ax.set_axisbelow(True)
    for side in ("top", "right", "left"):
        ax.spines[side].set_visible(False)
    ax.spines["bottom"].set_color(GRID)


def _bars(ax, labels, values, fmt, colors) -> None:
    ax.barh(range(len(values)), values, height=0.55, color=colors)
    span = max(values) - min(0.0, *values)
    for k, v in enumerate(values):
        ax.text(v + math.copysign(0.02 * span, v), k, fmt(v), va="center",
                ha="left" if v >= 0 else "right", fontsize=11, color=INK)
    ax.set_yticks(range(len(labels)), labels)
    ax.invert_yaxis()
    ax.grid(axis="x", color=GRID, linewidth=0.8)
    ax.set_xlim(min(0.0, *values) - (0.22 * span if min(values) < 0 else 0.0), max(values) + 0.16 * span)


def _case_figure(plt, result: bm.CaseResult, path: Path) -> None:
    fig, (left, right) = plt.subplots(1, 2, figsize=(12, 4.2), layout="constrained")
    rows = result.table.rows
    _bars(left, [f"{r['basis']}" for r in rows], [r["F_kN"] for r in rows], lambda v: f"{v:.0f}", BLUE)
    _style(left, f"{result.title}: force by basis", "Wind force (kN)")
    steps = [s for s in bm.STEPS if any(abs(m[s] - 1.0) > 1e-9 for m in result.multipliers.values())]
    shares = [100.0 * result.shares[s] for s in steps]
    _bars(right, [s.capitalize() for s in steps], shares, lambda v: f"{v:.0f} %",
          [BLUE if v >= 0 else MUTED for v in shares])
    right.axvline(0.0, color=MUTED, linewidth=1.0)
    _style(right, f"Which step causes the spread of {result.ratio:.2f}", "Share of ln(max/min) (%)")
    fig.savefig(path, dpi=110)
    plt.close(fig)


def _ship_figure(plt, result: bm.CaseResult, reg: Register, path: Path) -> None:
    fig, (left, right) = plt.subplots(1, 2, figsize=(12, 4.2), layout="constrained")
    rows = result.table.rows
    _bars(left, [r["basis"] for r in rows], [r["F_kN"] for r in rows], lambda v: f"{v:.0f}", BLUE)
    _style(left, f"{result.title}: force by basis", "Wind force (kN)")
    ship, models = bm.MooredShip(), bm._models(reg)
    periods = [3.0 * 1200.0 ** (k / 60.0) for k in range(61)]
    for key, label, color, style in (("durst", "Durst curve (onshore)", BLUE, "-"),
                                     ("dnv", "Froya profile (offshore)", ORANGE, "--")):
        force = [(models[key].convert(ship.wind.speed, "30 s", min(t, 3600.0), 10.0) / ship.wind.speed) ** 2
                 for t in periods]
        right.plot(periods, force, style, color=color, linewidth=2, label=label)
    right.plot([30.0], [1.0], "o", color=INK, markersize=8)
    right.annotate("60 kn, 30 s mean", (30.0, 1.0), xytext=(8, 8), textcoords="offset points", fontsize=11, color=INK)
    right.set_xscale("log")
    right.set_xticks([3, 10, 30, 60, 600, 3600], ["3 s", "10 s", "30 s", "1 min", "10 min", "1 h"])
    right.minorticks_off()
    right.grid(color=GRID, linewidth=0.8)
    right.legend(fontsize=11, frameon=False)
    _style(right, "Same storm, force by averaging period", "Averaging period", "Force / force at 30 s")
    fig.savefig(path, dpi=110)
    plt.close(fig)


def crosswind_sweep(reg: Register) -> list[dict[str, float]]:
    stack = bm.Stack()
    rho = reg["loads.en1991.air_density"].require()
    out = []
    for d in DECREMENTS:
        one, two = bm.stack_crosswind(stack, reg, d)
        out.append({"log_decrement": d,
                    "scruton": scruton_number(stack.mass_per_length, d, rho, stack.diameter),
                    "M_approach_1_kNm": one.base_moment / 1e3, "M_approach_2_kNm": two.base_moment / 1e3,
                    "y_approach_1_m": one.amplitude, "y_approach_2_m": two.amplitude})
    return out


def _crosswind_figure(plt, reg: Register, along: float, path: Path) -> None:
    sweep = crosswind_sweep(reg)
    sc = [r["scruton"] for r in sweep]
    fig, ax = plt.subplots(figsize=(9, 4.8), layout="constrained")
    ax.plot(sc, [r["M_approach_1_kNm"] for r in sweep], "-", color=BLUE, linewidth=2, label="Cross-wind, approach 1")
    ax.plot(sc, [r["M_approach_2_kNm"] for r in sweep], "--", color=ORANGE, linewidth=2, label="Cross-wind, approach 2")
    ax.axhline(along, color=MUTED, linewidth=1.5, label="Along-wind at the design wind")
    here = bm.stack_crosswind(reg=reg)[0].scruton
    ax.axvline(here, color=INK, linewidth=1.0, linestyle=":")
    ax.annotate("this stack", (here, 0.02), xycoords=("data", "axes fraction"), xytext=(6, 4),
                textcoords="offset points", fontsize=11, color=INK)
    ax.set_xscale("log")
    ax.set_xticks([2, 3, 5, 10, 20, 50], ["2", "3", "5", "10", "20", "50"])
    ax.minorticks_off()
    ax.set_ylim(0, None)
    ax.grid(color=GRID, linewidth=0.8)
    ax.legend(fontsize=11, frameon=False)
    _style(ax, "Steel stack: base moment from vortex resonance, EN 1991-1-4 Annex E", "Scruton number",
           "Base moment (kN m)")
    fig.savefig(path, dpi=110)
    plt.close(fig)


def _write_csv(path: Path, rows: list[dict]) -> None:
    with open(path, "w", newline="", encoding="utf-8") as handle:
        writer = csv.DictWriter(handle, fieldnames=list(rows[0]), lineterminator="\n")
        writer.writeheader()
        for row in rows:
            writer.writerow({k: f"{v:.6g}" if isinstance(v, float) else v for k, v in row.items()})


CROSSWIND = "benchmark-stack-crosswind"


def destinations(page: Path, keys) -> list[Path]:
    """The page, the CSV and figure of each case key, then the cross-wind CSV and figure."""
    page = Path(page)
    folder = page.parent / FIGURES
    paths = [page]
    for stem in [*(f"benchmark-{key.replace('_', '-')}" for key in keys), CROSSWIND]:
        paths += [(folder / stem).with_suffix(".csv"), (folder / stem).with_suffix(".png")]
    return paths


def write(page: Path = PAGE) -> None:
    """Rewrite the page and write the CSV files and figures (issue #2315).

    ``page`` is the path (``str`` or ``os.PathLike``) of an existing page. Before
    any file is written or the figure folder is made, the page and every output are
    compared by resolved, case-folded name and, for existing files, by identity
    (``validate_output_paths``); a collision raises ``ValueError``.
    """
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    page = Path(page)
    reg = load_register()
    results = bm.run_all(reg)
    paths = destinations(page, results)
    validate_output_paths(*paths)
    page.write_text(render(page.read_text(encoding="utf-8"), blocks(reg)), encoding="utf-8")
    (page.parent / FIGURES).mkdir(exist_ok=True)
    for k, (key, result) in enumerate(results.items()):
        csv_path, png_path = paths[1 + 2 * k], paths[2 + 2 * k]
        _write_csv(csv_path, [dict(r) for r in result.table.rows])
        if key == "ship":
            _ship_figure(plt, result, reg, png_path)
        else:
            _case_figure(plt, result, png_path)
    along = next(r for r in results["stack"].table.rows if r["basis"] == "EN 1991-1-4")["M_base_kNm"]
    _write_csv(paths[-2], crosswind_sweep(reg))
    _crosswind_figure(plt, reg, along, paths[-1])

if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--page", type=Path, default=PAGE)
    write(parser.parse_args().page)
