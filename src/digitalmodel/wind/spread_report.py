"""Tables, CSV files and figures of the phase 3 wind pages (issue #4974).

``python -m digitalmodel.wind.spread_report`` recalculates the spread study and
the 1 m2 lookup table, rewrites the generated blocks of
``docs/domains/wind/spread-study.md`` and ``docs/domains/wind/verification-lookup.md``,
and writes the CSV files and figures next to them.
"""

from __future__ import annotations

import argparse
import csv
from pathlib import Path

from digitalmodel._output_paths import validate_output_paths
from digitalmodel.wind import spread as sp
from digitalmodel.wind.benchmark_report import _markdown, _style, render
from digitalmodel.wind.sources import Register, load_register

DOCS = Path("docs/domains/wind")
SPREAD_PAGE = DOCS / "spread-study.md"
LOOKUP_PAGE = DOCS / "verification-lookup.md"
FIGURES = "figures"
LOOKUP_CSV = "wind-force-1m2-lookup.csv"
REFERENCE_SPEED = 30.0  #: m/s, for the kN column of the lookup table
INK, MUTED, GRID, BLUE = "#191919", "#666666", "#dddddd", "#257de0"
#: model label -> (colour, marker); fixed order, validated as a categorical set on white
MODEL_STYLE = {"Durst curve": ("#257de0", "o"), "Froya, DNV": ("#f47230", "s"), "Froya, API": ("#00b894", "^")}
_PERIOD = {3.0: "3 s", 5.0: "5 s", 15.0: "15 s", 30.0: "30 s", 60.0: "1 min", 600.0: "10 min", 3600.0: "1 h"}


def _kn(value: float) -> str:
    return f"{value:.0f}" if value >= 100 else f"{value:.1f}"


def _range(low: float, high: float) -> str:
    a, b = f"{low:.2f}", f"{high:.2f}"
    return a if a == b else f"{a} to {b}"


def summary_table(results: dict[str, sp.SpreadResult]) -> str:
    rows = []
    for r in results.values():
        inset = r.in_setting
        rows.append([r.structure.title, str(len(r.runs)), _kn(r.minimum()), _kn(r.median()), _kn(r.maximum()),
                     f"{r.ratio:.2f}",
                     f"{_kn(r.minimum(inset))} / {_kn(r.median(inset))} / {_kn(r.maximum(inset))}",
                     f"{r.largest_jump} ({100 * r.shares[r.largest_jump]:.0f} %)"])
    return _markdown(["Structure", "Runs", "Min (kN)", "Median (kN)", "Max (kN)", "Max/min",
                      "Models in their own setting: min / median / max (kN)", "Largest jump (share)"], rows)


def force_matrix(result: sp.SpreadResult) -> str:
    """Code basis x averaging model; ``*`` marks the phase 2 pairing, ``†`` a model outside its setting."""
    models = list(dict.fromkeys(run.model for run in result.runs))
    rows = []
    for code in dict.fromkeys(run.code for run in result.runs):
        runs = {run.model: run for run in result.runs if run.code == code}
        first = next(iter(runs.values()))
        cells = [f"{_kn(runs[m].force_kN)}{'*' if runs[m].native else ''}{'' if runs[m].in_setting else ' †'}"
                 for m in models]
        rows.append([code, _PERIOD.get(first.period_s, f"{first.period_s:g} s"), *cells])
    return _markdown(["Code basis", "Averaging period", *(f"{m} (kN)" for m in models)], rows)


def step_table(result: sp.SpreadResult) -> str:
    shares = result.shares
    rows = []
    for step in sp.STEPS:
        low, high = result.step_range(step)
        share = 100 * shares[step] + 0.0
        rows.append([step.capitalize(), f"{low:.2f}", f"{high:.2f}", f"{high / low:.2f}",
                     f"{result.highest.multipliers[step]:.2f}", f"{result.lowest.multipliers[step]:.2f}",
                     f"{share:.0f} %".replace("-0 %", "0 %")])
    hi, lo = result.highest, result.lowest
    return _markdown(["Step", "Lowest multiplier", "Highest multiplier", "Range (max/min)",
                      f"Highest run: {hi.code}, {hi.model}", f"Lowest run: {lo.code}, {lo.model}",
                      "Share of the max/min gap"], rows)


def factor_range_table(results: dict[str, sp.SpreadResult]) -> str:
    """Range of each step multiplier over every run of every structure."""
    rows = []
    for step in sp.STEPS:
        cells = []
        for r in results.values():
            low, high = r.step_range(step)
            cells.append(_range(low, high))
        rows.append([step.capitalize(), *cells])
    return _markdown(["Step", *(r.structure.title for r in results.values())], rows)


def lookup_rows(reg: Register) -> list[dict[str, object]]:
    q = 0.5 * sp.RHO0 * REFERENCE_SPEED**2 / 1e3
    reference = sp.lookup_table(reg, speeds=(REFERENCE_SPEED,))
    return [{"code": row.code, "setting": row.setting, "stated_period": row.stated,
             "K_min": row.k_min, "K_max": row.k_max,
             f"F_min_kN_at_{REFERENCE_SPEED:g}_m_s": ref.k_min * q,
             f"F_max_kN_at_{REFERENCE_SPEED:g}_m_s": ref.k_max * q,
             "models": "; ".join(row.models), "basis": row.note} for row, ref in zip(sp.lookup_table(reg), reference, strict=True)]


def expanded_lookup_rows(reg: Register) -> list[dict[str, object]]:
    """Keep native-code ranges and append separately labelled normalized rows."""
    from digitalmodel.wind.mooring import comparison

    rows = lookup_rows(reg)
    q = 0.5 * sp.RHO0 * REFERENCE_SPEED**2
    for period in (3, 30, 60, 600, 3600):
        for row in comparison(REFERENCE_SPEED, period):
            rows.append({"code": row["code"], "setting": "normalized mooring",
                         "stated_period": f"{period} s", "K_min": row["F_N"]/q,
                         "K_max": row["F_N"]/q, "F_min_kN_at_30_m_s": row["F_N"]/1000,
                         "F_max_kN_at_30_m_s": row["F_N"]/1000,
                         "models": "Froya common hour mean; code step",
                         "basis": row["source"] + "; rho=1.225; Cf=1; A=1"})
    return rows


def lookup_table_md(reg: Register) -> str:
    rows = lookup_rows(reg)
    codes = list(dict.fromkeys((r["code"], r["setting"]) for r in rows))
    out = []
    for code, setting in codes:
        cells = []
        for period in sp.LOOKUP_PERIODS:
            r = next(x for x in rows if x["code"] == code and x["stated_period"] == period)
            lo, hi = r["K_min"], r["K_max"]
            cells.append(_range(lo, hi))
        out.append([code, setting, *cells])
    return _markdown(["Code basis", "Setting", *(f"K, wind stated as {p} mean" for p in sp.LOOKUP_PERIODS)], out)


def spread_blocks(reg: Register | None = None) -> dict[str, str]:
    reg = reg or load_register()
    results = sp.run_all(reg)
    parts = {"summary": summary_table(results), "factor_ranges": factor_range_table(results)}
    for key, result in results.items():
        parts[f"{key}_forces"] = force_matrix(result)
        parts[f"{key}_steps"] = step_table(result)
    return parts


def lookup_blocks(reg: Register | None = None) -> dict[str, str]:
    reg = reg or load_register()
    return {"lookup": lookup_table_md(reg), "factor_ranges": factor_range_table(sp.run_all(reg))}


# --------------------------------------------------------------------- figures


def spread_figure(plt, result: sp.SpreadResult, path: Path) -> None:
    """Left: force of every run by code basis and model, with min, median and max.
    Right: share of the max/min gap by step, the largest jump in blue."""
    fig, (left, right) = plt.subplots(1, 2, figsize=(13, 0.45 * len({r.code for r in result.runs}) + 3.4),
                                      layout="constrained", gridspec_kw={"width_ratios": [1.35, 1]})
    codes = list(dict.fromkeys(r.code for r in result.runs))
    models = list(dict.fromkeys(r.model for r in result.runs))
    offsets = {m: (k - (len(models) - 1) / 2) * 0.22 for k, m in enumerate(models)}
    for model in models:
        colour, marker = MODEL_STYLE[model]
        runs = [r for r in result.runs if r.model == model]
        left.scatter([r.force_kN for r in runs], [codes.index(r.code) + offsets[model] for r in runs],
                     s=70, marker=marker, color=colour, edgecolors="white", linewidths=2, zorder=3, label=model)
    for value, label, style in ((result.minimum(), "min", ":"), (result.median(), "median", "--"),
                                (result.maximum(), "max", ":")):
        left.axvline(value, color=MUTED, linewidth=1.2, linestyle=style, zorder=1)
        left.annotate(f"{label} {_kn(value)}", (value, 1.0), xycoords=("data", "axes fraction"), xytext=(3, 2),
                      textcoords="offset points", fontsize=10, color=INK, rotation=0, va="bottom")
    left.set_yticks(range(len(codes)), codes)
    left.set_ylim(len(codes) - 0.5, -0.5)
    left.grid(axis="x", color=GRID, linewidth=0.8)
    left.legend(fontsize=10, frameon=False, loc="upper left", bbox_to_anchor=(0.0, -0.13), ncol=len(models),
                title="Averaging-period model", title_fontsize=10, alignment="left")
    _style(left, "", "Wind force (kN)")
    left.set_title(f"{result.structure.title}: {len(result.runs)} runs", fontsize=13, fontweight="bold",
                   color=INK, loc="left", pad=18)

    shares = result.shares
    steps = [s for s in sp.STEPS if abs(shares[s]) > 5e-4 or s == result.largest_jump]
    values = [100 * shares[s] for s in steps]
    colours = [BLUE if s == result.largest_jump else "#b4b4b4" for s in steps]
    right.barh(range(len(steps)), values, height=0.55, color=colours)
    span = max(max(values), 0.0) - min(min(values), 0.0)
    for k, v in enumerate(values):
        right.text(v + (0.02 * span if v >= 0 else -0.02 * span), k, f"{v:.0f} %", va="center",
                   ha="left" if v >= 0 else "right", fontsize=11, color=INK)
    right.set_yticks(range(len(steps)), [s.capitalize() for s in steps])
    right.invert_yaxis()
    right.axvline(0.0, color=MUTED, linewidth=1.0)
    right.grid(axis="x", color=GRID, linewidth=0.8)
    right.set_xlim(min(min(values), 0.0) - 0.2 * span, max(max(values), 0.0) + 0.18 * span)
    _style(right, f"Largest jump: {result.largest_jump}", "Share of ln(max/min) (%)")
    right.set_title(f"Largest jump: {result.largest_jump}\nshare of the max/min gap of {result.ratio:.2f}",
                    fontsize=12, fontweight="bold", color=INK, loc="left", pad=18)
    fig.savefig(path, dpi=110)
    plt.close(fig)


def _write_csv(path: Path, rows: list[dict]) -> None:
    with open(path, "w", newline="", encoding="utf-8") as handle:
        writer = csv.DictWriter(handle, fieldnames=list(rows[0]), lineterminator="\n")
        writer.writeheader()
        for row in rows:
            writer.writerow({k: f"{v:.6g}" if isinstance(v, float) else v for k, v in row.items()})


def run_rows(result: sp.SpreadResult) -> list[dict[str, object]]:
    return [{"code": r.code, "model": r.model, "native": "" if r.native is None else r.native,
             "in_setting": r.in_setting, "period_s": r.period_s, "F_kN": r.force_kN,
             **{s.replace(" ", "_"): r.multipliers[s] for s in sp.STEPS}} for r in result.runs]


def destinations(spread_page: Path, lookup_page: Path, keys) -> list[Path]:
    """Both pages, then the run CSV and figure of each structure key, then the lookup CSV."""
    spread_page, lookup_page = Path(spread_page), Path(lookup_page)
    paths = [spread_page, lookup_page]
    for key in keys:
        target = spread_page.parent / FIGURES / f"spread-{key.replace('_', '-')}"
        paths += [target.with_suffix(".csv"), target.with_suffix(".png")]
    return [*paths, lookup_page.parent / LOOKUP_CSV]


def write(spread_page: Path = SPREAD_PAGE, lookup_page: Path = LOOKUP_PAGE) -> None:
    """Rewrite both pages and write the CSV files and figures (issue #2315).

    ``spread_page`` and ``lookup_page`` are paths (``str`` or ``os.PathLike``) of
    existing pages. Before any file is written or the figure folder is made, every
    destination is compared with every other one by resolved, case-folded name and,
    for existing files, by identity (``validate_output_paths``); a collision raises
    ``ValueError``. Both pages are also rendered before either is written, so a page
    with a missing block leaves both unchanged.
    """
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    spread_page, lookup_page = Path(spread_page), Path(lookup_page)
    reg = load_register()
    results = sp.run_all(reg)
    paths = destinations(spread_page, lookup_page, results)
    validate_output_paths(*paths)
    spread_text = render(spread_page.read_text(encoding="utf-8"), spread_blocks(reg))
    lookup_text = render(lookup_page.read_text(encoding="utf-8"), lookup_blocks(reg))
    spread_page.write_text(spread_text, encoding="utf-8")
    lookup_page.write_text(lookup_text, encoding="utf-8")
    (spread_page.parent / FIGURES).mkdir(exist_ok=True)
    for k, result in enumerate(results.values()):
        _write_csv(paths[2 + 2 * k], run_rows(result))
        spread_figure(plt, result, paths[3 + 2 * k])
    _write_csv(paths[-1], expanded_lookup_rows(reg))

if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--spread-page", type=Path, default=SPREAD_PAGE)
    parser.add_argument("--lookup-page", type=Path, default=LOOKUP_PAGE)
    args = parser.parse_args()
    write(args.spread_page, args.lookup_page)
