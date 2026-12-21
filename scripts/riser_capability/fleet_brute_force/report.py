"""Summaries, spot checks, charts and the Markdown report from the fleet results table.

The committed artefacts are the result table (parquet), the CSV summaries, the
charts and the report. ``--check`` regenerates the text artefacts in memory and
fails when a committed file differs.
"""

import argparse
import json
import re
import sys

import pandas as pd

if __package__:
    from .matrix import DATA, ROOT, study
else:
    from matrix import DATA, ROOT, study

DOC = ROOT / "docs/domains/riser/fleet-brute-force-2026-12.md"
FIGURES = ROOT / "docs/domains/riser/figures"
TOOL_ORDER = [
    "drilling_riser.stackup", "drilling_riser.tensioner_capability", "drilling_riser.static_response",
    "drilling_riser.stroke", "drilling_riser.operating_envelope", "drilling_riser.operability_atlas",
    "drilling_riser.drift_off", "drilling_riser.modal_periods", "drilling_riser.open_water_tension",
    "drilling_riser.open_water_rating", "drilling_riser.open_water_periods", "drilling_riser.open_water_release",
    "riser_configuration_screen", "flexible_catenary_kernels", "subsea.catenary_riser", "viv_screening",
    "riser_fatigue", "riser_database.rig_lookup", "riser_database.config_lookup"]
STATUSES = ["pass", "fail", "computed", "escalate", "missing_input", "out_of_range", "not_implemented", "exception"]
INK, MUTED, GRID = "#191919", "#666666", "#e4e4e4"
SERIES = ["#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac"]
SEAS = {"benign": "Benign", "goa_10yr": "Gulf of America 10-yr", "goa_100yr": "Gulf of America 100-yr",
        "west_africa_swell": "West Africa swell", "brazil": "Brazil"}


def wide(table, tool):
    return table[(table.tool == tool) & table.water_depth_m.notna()].set_index("case_id")


def some(frame):
    """Refuse an empty selection: an empty chart or table row is a defect, not a result."""
    if frame.empty:
        raise ValueError("empty selection in the fleet report")
    return frame


def status_table(table):
    counts = table.groupby(["tool", "status"]).size().unstack(fill_value=0)
    return counts.reindex(index=TOOL_ORDER, columns=STATUSES, fill_value=0)


def reason_table(table):
    stopped = table[table.status.isin(STATUSES[3:])].copy()
    stopped["reason"] = stopped.reason.str.replace(r"rows? r=.*", "", regex=True)
    out = stopped.groupby(["tool", "status", "reason"]).agg(cases=("case_id", "size"),
                                                            unique_inputs=("inputs_sha256", "nunique")).reset_index()
    return out.sort_values(["cases", "tool", "reason"], ascending=[False, True, True])


def summary_table(table):
    keys = ["tool", "riser_type", "water_depth_m", "metocean", "status"]
    frame = table.assign(metocean=table.metocean.fillna(""), water_depth_m=table.water_depth_m.fillna(-1))
    frame = frame[frame.water_depth_m.isin([-1, *study()["standard_depths_m"]])]
    out = frame.groupby(keys).agg(cases=("case_id", "size"), utilisation_median=("utilisation", "median"),
                                  utilisation_max=("utilisation", "max"),
                                  comparator_error_max=("comparator_error", "max")).reset_index()
    return out.replace({"water_depth_m": {-1: None}})


def rig_table(table):
    """One row per rated rig: tension and operable offset at the rating, worst and best mud case."""
    stack = wide(table, "drilling_riser.stackup")
    stack = stack[stack.depth_basis == "rig rating"]
    envelope = wide(table, "drilling_riser.operating_envelope")
    envelope = envelope[(envelope.depth_basis == "rig rating") & (envelope.metocean == "benign")]
    rows = stack.groupby(["host_id", "host_type", "water_depth_m"])
    out = pd.DataFrame({
        "top_tension_bare_mud1680_kn": stack[(stack.buoyancy_fraction == 0) & (stack.mud_density_kg_m3 == 1680)]
        .groupby("host_id").top_tension_kn.first(),
        "top_tension_foam_mud1680_kn": stack[(stack.buoyancy_fraction > 0) & (stack.mud_density_kg_m3 == 1680)]
        .groupby("host_id").top_tension_kn.first(),
        "benign_max_operable_offset_pct_min": envelope.groupby("host_id").max_operable_offset_pct.min(),
        "benign_max_operable_offset_pct_max": envelope.groupby("host_id").max_operable_offset_pct.max()})
    names = rows.size().reset_index().drop(columns=0).set_index("host_id")
    return names.join(out).round(1).reset_index()


def findings(table):
    """Fleet-wide numbers quoted in the report, all computed from the result table."""
    static, stack = wide(table, "drilling_riser.static_response"), wide(table, "drilling_riser.stackup")
    envelope, atlas = wide(table, "drilling_riser.operating_envelope"), wide(table, "drilling_riser.operability_atlas")
    drift, rating = wide(table, "drilling_riser.drift_off"), wide(table, "drilling_riser.tensioner_capability")
    bare, foam = static.buoyancy_fraction == 0, static.buoyancy_fraction > 0
    # Revision 3 (#4860): the tool angle uses tension varying along the riser;
    # the constant mid-length tension of revision 2 is kept for comparison.
    constant = static.lower_angle_constant_tension_deg
    ratio = static.lower_angle_deg / constant
    small = constant <= 10
    passed = static.status == "pass"
    passed_constant = constant.abs() <= 2
    ship = rating.host_type == "drillship"
    semi = rating.host_type == "semi_submersible"
    total = 3600 * 4.4482216152605 * 15 / 16
    both = atlas[atlas.status.isin(["pass", "fail"])].join(envelope.status, rsuffix="_envelope")
    ran = drift[drift.status.isin(["pass", "fail"])]
    viv = table[(table.tool == "viv_screening") & table.modes_checked.notna()]
    particulars = pd.read_csv(DATA / "rigs.csv").set_index("host_id")[["moonpool_length_m", "moonpool_width_m"]]
    pool = envelope.host_id.map(particulars.notna().any(axis=1)).astype(bool)
    compared = static.drop_duplicates("inputs_sha256")
    compared = compared[compared.comparator_error.notna()]
    angle = envelope.flexjoint_utilisation[envelope.buoyancy_fraction > 0]
    full = static.utilisation.reindex(angle.index)
    return {
        "foam_pass_tool": int((angle <= 1).sum()), "foam_pass_lost": int(((angle <= 1) & (full > 1)).sum()),
        "angle_ratio_bare_min": ratio[bare & small].min(), "angle_ratio_bare_max": ratio[bare & small].max(),
        "angle_ratio_foam_min": ratio[foam & small].min(), "angle_ratio_foam_max": ratio[foam & small].max(),
        "static_cases": len(static), "static_pass": int(passed.sum()),
        "static_pass_constant": int(passed_constant.sum()),
        "static_pass_lost": int((passed_constant & ~passed).sum()),
        "static_pass_gained": int((~passed_constant & passed).sum()),
        "angle_over_10": int(static.small_angle_exceeded.astype(bool).sum()),
        "angle_max": static[["lower_angle_deg", "upper_angle_deg"]].abs().max(axis=1).max(),
        "angle_over_10_constant": int((constant > 10).sum()),
        "static_compared": len(compared), "static_compared_close": int((compared.comparator_error <= 1e-3).sum()),
        "static_compared_max_pct": 100 * compared.comparator_error.max(),
        "moonpool_cases": int(pool.sum()), "moonpool_checked": int(envelope.moonpool_utilisation.notna().sum()),
        "drillship_cases": int(ship.sum()),
        "drillship_stopped": int((rating[ship].status == "missing_input").sum()),
        "drillship_fail_total": int((stack.top_tension_kn.reindex(rating[ship].index) > total).sum()),
        "semi_cases": int(semi.sum()), "semi_fail": int((rating[semi].status == "fail").sum()),
        "atlas_cases": len(both), "atlas_pass_envelope_fail": int(((both.status == "pass") & (both.status_envelope == "fail")).sum()),
        "atlas_fail_envelope_pass": int(((both.status == "fail") & (both.status_envelope == "pass")).sum()),
        "atlas_tension_min": both.atlas_tension_ratio.min(), "atlas_tension_max": both.atlas_tension_ratio.max(),
        "drift_ran": len(ran), "drift_fail": int((ran.status == "fail").sum()),
        "drift_zero_circle": int((ran.watch_circle_m == 0).sum()),
        "viv_ran": len(viv), "viv_escalated": int((viv.status == "escalate").sum()), "viv_lock_min": int(viv.lock_in_modes.min()),
        "viv_lock_median": int(viv.lock_in_modes.median()), "viv_lock_max": int(viv.lock_in_modes.max()),
        # Long-riser path (#4868): screen verdicts, and the dominant-mode verdict before T6.
        "viv_pass": int((viv.status == "pass").sum()), "viv_fail": int((viv.status == "fail").sum()),
        "viv_t6": int((viv.reason == "rules T6").sum()), "viv_t10": int((viv.reason == "rules T10").sum()),
        "viv_long": int(viv.long_riser_verdict.notna().sum()),
        "viv_long_pass": int((viv.long_riser_verdict == "pass").sum()),
        "viv_long_pass_benign": int(((viv.long_riser_verdict == "pass") & (viv.metocean == "benign")).sum()),
        "viv_benign": int((viv.metocean == "benign").sum()),
        "viv_sensitivity_same": int(((viv.long_riser_verdict_5pct == viv.long_riser_verdict)
                                     & (viv.long_riser_verdict_20pct == viv.long_riser_verdict)).sum()),
        "drillship_fail": int((rating[ship].status == "fail").sum()),
        "drillship_pass": int((rating[ship].status == "pass").sum())}


def spot_checks(table):
    """Five cases per tool, spread over the runs that returned a comparator."""
    rows = []
    for tool in TOOL_ORDER:
        have = table[(table.tool == tool) & table.comparator_error.notna()]
        have = have.drop_duplicates("inputs_sha256").sort_values("inputs_sha256")
        for i in range(min(5, len(have))):
            row = have.iloc[(2 * i + 1) * len(have) // 10]
            rows.append({"tool": tool, "case_id": row.case_id, "status": row.status, "comparator_error": row.comparator_error})
    return pd.DataFrame(rows)


# ---------------------------------------------------------------- charts
def _axes(width=8.0, height=4.6, panels=1):
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    plt.rcParams.update({"font.family": "DejaVu Sans", "font.size": 9, "text.color": INK, "axes.labelcolor": MUTED,
                         "xtick.color": MUTED, "ytick.color": MUTED, "axes.edgecolor": GRID, "svg.hashsalt": "riser"})
    figure, axes = plt.subplots(1, panels, figsize=(width, height), sharey=True, squeeze=False)
    for axis in axes[0]:
        axis.grid(axis="y", color=GRID, linewidth=0.8)
        axis.set_axisbelow(True)
        axis.spines[["top", "right", "left"]].set_visible(False)
        axis.tick_params(length=0)
    return figure, axes[0]


def _save(figure, name, title):
    import matplotlib.pyplot as plt

    figure.suptitle(title, x=0.01, ha="left", fontsize=11, color=INK)
    figure.tight_layout()
    FIGURES.mkdir(parents=True, exist_ok=True)
    figure.savefig(FIGURES / name, dpi=130, facecolor="#ffffff", metadata={"Software": None})
    plt.close(figure)


def chart_tension(table):
    stack = wide(table, "drilling_riser.stackup")
    stack = stack[stack.depth_basis == "rig rating"]
    figure, (axis,) = _axes()
    groups = [(0.0, 1680, "Bare joints, 1,680 kg/m³ mud"), (0.0, 1200, "Bare joints, 1,200 kg/m³ mud"),
              (0.9, 1680, "90 % foam, 1,680 kg/m³ mud"), (0.9, 1200, "90 % foam, 1,200 kg/m³ mud")]
    for color, (foam, mud, label) in zip(SERIES, groups):
        part = stack[(stack.buoyancy_fraction == foam) & (stack.mud_density_kg_m3 == mud)].drop_duplicates("host_id")
        axis.scatter(part.water_depth_m, part.top_tension_kn / 1000, s=34, color=color, edgecolor="#ffffff",
                     linewidth=0.9, label=label, zorder=3)
    for kips, label in ((3600, "3,600 kip: drillship class row read as a system total"), (4166.5, "4,167 kip: semisubmersible class, 5 of 6 units")):
        axis.axhline(kips * 4.4482216 / 1000, color=MUTED, linewidth=1, linestyle=(0, (4, 3)))
        axis.text(400, kips * 4.4482216 / 1000 + 0.25, label, color=MUTED, fontsize=8)
    axis.set(xlabel="Rated water depth (m), one mark per rig", ylabel="Required top tension (MN)", ylim=(0, 31))
    axis.legend(frameon=False, loc="upper left", fontsize=8, ncols=2)
    _save(figure, "required-top-tension.png", "Required top tension at the rated depth of 222 rigs")


def chart_offset(table):
    static = wide(table, "drilling_riser.static_response")
    static = static[static.depth_basis == "standard depth"]
    limit = static.assign(sea=static.metocean, depth=static.water_depth_m, model=static.current_model,
                          foam=static.buoyancy_fraction)
    figure, axes = _axes(9.0, 4.4, 2)
    for axis, (foam, name) in zip(axes, ((0.0, "Bare joints"), (0.9, "90 % foam"))):
        for color, sea in zip(SERIES, SEAS):
            part = limit[(limit.sea == sea) & (limit.foam == foam) & (limit.model == "linear_to_zero")]
            line = part.groupby("depth").utilisation.median()
            axis.plot(line.index, line.values, color=color, linewidth=2, marker="o", markersize=5, label=SEAS[sea])
        axis.axhline(1.0, color=MUTED, linewidth=1, linestyle=(0, (4, 3)))
        axis.set_title(name, loc="left", fontsize=9, color=MUTED)
        axis.set_xlabel("Water depth (m)")
        axis.set_yscale("log")
        axis.set_yticks([0.3, 1, 3, 10], ["0.3", "1", "3", "10"])
        axis.minorticks_off()
    axes[0].set_ylabel("Flex-joint angle over 2° mean limit (log scale)")
    axes[1].legend(frameon=False, fontsize=8, loc="upper left", bbox_to_anchor=(1.0, 1.0))
    _save(figure, "flexjoint-angle.png", "Flex-joint angle utilisation, current falling linearly to zero at the seabed")


def chart_scr(table):
    screen = wide(table, "riser_configuration_screen")
    screen = screen[screen.status.isin(["pass", "fail"]) & (screen.contents == "oil") & (screen.metocean == "goa_100yr")]
    figure, axes = _axes(9.5, 4.6, 2)
    markers = {"fpso": "o", "semi": "s", "spar": "^", "tlp": "D"}
    names = {"fpso": "FPSO", "semi": "Semisubmersible", "spar": "Spar", "tlp": "TLP"}
    for axis, kind in zip(axes, ("SCR", "SLWR")):
        part = some(screen[(screen.riser_type == kind) & (screen["pipe"] == "10in")])
        curve = part.drop_duplicates("water_depth_m").sort_values("water_depth_m")
        axis.plot(curve.water_depth_m, curve.utilisation, color=GRID, linewidth=2, zorder=1)
        for color, (host, marker) in zip(SERIES, markers.items()):
            named = part[(part.host_type == host) & (part.depth_basis == "host site")]
            axis.scatter(named.water_depth_m, named.utilisation, s=40, marker=marker, color=color, edgecolor="#ffffff",
                         linewidth=0.9, label=names[host], zorder=3)
        axis.axhline(1.0, color=MUTED, linewidth=1, linestyle=(0, (4, 3)))
        axis.set_title(f"{kind}, 10 in", loc="left", fontsize=9, color=MUTED)
        axis.set(xlabel="Water depth at the host (m)")
    axes[0].set(ylabel="Largest static von Mises stress over 0.67 yield", ylim=(0, None))
    axes[1].legend(frameon=False, fontsize=8, loc="upper right")
    _save(figure, "scr-utilisation.png", "Static stress utilisation by production host, Gulf of America 100-yr offsets")


def chart_touchdown(table):
    screen = wide(table, "riser_configuration_screen")
    screen = screen[screen.status.isin(["pass", "fail"]) & (screen.contents == "oil") & (screen.metocean == "goa_100yr")]
    figure, axes = _axes(9.0, 4.2, 2)
    for axis, kind in zip(axes, ("SCR", "SLWR")):
        for color, pipe in zip(SERIES, ("8in", "10in", "12in")):
            part = some(screen[(screen.riser_type == kind) & (screen["pipe"] == pipe)]).drop_duplicates("water_depth_m")
            part = part.sort_values("water_depth_m")
            axis.plot(part.water_depth_m, part.touchdown_bending_utilisation, color=color, linewidth=2,
                      label=pipe.replace("in", " in"))
        axis.set_title(kind, loc="left", fontsize=9, color=MUTED)
        axis.set(xlabel="Water depth (m)")
    axes[0].set(ylabel="Touchdown bending stress over yield", ylim=(0, None))
    axes[1].legend(frameon=False, fontsize=8, loc="upper right")
    _save(figure, "touchdown-bending.png", "Touchdown bending stress at the near offset, selected configuration")


def chart_angle_ratio(table):
    static = wide(table, "drilling_riser.static_response")
    static = static[(static.lower_angle_constant_tension_deg <= 10)
                    & (static.depth_basis == "standard depth")].drop_duplicates("inputs_sha256")
    figure, (axis,) = _axes(7.0, 4.6)
    for color, (foam, label) in zip(SERIES, ((0.0, "Bare joints"), (0.9, "90 % foam"))):
        part = static[static.buoyancy_fraction == foam]
        axis.scatter(part.lower_angle_constant_tension_deg, part.lower_angle_deg, s=22, color=color, edgecolor="#ffffff",
                     linewidth=0.6, label=label, zorder=3)
    axis.plot([0, 10], [0, 10], color=MUTED, linewidth=1, linestyle=(0, (4, 3)))
    axis.text(8.2, 7.4, "equal", color=MUTED, fontsize=8)
    axis.set(xlabel="Lower flex-joint angle, constant mid-length tension of revision 2 (°)",
             ylabel="Tool angle, tension varying along the riser (°)", xlim=(0, 10), ylim=(0, None))
    axis.legend(frameon=False, fontsize=8, loc="upper left")
    _save(figure, "lower-angle-tension-variation.png", "Varying tension against the constant tension of revision 2")


# ---------------------------------------------------------------- report text
def markdown(rows, header):
    lines = ["| " + " | ".join(header) + " |", "|" + "---|" * len(header)]
    return "\n".join(lines + ["| " + " | ".join(str(c) for c in row) + " |" for row in rows])


def context(table, manifest):
    """Every number and generated table the report template refers to."""
    f = {k: (f"{v:,}" if isinstance(v, int) else f"{v:.2f}") for k, v in findings(table).items()}
    counts = status_table(table)
    cases = table.drop_duplicates("case_id")
    rows = [[f"`{t}`", *(f"{v:,}" if v else "0" for v in r)] for t, r in zip(counts.index, counts.values.tolist())]
    stops = reason_table(table)
    stop_rows = [[i, f"`{r.tool}`", r.status.replace("_", " "), re.split(r": it never|: '|\\. ", r.reason)[0].rstrip("."), f"{r.cases:,}"]
                 for i, r in enumerate(stops.head(15).itertuples(), 1)]
    spots = spot_checks(table)
    spot_rows = [[f"`{t}`", len(g), f"{g.comparator_error.max():.1e}",
                  f"{table[(table.tool == t) & table.comparator_error.notna()].inputs_sha256.nunique():,}",
                  f"{table[table.tool == t].comparator_error.max():.1e}"] for t, g in spots.groupby("tool", sort=False)]
    stack = wide(table, "drilling_riser.stackup")
    depth_rows = []
    for depth in study()["standard_depths_m"]:
        part = stack[stack.water_depth_m == depth]
        value = part.groupby(["buoyancy_fraction", "mud_density_kg_m3"]).top_tension_kn.first() / 1000
        depth_rows.append([f"{depth:,}", part.host_id.nunique(), *(f"{value[k]:.1f}" for k in ((0, 1200), (0, 1680), (.9, 1200), (.9, 1680)))])
    screen = wide(table, "riser_configuration_screen")
    screen = screen[screen.status.isin(["pass", "fail"])]
    screen_rows = []
    for kind in ("SCR", "SLWR"):
        for pipe in ("8in", "10in", "12in"):
            part = some(screen[(screen.riser_type == kind) & (screen["pipe"] == pipe)])
            bad = part[part.status == "fail"]
            screen_rows.append([kind, pipe.replace("in", " in"), len(part), len(bad),
                                ", ".join(f"{d:g}" for d in sorted(bad.water_depth_m.unique())) or "none",
                                f"{part.utilisation[part.water_depth_m == 3000].max():.2f}"])
    water = wide(table, "drilling_riser.open_water_tension").join(
        wide(table, "drilling_riser.open_water_periods").period_1_s, rsuffix="_p").join(
        wide(table, "drilling_riser.open_water_release").time_to_stroke_s, rsuffix="_r")
    water = water.drop_duplicates(["water_depth_m", "top_tension_ratio"]).sort_values(["water_depth_m", "top_tension_ratio"])
    water_rows = [[f"{r.water_depth_m:,.0f}", r.top_tension_ratio, f"{r.top_tension_kn:,.0f}", f"{r.edp_tension_kn:,.0f}",
                   f"{r.period_1_s_p:.1f}", f"{r.time_to_stroke_s_r:.1f}"] for r in water.itertuples()]
    fatigue = table[(table.tool == "riser_fatigue") & table.status.isin(["pass", "fail"])]
    flexible = wide(table, "flexible_catenary_kernels")
    return {**f, "cases": f"{manifest['cases']:,}", "unique": f"{manifest['unique_inputs']:,}",
            "runs": f"{manifest['tool_runs']:,}", "wall": f"{manifest['wall_time_s']:.0f}",
            "cpu": f"{manifest['cpu_time_s'] / 60:.0f}", "workers": manifest["workers"], "version": manifest["tool_version"],
            "sources": manifest["tool_sources_sha256"], "grid": f"{int(screen.grid_points.sum() + flexible.grid_points.sum()):,}",
            "drilling_cases": f"{(cases.family == 'drilling').sum():,}", "production_cases": f"{(cases.family == 'production').sum():,}",
            "workover_cases": f"{(cases.family == 'workover').sum():,}",
            "exceptions": f"{int(counts['exception'].sum()):,}", "fatigue_ran": f"{len(fatigue):,}",
            "fatigue_fail": int((fatigue.status == "fail").sum()), "fatigue_median": f"{fatigue.utilisation.median():.0e}",
            "flexible_max": f"{flexible.utilisation.max():.2f}",
            "status_table": markdown(rows, ["Tool", *(s.replace("_", " ") for s in STATUSES)]),
            "stop_table": markdown(stop_rows, ["Rank", "Tool", "Status", "Reason", "Cases"]),
            "spot_table": markdown(spot_rows, ["Tool", "Spot cases", "Largest difference, spot cases", "Unique inputs compared", "Largest difference, all"]),
            "tension_table": markdown(depth_rows, ["Water depth (m)", "Rigs rated for it", "Bare, 1,200 mud", "Bare, 1,680 mud", "Foam, 1,200 mud", "Foam, 1,680 mud"]),
            "screen_table": markdown(screen_rows, ["Type", "Pipe", "Cases", "No feasible grid point", "At depths (m)", "Largest utilisation at 3,000 m"]),
            "workover_table": markdown(water_rows, ["Water depth (m)", "Tension ratio", "Top tension (kN)", "Tension at EDP (kN)", "First period (s)", "Time to rise by the class stroke after release (s)"])}


def outputs(table, manifest):
    template = (DATA / "report-template.md").read_text(encoding="utf-8")
    for key, value in context(table, manifest).items():
        template = template.replace("{{" + key + "}}", str(value))
    if "{{" in template:
        raise ValueError("unfilled report field: " + template.split("{{")[1].split("}}")[0])
    fmt = {"index": False, "lineterminator": "\n", "float_format": "%.6g"}
    return {DOC: template, DATA / "summary.csv": summary_table(table).to_csv(**fmt),
            DATA / "not-run-reasons.csv": reason_table(table).to_csv(**fmt),
            DATA / "rig-summary.csv": rig_table(table).to_csv(**fmt),
            DATA / "spot-checks.csv": spot_checks(table).to_csv(**fmt)}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true")
    args = parser.parse_args()
    table = pd.read_parquet(DATA / "results.parquet")
    manifest = json.loads((DATA / "manifest.json").read_text(encoding="utf-8"))
    texts = outputs(table, manifest)
    if args.check:
        stale = [p.relative_to(ROOT).as_posix() for p, t in texts.items() if not p.is_file() or p.read_text(encoding="utf-8") != t]
        if stale:
            sys.exit("stale: " + ", ".join(stale))
        return
    DOC.parent.mkdir(parents=True, exist_ok=True)
    for path, text in texts.items():
        path.write_text(text, encoding="utf-8")
    for chart in (chart_tension, chart_offset, chart_scr, chart_touchdown, chart_angle_ratio):
        chart(table)


if __name__ == "__main__":
    main()
