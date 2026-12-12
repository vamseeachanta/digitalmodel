"""Build the figures and the self-contained HTML of the generic roll damping report.

Usage::

    python docs/domains/hydrodynamics/roll-damping/build_report.py --out report.html

Figures are drawn from ``study.json`` next to this file (written by
``examples/hydrodynamics/roll_damping/generic_roll_damping_study.py``). The
chart and page helpers are in :mod:`digitalmodel.hydrodynamics.roll_damping_report`;
building the page needs the ``markdown`` package.
"""

from __future__ import annotations

import argparse
import json
import math
import re
from html import escape
from pathlib import Path

from digitalmodel.hydrodynamics.roll_damping_report import build, deviation_chart, hbar, line_chart

HERE = Path(__file__).resolve().parent
S = json.loads((HERE / "study.json").read_text(encoding="utf-8"))
IL = S["illustrative"]
REPORT = HERE / "roll-damping-generic-review-r5.md"


def fig_methods():
    m = IL["methods_base_barge"]
    rows = [
        ("Eq. 35 + friction, viscous (KG 7.0 m)", m["eq35_viscous"], "sv-s1", "Viscous part, KG 7.0 m, 10 deg"),
        ("Eq. 35 eddy, ITTC 2024 factor 3/2 on OG", m["eq35_og_factor_1p5"], "sv-s1", "Eddy part, factor 1.5"),
        ("Eq. 35 eddy, G at the waterline", m["eq35_g_at_waterline"], "sv-s1", "Eddy part, KG = T"),
        ("Sectional Ikeda eddy, bilge radius 0.3 m", m["sectional_R0p3"], "sv-s4", "Eddy part, R 0.3 m"),
        ("Journée and Massie fit, total, G at the waterline", m["jm_kappa_g_at_waterline"], "sv-s2", "Total decay damping fit, B/T 6"),
        ("ABS default when no data, viscous", m["abs_default"], "sv-s3", "Viscous, ABS DLA Sec. 4/5.7"),
    ]
    return hbar(rows, "Generic barge (B/T 6.0), 10 deg roll: roll damping by method", "Damping (% of critical)", (0, 25),
                band=(6, 13, "practice band about 6 % to 13 % total (5 to 10 deg data)"))


def fig_reproduction():
    rows = []
    ungraded = []
    for r in S["reproduction_verdicts"]:
        cm = re.search(r"C_M (0\.\d+)", r["item"])
        label = f"Row {r['row']}" + (f" (C_M {cm.group(1)})" if cm else "") + ": " + r["item"].split(" (")[0]
        deviation = r.get("deviation_pct")
        if type(deviation) in (int, float) and math.isfinite(deviation):
            rows.append((label[:58], deviation, r["colour"]))
        else:
            ungraded.append(label)
    chart = deviation_chart(rows, "Calculator against the numbers printed in Chakrabarti (2001)", 10, 25)
    if ungraded:
        chart += "<figcaption>Ungraded rows omitted: " + escape("; ".join(ungraded)) + ".</figcaption>"
    return chart


def fig_benchmarks():
    rows = []
    for r in S["benchmark_verdicts"]:
        if not r.get("graded", True):
            continue
        case = r["case"].replace("Gu and Day 2015 rectangle B/T 6", "Gu and Day B/T 6").replace("Kim 2015 bare box", "Kim box R/B 0.10")
        case = case.replace(", OG 0.0 m", ", axis at WL").replace(", OG -0.025 m", ", axis 25 mm up")
        meth = "eq. 35" if "35" in r["method"] else "sectional"
        rows.append((f"{case}, {meth}", r["deviation_pct"], r["colour"]))
    return deviation_chart(rows, "Calculator eddy part against measured total barge damping (graded rows)", 20, 50, xr=(-100, 150), one_sided=True)


def fig_components():
    rows = []
    for name, key in (("Generic barge", "barge"), ("Container-like ship", "ship")):
        p = IL[key]["base"]["parts"]
        for comp, cls in (("friction", "sv-s3"), ("eddy", "sv-s1"), ("bilge_keel", "sv-s2")):
            share = 100 * p[comp] / p["total"]
            rows.append((f"{name}: {comp.replace('_', ' ')}", share, cls, f"{name} {comp} {p[comp] / 1e6:.2f} MN m s/rad ({share:.1f} %)"))
    return hbar(rows, "Share of each viscous component in the total, 10 deg", "Share of total viscous damping (%)", (0, 100))


def fig_amplitude():
    a = IL["amp_sweep"]
    left = line_chart([
        ("0.3 m keel over 0.5 L", [(r["amp"], r["barge_bk"]) for r in a], 2, False, -8),
        ("no bilge keel", [(r["amp"], r["barge"]) for r in a], 1, False, 16)],
        "Roll amplitude (deg)", "Viscous damping (% of critical)", "Generic barge", (0, 20), (0, 70),
        band=(6, 13, "practice band (total)"))
    right = line_chart([
        ("0.45 m keel over 0.25 L", [(r["amp"], r["ship_bk"]) for r in a], 2, False, -8),
        ("no bilge keel", [(r["amp"], r["ship_no_bk"]) for r in a], 1, False, 16)],
        "Roll amplitude (deg)", "Viscous damping (% of critical)", "Container-like ship", (0, 20), (0, 6))
    return f'<div class="pair">{left}{right}</div>'


def fig_bt():
    b = IL["bt_sweep_g_at_waterline"]
    return line_chart([
        ("eq. 35 eddy (kxx 0.35 B, A44 0.25 I)", [(r["B_over_T"], r["eq35_eddy"]) for r in b], 1, False, -10),
        ("Journée and Massie κ (total)", [(r["B_over_T"], r["jm_kappa"]) for r in b], 2, True, 30)],
        "Beam to draught ratio B/T", "Damping at 10 deg (% of critical)", "Barge with G at the waterline: eq. 35 against the decay fit",
        (3, 10), (0, 30), w=640, h=320)


def fig_radius():
    r = IL["radius_sweep"]
    eq35 = r[0]["eq35"]
    return line_chart([
        ("eq. 35 (no radius term)", [(r[0]["R_over_T"], eq35), (r[-1]["R_over_T"], eq35)], 2, False, -8),
        ("sectional Ikeda C_R", [(x["R_over_T"], x["sectional"]) for x in r], 1, False, -22)],
        "Bilge radius to draught ratio R/T", "Eddy part at 10 deg (% of critical)", "Generic barge: eddy part against bilge radius",
        (0, 0.3), (0, 25), w=640, h=320)


def fig_kxx():
    k = IL["kxx_sweep"]
    return line_chart([("viscous damping, 10 deg", [(x["kxx_over_B"], x["z"]) for x in k], 1, False, -14)],
                      "Roll radius of gyration kxx / B", "% of critical", "Generic barge: effect of the assumed roll inertia",
                      (0.3, 0.45), (0, 30), w=640, h=300, band=(6, 13, "practice band (total)"))


def fig_sensitivity():
    rows = []
    for name, key in (("Barge", "barge"), ("Ship", "ship")):
        for r in IL[key]["rows"]:
            if r["factor"] is not None:
                rows.append((f"{name}: {r['label']}", r["factor"], "sv-s1" if r["factor"] >= 0 else "sv-s2",
                             f"{r['label']}: {r['dz']:+.1f} % for {r['input_change_pct']:+.0f} % input"))
    return hbar(rows, "Sensitivity factor: % change in % of critical per 1 % change in the input", "Sensitivity factor", (-3.0, 1.5), left=330)


FIGS = {
    "methods": fig_methods, "reproduction": fig_reproduction, "benchmarks": fig_benchmarks,
    "components": fig_components, "amplitude": fig_amplitude, "bt": fig_bt, "radius": fig_radius,
    "kxx": fig_kxx, "sensitivity": fig_sensitivity,
    "schematic": lambda: re.sub(r"<\?xml[^>]*\?>", "", (HERE / "fig-schematic.svg").read_text(encoding="utf-8")),
}


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--out", type=Path, required=True)
    ap.add_argument("--md", type=Path, default=REPORT)
    ap.add_argument("--title", default="Viscous roll damping analysis")
    args = ap.parse_args()
    build(args.md, args.out, FIGS, args.title, source_paths=(HERE / "study.json", HERE / "fig-schematic.svg"))


if __name__ == "__main__":
    main()
