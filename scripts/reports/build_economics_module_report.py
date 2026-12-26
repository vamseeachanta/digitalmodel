# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the economics module report (#8241): revision A, pipeline_cost_model;
revision B, lng_terminal_cost."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/economics"
MODULE = f"{PACKAGE}/pipeline_cost_model.py"
MODULE_B = f"{PACKAGE}/lng_terminal_cost.py"
OUT = "docs/reports/modules/economics"
CHANGES = [{
    "revision": "A", "date": "2026-12-26",
    "change": (
        "Initial module report on pipeline_cost_model: public API inventory, "
        "a synthetic 24 m pipe priced by hand through the steel, coating and "
        "weld base and the eight installed-cost categories, and a wall "
        "thickness sweep. estimate_pipeline_capex dropped a mobilisation_cost "
        "given without the vessel inputs, and a tie_in_ends given without a "
        "per-end cost, so the total left out an input the caller supplied "
        "(F1, F2); both now raise ValueError."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": (
        "Adds lng_terminal_cost: public API inventory and a synthetic reference "
        "class of ten projects built on chosen multipliers, so that the fit, the "
        "10 mtpa estimate, the scale exponent, the exclusions and the overrun "
        "quantiles are checked by hand. load_reference_class read a NaN or "
        "infinite capacity, and a NaN, zero or negative cost or escalation "
        "factor, as given, so the fit returned NaN coefficients or a log domain "
        "error that named no row (F5); it now raises ValueError naming the "
        "project and the column."
    ),
}]
SOURCES = [
    MODULE,
    MODULE_B,
    "scripts/reports/build_economics_module_report.py",
    "tests/reporting/test_economics_module_report.py",
    "tests/field_development/test_pipeline_cost_model.py",
    "tests/field_development/test_lng_terminal_cost.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "PipelineCostInputs": ("Snapshot of the base inputs.", "Frozen record of SI geometry, rates, currency label and provenance."),
    "PipelineCostEstimate": ("-", "Steel mass [kg], coating area [m²], weld count, steel, coating and weld/NDT cost, total and cost per metre [currency], units and category status."),
    "estimate_pipeline_cost": ("Length, OD, wall, joint length [m]; density [kg/m³]; rates per kg, per m² and per weld; currency; provenance.", "PipelineCostEstimate."),
    "CAPEX_CATEGORIES": ("-", "The eight installed-cost category names."),
    "PipelineCapexEstimate": ("-", "Per-category cost or None, total and cost per km over evaluated categories, lay days."),
    "estimate_pipeline_capex": ("Base inputs; optional concrete, vessel, survey, shore-approach and tie-in groups.", "PipelineCapexEstimate."),
    "capex_sensitivity": ("Override dicts; common inputs.", "List of (case, PipelineCapexEstimate)."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a market price.
BASE = {
    "length_m": 24.0, "outer_diameter_m": 1.0, "wall_thickness_m": 0.1,
    "steel_density_kg_m3": 1000.0, "steel_rate_per_kg": 2.0,
    "coating_rate_per_m2": 3.0, "joint_length_m": 12.0,
    "weld_ndt_rate_per_weld": 100.0, "currency": "USD",
    "input_provenance": "Synthetic inputs for the #8241 module report",
}
CATEGORIES = {
    "concrete_thickness_m": 0.1, "concrete_rate_per_m3": 10.0,
    "vessel_day_rate": 1000.0, "lay_rate_m_per_day": 12.0, "mobilisation_cost": 500.0,
    "survey_fixed_cost": 50.0, "survey_rate_per_km": 1000.0,
    "shore_approach_cost": 700.0, "tie_in_cost_per_end": 300.0,
}
SWEEP_WALL_M = [0.025, 0.05, 0.1, 0.2]
INPUTS = {"base": BASE, "categories": CATEGORIES, "sweep_wall_m": SWEEP_WALL_M}

INVENTORY_B = {
    "REFERENCE_CAPACITY_MTPA": ("-", "Capacity of the base case, 10 mtpa."),
    "REGIONS": ("-", "north_america, australia, other."),
    "SCOPES": ("-", "Cost scope classes of a reference row."),
    "CONCEPTS": ("-", "onshore, nearshore, floating."),
    "FACTORS": ("-", "Factor name to label, in design-matrix order after the intercept."),
    "ReferenceProject": ("-", "One reference row: capacity [mtpa], costs [USD mm], escalation factor, growth [%]."),
    "ProjectSpec": ("Capacity [mtpa], region, brownfield, floating, scope.", "A project to estimate."),
    "UnitCostModel": ("-", "Coefficients of ln(USD per tpa), errors, fit statistics, used and excluded rows."),
    "Estimate": ("-", "Median and interval unit cost [USD/tpa] and total [USD bn]."),
    "OverrunReference": ("-", "Growth after FID [%] of completed projects and its quantiles."),
    "AtCompletion": ("-", "Sanction cost and its outcomes at the growth quantiles [USD bn]."),
    "load_reference_class": ("CSV path.", "List of ReferenceProject."),
    "fit_unit_cost_model": ("Projects; escalate flag.", "UnitCostModel."),
    "estimate": ("Model, ProjectSpec, confidence.", "Estimate."),
    "overrun_reference": ("Projects, regions, label.", "OverrunReference."),
    "at_completion": ("Sanction cost [USD bn], OverrunReference.", "AtCompletion."),
    "SensitivityBar": ("-", "One factor's low and high total [USD bn]."),
    "sensitivity": ("Model, ProjectSpec, ranges and adders.", "Bars ranked by swing."),
    "factor_table": ("Model, projects, confidence.", "Multiplier, range and support per factor."),
    "TYPICAL": ("-", "The 10 mtpa North American greenfield base case."),
    "VARIANTS": ("-", "Five variants of the base case."),
    "REGION_SCOPE": ("-", "Scope used when the region changes in the sensitivity."),
    "worked_example": ("Projects; pipeline share; confidence.", "Everything the article shows, as data."),
    "main": ("Command-line arguments.", "Exit code; prints the fit and the typical estimate."),
}
# [H] synthetic multipliers on a base of 1000 USD/tpa; not a market cost.
LNG_TRUE = {"base": 1000.0, "brownfield": 0.75, "floating": 1.25,
            "integrated_upstream": 1.5, "scope_unknown": 0.9, "australia": 2.0,
            "other_region": 1.6, "log_capacity": -0.25}
# id, region, development type, concept, scope, capacity [mtpa], escalation, growth [%]
LNG_ROWS = [
    ("s01", "north_america", "greenfield", "onshore", "liquefaction_plant", 10.0, 1.0, 0.0),
    ("s02", "north_america", "greenfield", "onshore", "liquefaction_plant", 20.0, 1.25, 10.0),
    ("s03", "north_america", "brownfield", "onshore", "liquefaction_plant", 10.0, 1.0, 20.0),
    ("s04", "north_america", "greenfield", "floating", "liquefaction_plant", 10.0, 1.0, 30.0),
    ("s05", "north_america", "greenfield", "onshore", "integrated_upstream", 10.0, 1.0, 40.0),
    ("s06", "north_america", "greenfield", "onshore", "unknown", 10.0, 1.0, None),
    ("s07", "australia", "greenfield", "onshore", "liquefaction_plant", 10.0, 1.0, None),
    ("s08", "other", "greenfield", "onshore", "liquefaction_plant", 10.0, 1.0, None),
    ("s09", "australia", "greenfield", "onshore", "integrated_upstream", 5.0, 1.0, None),
    ("s10", "other", "brownfield", "onshore", "liquefaction_plant", 20.0, 1.0, None),
]
LNG_EXCLUDED = [  # id, scope, development type, FID cost given
    ("x01", "epc_only", "greenfield", True),
    ("x02", "liquefaction_plant", "greenfield", False),
    ("x03", "liquefaction_plant", "", True),
]


def lng_unit_cost(region, dev, concept, scope, capacity):
    """[H] the chosen unit cost [2026 USD/tpa] of a synthetic row."""
    t = LNG_TRUE
    m = t["base"] * (capacity / 10.0) ** t["log_capacity"]
    m *= t["brownfield"] if dev == "brownfield" else 1.0
    m *= t["floating"] if concept == "floating" else 1.0
    m *= {"integrated_upstream": t["integrated_upstream"], "unknown": t["scope_unknown"]}.get(scope, 1.0)
    m *= {"australia": t["australia"], "other": t["other_region"]}.get(region, 1.0)
    return m


def lng_projects():
    """The synthetic reference class, through the public ReferenceProject."""
    from digitalmodel.economics.lng_terminal_cost import ReferenceProject

    def row(pid, region, dev, concept, scope, capacity, fid_cost, escalation, growth):
        return ReferenceProject(
            project_id=pid, name=f"Synthetic {pid}", country="none", region=region,
            status="operating", fid_year=2020, capacity_mtpa=capacity, development_type=dev,
            concept=concept, scope=scope, fid_cost_usd_mm=fid_cost, latest_cost_usd_mm=None,
            escalation_to_2026=escalation, cost_growth_pct=growth,
            cost_growth_basis="latest_vs_announced" if growth is not None else "",
            schedule_slip_months=None)
    rows = [row(pid, region, dev, concept, scope, cap,
                lng_unit_cost(region, dev, concept, scope, cap) * cap / esc, esc, growth)
            for pid, region, dev, concept, scope, cap, esc, growth in LNG_ROWS]
    rows += [row(pid, "north_america", dev, "onshore", scope, 10.0,
                 10000.0 if has_cost else None, 1.0, None)
             for pid, scope, dev, has_cost in LNG_EXCLUDED]
    return rows


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026").replace("<", "\\u003c").replace(">", "\\u003e")


def tidy(value):
    """Round floats to 13 significant digits for platform-stable bytes."""
    if isinstance(value, float):
        return float(f"{value:.13g}")
    if isinstance(value, dict):
        return {k: tidy(v) for k, v in value.items()}
    if isinstance(value, list):
        return [tidy(v) for v in value]
    return value


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.economics.pipeline_cost_model import (
        capex_sensitivity, estimate_pipeline_capex, estimate_pipeline_cost)

    base = estimate_pipeline_cost(**BASE)
    capex = estimate_pipeline_capex(**CATEGORIES, **BASE)
    common = {k: v for k, v in BASE.items() if k != "wall_thickness_m"}
    sweep = capex_sensitivity([{"wall_thickness_m": w} for w in SWEEP_WALL_M], **common)
    return tidy({
        "inputs": INPUTS,
        "base": {
            "steel_mass_kg": base.steel_mass_kg, "coating_area_m2": base.coating_area_m2,
            "weld_count": base.weld_count, "steel_cost": base.steel_cost,
            "coating_cost": base.coating_cost, "weld_ndt_cost": base.weld_ndt_cost,
            "total_cost": base.total_cost, "cost_per_m": base.cost_per_m,
            "category_status": base.category_status,
        },
        "capex": {
            "breakdown": capex.breakdown, "total_cost": capex.total_cost,
            "cost_per_km": capex.cost_per_km, "lay_days": capex.lay_days,
            "category_status": capex.category_status,
        },
        "sweep": [{"wall_thickness_m": case["wall_thickness_m"],
                   "steel_mass_kg": r.base.steel_mass_kg, "total_cost": r.total_cost}
                  for case, r in sweep],
        "lng": calculate_lng(),
    })


def calculate_lng():
    """Fit, estimate and overrun quantiles of the synthetic reference class."""
    from digitalmodel.economics.lng_terminal_cost import (
        TYPICAL, VARIANTS, at_completion, estimate, fit_unit_cost_model, overrun_reference)

    projects = lng_projects()
    model = fit_unit_cost_model(projects)
    overrun = overrun_reference(projects, label="synthetic operating rows")
    typical = estimate(model, TYPICAL)
    four_trains = estimate(model, VARIANTS[2])
    return {
        "inputs": {"true": LNG_TRUE, "rows": [list(r) for r in LNG_ROWS],
                   "excluded": [list(r) for r in LNG_EXCLUDED]},
        "n": model.n, "used": list(model.used), "excluded": model.excluded,
        "base_usd_per_tpa": model.base_usd_per_tpa, "multipliers": model.multipliers(),
        "scale_exponent": model.scale_exponent(),
        "max_abs_residual_below_1e-9": max(abs(r) for r in model.residuals.values()) < 1e-9,
        "typical": {"name": TYPICAL.name, "usd_per_tpa": typical.usd_per_tpa,
                    "total_usd_bn": typical.total_usd_bn},
        "four_trains": {"name": VARIANTS[2].name, "usd_per_tpa": four_trains.usd_per_tpa,
                        "total_usd_bn": four_trains.total_usd_bn},
        "overrun": {"n": overrun.n, "quantiles": overrun.quantiles, "mean_pct": overrun.mean_pct,
                    "share_over_budget": overrun.share_over_budget},
        "at_completion_usd_bn": at_completion(typical.total_usd_bn, overrun).outcomes_usd_bn,
    }


def inventory_rows(module=MODULE, inventory=INVENTORY):
    """Bind the inventory to the module's public top-level names."""
    tree = ast.parse((ROOT / module).read_text(encoding="utf-8"))
    names = []
    for node in tree.body:
        if isinstance(node, (ast.FunctionDef, ast.ClassDef)):
            names.append(node.name)
        elif isinstance(node, ast.Assign):
            names += [t.id for t in node.targets if isinstance(t, ast.Name)]
    names = [n for n in names if not n.startswith("_")]
    if set(names) != set(inventory):
        raise ValueError("Public API inventory has drifted from the module")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(inventory[n][0])}</td>"
        f"<td>{html.escape(inventory[n][1])} [S]</td></tr>" for n in names)


# Scope of every module in PACKAGE; package_modules() refuses a package whose
# module files differ from these keys, so the scope text cannot go stale.
MODULE_SCOPE = {
    "energy_tech_screen": "#8068",
    "interconnection_queue_screen": "#8068",
    "lng_export_economics": "later",
    "lng_terminal_cost": "B",
    "pipeline_cost_model": "A",
    "ppa_vs_grid_screen": "#8068",
}
NUMBER_WORDS = ("zero", "one", "two", "three", "four", "five", "six", "seven",
                "eight", "nine", "ten", "eleven", "twelve")


def package_modules():
    """Bind the scope text to the module files of PACKAGE (not __init__.py)."""
    names = sorted(p.stem for p in (ROOT / PACKAGE).glob("*.py") if p.name != "__init__.py")
    if set(names) != set(MODULE_SCOPE):
        raise ValueError("Package module list has drifted from MODULE_SCOPE")
    return names


def count_word(n):
    return NUMBER_WORDS[n] if 0 <= n < len(NUMBER_WORDS) else str(n)


def scope_text():
    """Section 2 scope sentence and the count of modules not reviewed here."""
    names = package_modules()
    def listed(scope):
        codes = [f"<code>{html.escape(n)}</code>" for n in names if MODULE_SCOPE[n] == scope]
        return ", ".join(codes[:-1]) + " and " + codes[-1] if len(codes) > 1 else "".join(codes)
    later, screens = listed("later"), listed("#8068")
    return count_word(len(names)), later, screens, count_word(len(names) - 2)


def money(value):
    return "NOT_EVALUATED" if value is None else f"{value:,.3f}"


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    b, c, g = data["base"], data["capex"], data["lng"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    hand = {"steel": "4320 π", "coating": "72 π", "concrete_coating": "26.4 π",
            "weld_ndt": "1 × 100", "installation": "2 × 1000 + 500",
            "survey": "50 + 1000 × 0.024", "shore_approach": "700",
            "tie_in_commissioning": "2 × 300"}
    breakdown = "".join(
        f"<tr><td>{esc(k)}</td><td>{money(v)}</td><td>{hand[k]}</td><td>{c['category_status'][k]}</td></tr>"
        for k, v in c["breakdown"].items())
    n_modules, later, screens, n_other = scope_text()
    lng_rows = "".join(
        f"<tr><td>{pid}</td><td>{region.replace('_', ' ')}</td><td>{dev}</td><td>{concept}</td>"
        f"<td>{scope.replace('_', ' ')}</td><td>{cap:.1f}</td><td>{factor:.2f}</td>"
        f"<td>{'-' if growth is None else f'{growth:.1f}'}</td></tr>"
        for pid, region, dev, concept, scope, cap, factor, growth in g["inputs"]["rows"])
    excluded = "; ".join(f"{esc(k)}: {esc(v)}" for k, v in sorted(g["excluded"].items()))
    mult = g["multipliers"]
    q = g["overrun"]["quantiles"]
    ac = g["at_completion_usd_bn"]
    lng_results = "".join(
        f"<tr><td>{esc(label)}</td><td>{value:,.3f}</td><td>{hand}</td></tr>" for label, value, hand in (
            ("Base unit cost [USD/tpa]", g["base_usd_per_tpa"], "1000"),
            ("Brownfield multiplier", mult["brownfield"], "0.75"),
            ("Floating multiplier", mult["floating"], "1.25"),
            ("Integrated upstream multiplier", mult["integrated_upstream"], "1.5"),
            ("Scope not stated multiplier", mult["scope_unknown"], "0.9"),
            ("Australia multiplier", mult["australia"], "2.0"),
            ("Other regions multiplier", mult["other_region"], "1.6"),
            ("Scale exponent m", g["scale_exponent"], "1 − 0.25 = 0.75"),
            ("Typical 10 mtpa total [USD bn]", g["typical"]["total_usd_bn"], "1000 × 10 / 1000 = 10"),
            ("20 mtpa total [USD bn]", g["four_trains"]["total_usd_bn"], "20 × 2^−0.25"),
            ("Growth P10 [%]", q["P10"], "0.4 of the way from 0 to 10 = 4"),
            ("Growth P50 [%]", q["P50"], "20"),
            ("Growth P80 [%]", q["P80"], "30 + 0.2 × 10 = 32"),
            ("Growth P90 [%]", q["P90"], "30 + 0.6 × 10 = 36"),
            ("At completion P50 [USD bn]", ac["P50"], "10 × 1.20 = 12"),
            ("At completion P90 [USD bn]", ac["P90"], "10 × 1.36 = 13.6"),
        ))
    sweep = "".join(
        f"<tr><td>{1000 * r['wall_thickness_m']:.3f}</td><td>{r['steel_mass_kg']:,.3f}</td>"
        f"<td>{r['total_cost']:,.3f}</td></tr>" for r in data["sweep"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Economics module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Economics module report</h1>
<p>Revision A: the caller-priced pipeline cost model. Revision B: the LNG terminal reference-class cost model. Draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic 24 m pipe of 1 m outside diameter and 100.000 mm wall, <code>estimate_pipeline_cost</code> gives a steel mass of {b['steel_mass_kg']:,.3f} kg (2160 π) and an evaluated steel, coating and weld/NDT subtotal of {b['total_cost']:,.3f} USD (4392 π + 100). With all eight categories priced, <code>estimate_pipeline_capex</code> gives {c['total_cost']:,.3f} USD (4418.4 π + 3974) over {c['lay_days']:.3f} lay days. Every value equals its hand closed form in section 5 to a relative 1e-12 [H, S, T]. All rates are synthetic; the module holds no price data, and no figure here is a market estimate.</p>
<p>The code review found two defects, now fixed: <code>estimate_pipeline_capex</code> dropped a <code>mobilisation_cost</code> given without the vessel inputs, and a <code>tie_in_ends</code> given without a per-end cost, so the total left out an input the caller supplied (F1, F2). Both now raise ValueError. Two findings stay open (section 8).</p>
<p>Revision B checks <code>lng_terminal_cost</code> on a synthetic reference class of ten rows built on chosen multipliers. The fit gives back a base of {g['base_usd_per_tpa']:,.3f} USD/tpa and a scale exponent of {g['scale_exponent']:.3f}; the 10 mtpa North American greenfield case is {g['typical']['total_usd_bn']:,.3f} USD bn, and the like-for-like growth quantiles of five completed rows are P50 {q['P50']:.3f} % and P90 {q['P90']:.3f} % [H, S, T]. The review found one defect, now fixed: <code>load_reference_class</code> read a NaN or infinite capacity, and a NaN, zero or negative cost or escalation factor, as given (F5). It now raises ValueError naming the project and the column. No number in revision B is a market cost; the committed public reference class is not re-read here.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds {n_modules} modules. Revision A covers <code>pipeline_cost_model</code> (issue #1740): steel mass times a rate per kg, external coating area times a rate per m², connecting welds times a rate per weld, and optional concrete, installation, survey, shore-approach and tie-in categories [S]. A category without inputs is NOT_EVALUATED and is left out of the total, never priced at zero. Revision B covers <code>lng_terminal_cost</code>: a log-linear least-squares fit of unit cost on public LNG projects, with a prediction interval and the cost growth after FID of completed projects [S]. {later} is left for a later revision; {screens} are under issue #8068 and are not reviewed here.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic [H]. They are not a project, a quotation or a market rate.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Length; joint length</td><td>24; 12</td><td>m</td><td>[H]</td></tr>
<tr><td>Outside diameter; wall thickness</td><td>1000.000; 100.000</td><td>mm</td><td>[H]</td></tr>
<tr><td>Steel density</td><td>1000</td><td>kg/m³</td><td>[H]</td></tr>
<tr><td>Steel; coating; weld/NDT rate</td><td>2; 3; 100</td><td>USD/kg; USD/m²; USD/weld</td><td>[H]</td></tr>
<tr><td>Concrete thickness; rate</td><td>100.000 mm; 10</td><td>mm; USD/m³</td><td>[H]</td></tr>
<tr><td>Vessel day rate; lay rate; mobilisation</td><td>1000; 12; 500</td><td>USD/day; m/day; USD</td><td>[H]</td></tr>
<tr><td>Survey fixed; per km</td><td>50; 1000</td><td>USD; USD/km</td><td>[H]</td></tr>
<tr><td>Shore approach; tie-in per end (2 ends)</td><td>700; 300</td><td>USD</td><td>[H]</td></tr>
<tr><td>Wall sweep</td><td>25.000, 50.000, 100.000, 200.000</td><td>mm</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used in revision A, with sources. The steel density of 1000 kg/m³ is chosen for the arithmetic, not carbon steel.</p>
<p>Revision B builds each row's 2026 unit cost as 1000 USD/tpa × (capacity / 10)<sup>−0.25</sup> times the multipliers that apply: brownfield 0.75, floating 1.25, integrated upstream scope 1.5, scope not stated 0.9, Australia 2.0, other regions 1.6 [H]. The FID cost is that unit cost × capacity ÷ the escalation factor. Three further rows are excluded by design: an EPC-only scope, a row without FID cost and a row without a development type [H].</p>
<table><thead><tr><th>Row</th><th>Region</th><th>Development</th><th>Concept</th><th>Scope</th><th>Capacity [mtpa]</th><th>Escalation</th><th>Growth [%]</th></tr></thead><tbody>{lng_rows}</tbody></table>
<p class="caption">Table 3. Synthetic reference class of revision B [H]. All rows are operating; growth is latest against announced cost.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Steel area is π t (OD − t), equal to π/4 (OD² − ID²) with ID = OD − 2t; mass is area × length × density. Coating area is π OD L, without ends or field joints. Sections are ceil(L / joint length); connecting welds are one fewer, computed on exact ratios of the floats. Concrete volume is π t<sub>c</sub> (OD + t<sub>c</sub>) L over the steel OD. Lay days are L / lay rate; installation is days × day rate + mobilisation. Survey is fixed + per-km × L / 1000. Tie-in is per-end × ends. Total and cost per km sum the evaluated categories only [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 4. Public names of <code>pipeline_cost_model</code>.</p>
<p><code>lng_terminal_cost</code> restates each FID cost in 2026 USD with its escalation factor, takes ln(cost / capacity) in USD per tpa and fits ordinary least squares on an intercept, six indicator factors and ln(capacity / 10 mtpa). Each coefficient b is a multiplier exp(b); total cost goes as capacity<sup>1 + b</sup>. The prediction interval uses Student's t on n − p degrees of freedom. Cost growth quantiles use completed rows with a like-for-like basis only [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows(MODULE_B, INVENTORY_B)}</tbody></table>
<p class="caption">Table 5. Public names of <code>lng_terminal_cost</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>[H1] ID = 1 − 2 × 0.1 = 0.8 m; area = π/4 (1 − 0.64) = 0.09 π m². Mass = 24 × 1000 × 0.09 π = 2160 π = 6,785.840 kg; at 2 USD/kg the steel costs 4320 π = 13,571.680 USD.</p>
<p>[H2] Coating area = π × 1 × 24 = 24 π m²; at 3 USD/m² it costs 72 π = 226.195 USD. Two 12 m sections give one weld, 100 USD. Subtotal = 4392 π + 100 = 13,897.875 USD; per metre 183 π + 100/24 = 579.078 USD/m.</p>
<p>[H3] Concrete volume = π × 0.1 × 1.1 × 24 = 2.64 π m³; at 10 USD/m³, 26.4 π = 82.938 USD. Lay days = 24/12 = 2; installation = 2 × 1000 + 500 = 2500 USD. Survey = 50 + 1000 × 24/1000 = 74 USD. Tie-in = 2 × 300 = 600 USD. Total = 4392 π + 100 + 26.4 π + 2500 + 74 + 700 + 600 = 4418.4 π + 3974 = 17,854.813 USD; per km, total / 0.024.</p>
<p>[H4] Wall sweep with the base rates only: mass = π t (1 − t) × 24 × 1000 and total = 2 × mass + 72 π + 100, since coating and welds do not depend on the wall.</p>
<p>[H5] The ten synthetic rows lie exactly on the chosen model, and the eight columns of the design matrix are independent (s04 alone carries floating, s06 alone carries scope not stated). Least squares therefore returns the chosen coefficients: base 1000 USD/tpa, the six multipliers of section 3 and a scale coefficient of −0.25, so m = 0.75. Row s02 is stored at 1000 × 2<sup>−0.25</sup> × 20 ÷ 1.25 USD mm, so the fit only returns 0.75 if the escalation is applied first. The residuals fall below 1e-9; the prediction interval is therefore of zero width and is not evaluated here.</p>
<p>[H6] Typical case, 10 mtpa North America greenfield onshore: 1000 USD/tpa × 10 mtpa = 10 USD bn. Four trains of 20 mtpa: 1000 × 2<sup>−0.25</sup> = 840.896 USD/tpa, total 20 × 2<sup>−0.25</sup> = 16.818 USD bn.</p>
<p>[H7] Growth of s01 to s05 is 0, 10, 20, 30 and 40 %. Linear quantiles at (n − 1) q = 0.4, 2, 3.2 and 3.6 give P10 4, P50 20, P80 32 and P90 36 %; the mean is 20 % and four of five rows grew, a share of 0.8. On the 10 USD bn sanction the outcomes are 10.4, 12, 13.2 and 13.6 USD bn. Exclusions: x01 EPC only, x02 no USD cost at FID, x03 development type not stated.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/field_development/test_pipeline_cost_model.py</code> covers the base arithmetic, input refusals, weld-count boundaries, the category groups and the sensitivity helper; it now also refuses F1 and F2. <code>tests/reporting/test_economics_module_report.py</code> repeats H1 to H4 on the committed <a href="results.json">results.json</a> and on a fresh run, checks that a wrong value fails, rebuilds the report byte for byte and reads back the manifest digests [T]. For revision B it repeats H5 to H7, and <code>tests/field_development/test_lng_terminal_cost.py</code> covers the fit, the interval, the exclusions, the overrun reference, the sensitivity bars and, new, the F5 refusals [T]. The comparator is hand arithmetic; no second cost model is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Category</th><th>Cost [USD]</th><th>Hand form [USD]</th><th>Status</th></tr></thead><tbody>{breakdown}
<tr><td>Total</td><td>{money(c['total_cost'])}</td><td>4418.4 π + 3974</td><td>-</td></tr>
<tr><td>Cost per km</td><td>{money(c['cost_per_km'])}</td><td>total / 0.024</td><td>-</td></tr></tbody></table>
<p class="caption">Table 6. Installed-cost breakdown of the synthetic pipe [H3, S].</p>
<table><thead><tr><th>Wall thickness [mm]</th><th>Steel mass [kg]</th><th>Base total [USD]</th></tr></thead><tbody>{sweep}</tbody></table>
<p class="caption">Table 7. Wall sweep through <code>capex_sensitivity</code> with no optional category [H4, S].</p>
<table><thead><tr><th>Quantity</th><th>Module</th><th>Hand form</th></tr></thead><tbody>{lng_results}</tbody></table>
<p class="caption">Table 8. Revision B results on the synthetic reference class [H5 to H7, S]. Excluded: {excluded}.</p>
<p>Displayed values are rounded to three decimals; <a href="results.json">results.json</a> keeps 13 significant digits.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>estimate_pipeline_capex</code> read <code>mobilisation_cost</code> only inside the vessel group. Given without <code>vessel_day_rate</code> and <code>lay_rate_m_per_day</code>, a mobilisation of 500 USD, or a NaN, was dropped without a note and installation stayed NOT_EVALUATED. A nonzero value is now refused with ValueError [S, T].</li>
<li><b>F2, fixed.</b> <code>tie_in_ends</code> was read only with <code>tie_in_cost_per_end</code>. A count of 4, or of −1, without the per-end cost was dropped. A count other than the default 2 is now refused without the per-end cost [S, T].</li>
<li><b>F3, open.</b> <code>capex_sensitivity</code> passes case keys through; a misspelt key such as <code>vesel_day_rate</code> raises TypeError from <code>estimate_pipeline_cost</code>, not the ValueError the other refusals use [S].</li>
<li><b>F4, open.</b> Concrete volume is taken over the steel OD, so the anti-corrosion coating thickness is left out of the concrete inner diameter; the docstring states this [S].</li>
<li><b>F5, fixed.</b> <code>load_reference_class</code> refused a capacity only when it was blank or <code>&lt;= 0</code>; NaN passes that test, and costs, escalation factors and growth were read with no check. A NaN capacity or cost gave NaN coefficients with no error, and a zero or negative cost a log domain error that named no row. Capacity, FID and latest cost and escalation must now be positive and finite, and growth finite; the error names the project and the column [S, T].</li>
<li>NOT_EVALUATED for revision B: the committed public reference class is not re-read against its sources here, and the prediction interval is not checked by hand (the synthetic fit is exact).</li>
<li>NOT_EVALUATED: every rate and density (the module supplies arithmetic only), waste, procurement allowance, tax, escalation and contingency, field-joint coating, and the other {n_other} modules of the package.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3 is recommended to raise ValueError naming the unknown key. A later revision should cover <code>lng_export_economics</code>, and a case with known residuals is recommended to check the prediction interval of <code>lng_terminal_cost</code>; any rate used in a project estimate needs a cited, dated source.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module sources <code>{MODULE}</code> and <code>{MODULE_B}</code>; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Economics module report

The [module report](index.html) reviews `pipeline_cost_model` in
`{PACKAGE}` (revision A). It prices a synthetic 24 m pipe by hand through
the steel, coating and weld base and the eight installed-cost categories,
and sweeps the wall thickness. It records two fixed defects (F1, F2: an
input whose category was not evaluated was dropped) and two open findings.

Revision B reviews `lng_terminal_cost` on a synthetic reference class of
ten rows built on chosen multipliers: the fit, the 10 mtpa estimate and the
overrun quantiles are checked by hand. It records one fixed defect (F5: the
reference-class loader read NaN and non-positive numbers as given).

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_economics_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public module only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_economics_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
"""


def build(output_dir):
    """Write deterministic artifacts and bind their bytes in a manifest."""
    data = calculate()
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {"index.html": render(data), "results.json": json_text(data),
               "changes.json": json_text(CHANGES), "README.md": README}
    for name, text in outputs.items():
        (output_dir / name).write_text(text, encoding="utf-8", newline="\n")
    manifest = {
        "schema_version": 1,
        "digest_convention": "SHA-256 over exact UTF-8 bytes with LF line endings; manifest excludes itself.",
        "sources": {p: hashlib.sha256((ROOT / p).read_bytes()).hexdigest() for p in SOURCES},
        "artifacts": {n: hashlib.sha256((output_dir / n).read_bytes()).hexdigest() for n in outputs},
    }
    (output_dir / "manifest.json").write_text(json_text(manifest), encoding="utf-8", newline="\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output-dir", type=Path, required=True)
    build(parser.parse_args().output_dir)


if __name__ == "__main__":
    main()
