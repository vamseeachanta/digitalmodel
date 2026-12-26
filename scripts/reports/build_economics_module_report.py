# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the economics module report (#8241), revision A: pipeline_cost_model."""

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
}]
SOURCES = [
    MODULE,
    "scripts/reports/build_economics_module_report.py",
    "tests/reporting/test_economics_module_report.py",
    "tests/field_development/test_pipeline_cost_model.py",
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
    })


def inventory_rows():
    """Bind the inventory to the module's public top-level names."""
    tree = ast.parse((ROOT / MODULE).read_text(encoding="utf-8"))
    names = []
    for node in tree.body:
        if isinstance(node, (ast.FunctionDef, ast.ClassDef)):
            names.append(node.name)
        elif isinstance(node, ast.Assign):
            names += [t.id for t in node.targets if isinstance(t, ast.Name)]
    names = [n for n in names if not n.startswith("_")]
    if set(names) != set(INVENTORY):
        raise ValueError("Public API inventory has drifted from the module")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


# Scope of every module in PACKAGE; package_modules() refuses a package whose
# module files differ from these keys, so the scope text cannot go stale.
MODULE_SCOPE = {
    "energy_tech_screen": "#8068",
    "interconnection_queue_screen": "#8068",
    "lng_export_economics": "later",
    "lng_terminal_cost": "later",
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
    return count_word(len(names)), later, screens, count_word(len(names) - 1)


def money(value):
    return "NOT_EVALUATED" if value is None else f"{value:,.3f}"


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    b, c = data["base"], data["capex"]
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
<p>Revision A: the caller-priced pipeline cost model; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic 24 m pipe of 1 m outside diameter and 100.000 mm wall, <code>estimate_pipeline_cost</code> gives a steel mass of {b['steel_mass_kg']:,.3f} kg (2160 π) and an evaluated steel, coating and weld/NDT subtotal of {b['total_cost']:,.3f} USD (4392 π + 100). With all eight categories priced, <code>estimate_pipeline_capex</code> gives {c['total_cost']:,.3f} USD (4418.4 π + 3974) over {c['lay_days']:.3f} lay days. Every value equals its hand closed form in section 5 to a relative 1e-12 [H, S, T]. All rates are synthetic; the module holds no price data, and no figure here is a market estimate.</p>
<p>The code review found two defects, now fixed: <code>estimate_pipeline_capex</code> dropped a <code>mobilisation_cost</code> given without the vessel inputs, and a <code>tie_in_ends</code> given without a per-end cost, so the total left out an input the caller supplied (F1, F2). Both now raise ValueError. Two findings stay open (section 8).</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds {n_modules} modules. Revision A covers <code>pipeline_cost_model</code> (issue #1740): steel mass times a rate per kg, external coating area times a rate per m², connecting welds times a rate per weld, and optional concrete, installation, survey, shore-approach and tie-in categories [S]. A category without inputs is NOT_EVALUATED and is left out of the total, never priced at zero. {later} are left for later revisions; {screens} are under issue #8068 and are not reviewed here.</p>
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
<p class="caption">Table 2. Numbers used, with sources. The steel density of 1000 kg/m³ is chosen for the arithmetic, not carbon steel.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Steel area is π t (OD − t), equal to π/4 (OD² − ID²) with ID = OD − 2t; mass is area × length × density. Coating area is π OD L, without ends or field joints. Sections are ceil(L / joint length); connecting welds are one fewer, computed on exact ratios of the floats. Concrete volume is π t<sub>c</sub> (OD + t<sub>c</sub>) L over the steel OD. Lay days are L / lay rate; installation is days × day rate + mobilisation. Survey is fixed + per-km × L / 1000. Tie-in is per-end × ends. Total and cost per km sum the evaluated categories only [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of <code>pipeline_cost_model</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>[H1] ID = 1 − 2 × 0.1 = 0.8 m; area = π/4 (1 − 0.64) = 0.09 π m². Mass = 24 × 1000 × 0.09 π = 2160 π = 6,785.840 kg; at 2 USD/kg the steel costs 4320 π = 13,571.680 USD.</p>
<p>[H2] Coating area = π × 1 × 24 = 24 π m²; at 3 USD/m² it costs 72 π = 226.195 USD. Two 12 m sections give one weld, 100 USD. Subtotal = 4392 π + 100 = 13,897.875 USD; per metre 183 π + 100/24 = 579.078 USD/m.</p>
<p>[H3] Concrete volume = π × 0.1 × 1.1 × 24 = 2.64 π m³; at 10 USD/m³, 26.4 π = 82.938 USD. Lay days = 24/12 = 2; installation = 2 × 1000 + 500 = 2500 USD. Survey = 50 + 1000 × 24/1000 = 74 USD. Tie-in = 2 × 300 = 600 USD. Total = 4392 π + 100 + 26.4 π + 2500 + 74 + 700 + 600 = 4418.4 π + 3974 = 17,854.813 USD; per km, total / 0.024.</p>
<p>[H4] Wall sweep with the base rates only: mass = π t (1 − t) × 24 × 1000 and total = 2 × mass + 72 π + 100, since coating and welds do not depend on the wall.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/field_development/test_pipeline_cost_model.py</code> covers the base arithmetic, input refusals, weld-count boundaries, the category groups and the sensitivity helper; it now also refuses F1 and F2. <code>tests/reporting/test_economics_module_report.py</code> repeats H1 to H4 on the committed <a href="results.json">results.json</a> and on a fresh run, checks that a wrong value fails, rebuilds the report byte for byte and reads back the manifest digests [T]. The comparator is hand arithmetic; no second cost model is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Category</th><th>Cost [USD]</th><th>Hand form [USD]</th><th>Status</th></tr></thead><tbody>{breakdown}
<tr><td>Total</td><td>{money(c['total_cost'])}</td><td>4418.4 π + 3974</td><td>-</td></tr>
<tr><td>Cost per km</td><td>{money(c['cost_per_km'])}</td><td>total / 0.024</td><td>-</td></tr></tbody></table>
<p class="caption">Table 4. Installed-cost breakdown of the synthetic pipe [H3, S].</p>
<table><thead><tr><th>Wall thickness [mm]</th><th>Steel mass [kg]</th><th>Base total [USD]</th></tr></thead><tbody>{sweep}</tbody></table>
<p class="caption">Table 5. Wall sweep through <code>capex_sensitivity</code> with no optional category [H4, S].</p>
<p>Displayed values are rounded to three decimals; <a href="results.json">results.json</a> keeps 13 significant digits.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>estimate_pipeline_capex</code> read <code>mobilisation_cost</code> only inside the vessel group. Given without <code>vessel_day_rate</code> and <code>lay_rate_m_per_day</code>, a mobilisation of 500 USD, or a NaN, was dropped without a note and installation stayed NOT_EVALUATED. A nonzero value is now refused with ValueError [S, T].</li>
<li><b>F2, fixed.</b> <code>tie_in_ends</code> was read only with <code>tie_in_cost_per_end</code>. A count of 4, or of −1, without the per-end cost was dropped. A count other than the default 2 is now refused without the per-end cost [S, T].</li>
<li><b>F3, open.</b> <code>capex_sensitivity</code> passes case keys through; a misspelt key such as <code>vesel_day_rate</code> raises TypeError from <code>estimate_pipeline_cost</code>, not the ValueError the other refusals use [S].</li>
<li><b>F4, open.</b> Concrete volume is taken over the steel OD, so the anti-corrosion coating thickness is left out of the concrete inner diameter; the docstring states this [S].</li>
<li>NOT_EVALUATED: every rate and density (the module supplies arithmetic only), waste, procurement allowance, tax, escalation and contingency, field-joint coating, and the other {n_other} modules of the package.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3 is recommended to raise ValueError naming the unknown key. Later revisions should cover <code>lng_terminal_cost</code> and <code>lng_export_economics</code>; any rate used in a project estimate needs a cited, dated source.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source <code>{MODULE}</code>; digests below.</li>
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
