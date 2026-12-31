# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the field_development module report: HP-MODU supply and the demand crossover (#7104)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/field_development"
CORE = ("hp_modu_supply.py",)
OUT = "docs/reports/modules/field_development_hp_modu_supply"
CHANGES = [{
    "revision": "A", "date": "2026-12-27",
    "change": (
        "Initial module report for field_development/hp_modu_supply.py: public API review, "
        "intervention rig-days from rigs, supply and demand at or above each pressure class, "
        "the crossover year, shortfall and wells deferred for a synthetic three-class scenario, "
        "the utilization sweep and the 1e-9 equality band, all worked by hand. No code change "
        "and no published value change; three open findings are recorded."
    ),
}, {
    "revision": "B", "date": "2026-12-29",
    "change": (
        "Correct the 2029 allocation by pressure rating, identify the inputs that require "
        "sources and show the zero absolute tolerance. Calculated results are unchanged."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in CORE] + [
    "tests/field_development/test_hp_modu_supply.py",
    "scripts/reports/build_field_development_hp_modu_supply_module_report.py",
    "tests/reporting/test_field_development_hp_modu_supply_module_report.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "intervention_rig_days": ("Rigs per year (1-D); utilization and intervention share in [0, 1]; "
                              "mob/demob days per rig; days per year in (0, 366].",
                              "Intervention rig-days per year."),
    "supply_at_or_above": ("Rig-days per year by pressure class [psi]: 10,000, 15,000 or 20,000.",
                           "Rig-days per year able to work a well of each class (sum over classes at or above)."),
    "demand_at_or_above": ("Rig-days per year needed by wells of each class alone.",
                           "Demand at or above each class, the comparator for the supply at or above it."),
    "Crossover": ("-", "First year demand exceeds supply (or None), shortfall [rig-days/yr], wells deferred."),
    "demand_crossover": ("Years (whole, increasing); supply and demand [rig-days/yr]; rig-days per well, optional.",
                         "Crossover; demand within a relative 1e-9 of supply is not a shortfall."),
    "crossover_sensitivity": ("Years, rigs, demand [rig-days/yr]; lists of utilizations and intervention shares.",
                              "Crossover year for each (utilization, share) pair, one class."),
    "load_scenario": ("Path to a YAML scenario.", "The scenario mapping; duplicate keys refused."),
    "run_scenario": ("Scenario mapping; every fleet number as {value, source}.",
                     "Crossover for each class in fleet_rigs, compared at or above."),
    "plot_crossover": ("Years; supply at or above and demand by class; output path, optional.",
                       "matplotlib Figure, one panel per class."),
}
# [H] synthetic fleet and demand, chosen for whole rig-day arithmetic; no real fleet or field.
SOURCE_NOTE = "synthetic report input [H], not fleet data"
SCENARIO = {
    "years": [2027, 2028, 2029],
    "utilization": {"value": 0.8, "source": SOURCE_NOTE},
    "intervention_share": {"value": 0.5, "source": SOURCE_NOTE},
    "mob_demob_days_per_rig": {"value": 15.0, "source": SOURCE_NOTE},
    "rig_days_per_well": 20.0,
    "fleet_rigs": {10000: {"value": [5, 5, 5], "source": SOURCE_NOTE},
                   15000: {"value": [3, 3, 3], "source": SOURCE_NOTE},
                   20000: {"value": [1, 1, 1], "source": SOURCE_NOTE}},
    "demand_rig_days": {10000: [500.0, 600.0, 700.0], 15000: [300.0, 380.0, 420.0],
                        20000: [100.0, 150.0, 180.0]},
}
SWEEP = {"rigs": [4, 5, 6], "demand_rig_days": [600.0, 700.0, 800.0],
         "utilizations": [0.8, 0.9], "intervention_shares": [0.5]}


def plain(value):
    """JSON-ready copy: NumPy arrays to lists, class keys to strings."""
    if isinstance(value, dict):
        return {str(k): plain(v) for k, v in value.items()}
    if hasattr(value, "tolist"):
        return value.tolist()
    if isinstance(value, (list, tuple)):
        return [plain(v) for v in value]
    return value


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on the synthetic scenario."""
    from digitalmodel.field_development.hp_modu_supply import (
        crossover_sensitivity, demand_at_or_above, demand_crossover, intervention_rig_days,
        run_scenario, supply_at_or_above,
    )

    s = SCENARIO
    kw = dict(utilization=0.8, intervention_share=0.5, mob_demob_days_per_rig=15.0)
    per_class = {psi: intervention_rig_days(e["value"], **kw) for psi, e in s["fleet_rigs"].items()}
    crossings = run_scenario(s)
    alone_15k = demand_crossover(s["years"], supply_at_or_above(per_class)[15000],
                                 s["demand_rig_days"][15000])
    sweep = crossover_sensitivity(s["years"], SWEEP["rigs"], SWEEP["demand_rig_days"],
                                  utilizations=SWEEP["utilizations"],
                                  intervention_shares=SWEEP["intervention_shares"])
    band = demand_crossover([2027, 2028], [140.0, 140.0], [140.0 * (1 + 1e-10), 140.0 * (1 + 1e-8)])
    return plain({
        "inputs": {"scenario": s, "sweep": SWEEP},
        "rig_days_by_class": per_class,
        "supply_at_or_above": supply_at_or_above(per_class),
        "demand_at_or_above": demand_at_or_above(s["demand_rig_days"]),
        "crossover": {psi: {"year": c.year, "shortfall_rig_days": c.shortfall_rig_days,
                            "wells_deferred": c.wells_deferred} for psi, c in crossings.items()},
        "class_alone_15000": {"year": alone_15k.year, "shortfall_rig_days": alone_15k.shortfall_rig_days},
        "sweep": [{"utilization": u, "intervention_share": sh, "year": y} for (u, sh), y in sweep.items()],
        "equality_band": {"year": band.year, "shortfall_rig_days": band.shortfall_rig_days},
    })


def public_names():
    """Top-level public classes and functions of the core module, in file order."""
    names = []
    for module in CORE:
        tree = ast.parse((ROOT / PACKAGE / module).read_text(encoding="utf-8"))
        names += [n.name for n in tree.body
                  if isinstance(n, (ast.FunctionDef, ast.ClassDef)) and not n.name.startswith("_")]
    return names


def inventory_rows():
    """Bind the inventory to the core module's public definitions."""
    names = public_names()
    if set(names) != set(INVENTORY) or len(names) != len(INVENTORY):
        raise ValueError("Public API inventory has drifted from the core module")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def series(values, fmt="{:,.0f}"):
    return ", ".join(fmt.format(v) for v in values)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    classes = ["10000", "15000", "20000"]
    rigs = {k: SCENARIO["fleet_rigs"][int(k)]["value"][0] for k in classes}
    class_rows = "".join(
        f"<tr><td>{int(k):,}</td><td>{rigs[k]}</td><td>{series(data['rig_days_by_class'][k])}</td>"
        f"<td>{series(data['supply_at_or_above'][k])}</td><td>{series(SCENARIO['demand_rig_days'][int(k)])}</td>"
        f"<td>{series(data['demand_at_or_above'][k])}</td></tr>" for k in classes)
    cross_rows = "".join(
        f"<tr><td>{int(k):,}</td><td>{data['crossover'][k]['year'] or 'none'}</td>"
        f"<td>{series(data['crossover'][k]['shortfall_rig_days'])}</td>"
        f"<td>{series(data['crossover'][k]['wells_deferred'], '{:.1f}')}</td></tr>" for k in classes)
    sweep_rows = "".join(
        f"<tr><td>{r['utilization']:.1f}</td><td>{r['intervention_share']:.1f}</td><td>{r['year'] or 'none'}</td></tr>"
        for r in data["sweep"])
    alone = data["class_alone_15000"]
    eq = data["equality_band"]
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>field_development module report: HP-MODU supply and the demand crossover</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>field_development module report: HP-MODU supply and the demand crossover</h1>
<p>Intervention rig-days from the high-pressure MODU fleet by pressure class, compared at or above each class with the intervention demand, through the public API; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic fleet of 5, 3 and 1 rigs rated 10,000, 15,000 and 20,000 psi, at 0.8 utilization, a 0.5 intervention share and 15 mob/demob days per rig, each rig gives 140 intervention rig-days per year [H]. Demand at or above 20,000 psi first exceeds supply in {data['crossover']['20000']['year']}, and at or above 15,000 and 10,000 psi in {data['crossover']['15000']['year']}; every value agrees with a hand calculation [H, S, T]. Comparing the 15,000 psi supply with the demand of that class alone gives no crossover ({alone['year'] or 'none'}), so the module's at-or-above comparison is needed to see the 2029 shortfall.</p>
<p>No defect needed a code change. Three open findings are recorded in section 8. The module bundles no fleet data; every number here is synthetic.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>This report covers <code>hp_modu_supply.py</code> in <code>src/digitalmodel/field_development</code> (issue #892), one of the follow-up groups listed for issue #7104. Fleet counts, utilization and intervention share come from the caller; the module adds no fleet numbers [S]. <code>plot_crossover</code> and <code>load_scenario</code> are listed in the inventory and not exercised here.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic [H]: years 2027 to 2029, 365 days per year, 20 rig-days per well, and the rigs and class demand of Table 2. <code>run_scenario</code> requires a source for each fleet count series, utilization, intervention share and any supplied mob/demob days. Years, demand, days per year and rig-days per well take plain numbers. The sourced inputs use "{esc(SOURCE_NOTE)}".</p>
<table><thead><tr><th>Class [psi]</th><th>Rigs</th><th>Rig-days of the class [per yr]</th><th>Supply at or above</th><th>Demand of the class alone</th><th>Demand at or above</th></tr></thead><tbody>{class_rows}</tbody></table>
<p class="caption">Table 2. Synthetic fleet and demand, and the at-or-above sums from the API, 2027 to 2029 [H, S].</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Rig-days per year are rigs × (days per year − mob/demob days) × utilization × intervention share. A rig rated for class P can work a well of a lower class, so supply and demand for P are both summed over the classes at or above P. The first year with demand above supply is the crossover; demand within a relative 1e-9 of supply is not above it. The shortfall is demand less supply in rig-days per year, and wells deferred are the shortfall over rig-days per well, not rounded [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Top-level public names of hp_modu_supply.py.</p>
<h2 id="s5">5. Worked example</h2>
<p>Rig-days per rig: (365 − 15) × 0.8 × 0.5 = 140 per year. The class rig-days are 5 × 140 = 700, 3 × 140 = 420 and 1 × 140 = 140; supply at or above is 140 for 20,000 psi, 420 + 140 = 560 for 15,000 psi and 700 + 560 = 1,260 for 10,000 psi [H].</p>
<p>Demand at or above 20,000 psi is 100, 150 and 180: above 140 from 2028, shortfall 0, 10 and 40 rig-days, or 0, 0.5 and 2.0 wells at 20 rig-days per well. At or above 15,000 psi: 300 + 100 = 400, 380 + 150 = 530 and 420 + 180 = 600 against 560: crossover 2029, shortfall 40. At or above 10,000 psi: 900, 1,130 and 1,300 against 1,260: crossover 2029, shortfall 40 [H].</p>
<p>The 15,000 psi demand alone, 300, 380 and 420, stays below 560 in every year, so a class-alone comparison shows no crossover. In 2029 only one rig can serve 20,000 psi wells. The 20,000 psi wells receive 140 of the 180 rig-days requested, leaving 40 rig-days unmet. The remaining 420 rig-days cover all 15,000 psi demand [H].</p>
<p>Sweep: 4, 5 and 6 rigs against 600, 700 and 800 rig-days. At 0.8 utilization and 0.5 share each rig gives 182.5 × 0.8 = 146 at 365 days with no mob/demob, so supply is 584, 730 and 876: 600 &gt; 584 in 2027. At 0.9 each rig gives 164.25: 657, 821.25 and 985.5, above demand in every year, so no crossover [H].</p>
<p>Equality band: against 140 rig-days, demand of 140 × (1 + 10<sup>−10</sup>) is within 1e-9 and not a shortfall; 140 × (1 + 10<sup>−8</sup>) is, so the crossover is {eq['year']} with a shortfall of {eq['shortfall_rig_days'][1]:.1e} rig-days [H, S].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_field_development_hp_modu_supply_module_report.py</code> writes the rig-day product and the at-or-above sums out independently and checks the supply, demand, crossover years, shortfalls, wells deferred, the class-alone case, the sweep and the equality band against the API replay and the committed <a href="results.json">results.json</a>. A perturbed crossover year must fail the oracle, the report must rebuild byte for byte and the manifest digests must match [T]. <code>tests/field_development/test_hp_modu_supply.py</code> covers the input refusals and the sourced-number rule [T]. The comparator is a hand calculation of the same model; no fleet record is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Class [psi]</th><th>Crossover year</th><th>Shortfall [rig-days/yr]</th><th>Wells deferred [per yr]</th></tr></thead><tbody>{cross_rows}</tbody></table>
<p class="caption">Table 4. Crossover at or above each class from run_scenario, 2027 to 2029, 20 rig-days per well.</p>
<table><thead><tr><th>Utilization</th><th>Intervention share</th><th>Crossover year</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 5. crossover_sensitivity for 4, 5 and 6 rigs against 600, 700 and 800 rig-days, one class.</p>
<p><a href="results.json">results.json</a> keeps the unrounded arrays, the class-alone case and the equality band.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, open.</b> <code>run_scenario</code> requires a source for the utilization, intervention share, mob/demob days and rig counts, but not for <code>rig_days_per_well</code> or <code>days_per_year</code>. Rig-days per well sets the wells deferred, so an unsourced value changes a reported number; the docstring states the rule, but the sourced-number check of issue #892 does not cover it [S].</li>
<li><b>F2, open.</b> The equality band uses <code>np.isclose(demand, supply, rtol=1e-9, atol=0.0)</code>, which scales the tolerance by the supply only, while the comment names <code>math.isclose</code>, which scales by the larger of the two. The two differ only below about 10<sup>−18</sup> relative, so no reported year changes; the comment should name the rule used [S].</li>
<li><b>F3, open.</b> <code>crossover_sensitivity</code> compares one class with one demand series. For several classes it does not cumulate demand, so a caller who passes the class-alone demand gets the masked result of section 5; the docstring directs such callers to <code>run_scenario</code> [S].</li>
<li>NOT_EVALUATED: fleet counts, utilization, intervention share and rig-days per well for any real fleet (none bundled; issues #899 and #891); <code>plot_crossover</code> (drawing only); <code>load_scenario</code> (file reading).</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>A sourced fleet table (#899) and demand model (#891) should replace the synthetic inputs before a crossover year is quoted. F1 should be settled by requiring a source for rig-days per well, with a test. The remaining #7104 groups include <code>cost_estimation.py</code> and the concept-selection, layout and subsea modules.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# field_development module report: HP-MODU supply and the demand crossover

The [module report](index.html) reviews
`src/digitalmodel/field_development/hp_modu_supply.py`: intervention rig-days
from the high-pressure MODU fleet by pressure class, supply and demand at or
above each class, and the first year demand exceeds supply. It works a
synthetic three-class scenario by hand and through the public API. No code
change; three open findings are recorded. No fleet data is bundled.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_hp_modu_supply_module_report.py --output-dir docs/reports/modules/field_development_hp_modu_supply
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_hp_modu_supply_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.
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
