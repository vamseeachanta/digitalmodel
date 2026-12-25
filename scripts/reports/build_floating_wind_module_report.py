# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the floating_wind module report: LCOE/TOTEX economics core (#7105)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/floating_wind"
MODULE = "economics"
OUT = "docs/reports/modules/floating_wind"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the floating_wind economics core: code "
        "review, a synthetic project worked by closed-form annuities, the "
        "packaged base case and a discount-rate sweep. The engine read a "
        "boolean as a count (design_life_years=True gave a one-year life and "
        "$1,989.78/MWh for the base case) and accepted infinite inputs (an "
        "infinite turbine rating gave a NaN LCOE). Both are now refused."
    ),
}]
SOURCES = [
    f"{PACKAGE}/economics.py",
    "src/digitalmodel/base_configs/modules/floating_wind_economics/floating_wind_economics.yml",
    "scripts/reports/build_floating_wind_module_report.py",
    "tests/reporting/test_floating_wind_module_report.py",
    "tests/floating_wind/test_economics.py",
    "tests/floating_wind/test_economics_inputs_7105.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "HOURS_PER_YEAR": ("-", "8760 h."),
    "FinancialParameters": ("Discount rate d in (0, 1); OPEX escalation g in [0, 1); design life N [years], integer.", "Settings record; ValidationError outside the ranges, for non-finite values and for a boolean life."),
    "CapexBreakdown": ("Seven overnight CAPEX components [$/kW], each finite and >= 0.", "Components and total_per_kw [$/kW]."),
    "ProjectEconomics": ("Turbine rating [MW], count (integer), capacity factor; site provenance; FinancialParameters; CapexBreakdown; OPEX [$/kW/yr]; DECOMEX [$/kW].", "Project record; farm capacity [MW, kW]; from_mapping and from_yaml."),
    "LCOEResult": ("-", "LCOE [$/MWh]; discounted TOTEX, CAPEX, OPEX and DECOMEX [$]; AEP and discounted energy [MWh]; per-MWh split."),
    "annual_energy_production_mwh": ("ProjectEconomics.", "AEP = P 8760 CF [MWh/yr]."),
    "capex_total_usd": ("ProjectEconomics.", "Overnight CAPEX at t = 0 [$]."),
    "opex_year_usd": ("ProjectEconomics; operating year >= 1.", "OPEX_0 (1 + g)^(t - 1) [$]."),
    "decomex_total_usd": ("ProjectEconomics.", "DECOMEX at t = N [$]."),
    "compute_lcoe": ("ProjectEconomics.", "LCOEResult."),
    "base_case": ("-", "The packaged public base case, 15 MW x 33."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a project or a cost estimate.
INPUTS = {
    "synthetic": {
        "name": "synthetic_100MW", "turbine_rating_mw": 10.0, "turbine_count": 10, "capacity_factor": 0.4,
        "financial": {"discount_rate": 0.05, "inflation_rate": 0.02, "design_life_years": 20},
        "capex": {"turbine": 1500.0, "substructure": 1000.0, "mooring": 300.0, "array_cable": 200.0,
                  "export_cable": 300.0, "installation": 500.0, "development": 200.0},
        "opex_per_kw_year": 100.0, "decomex_per_kw": 200.0,
    },
    "discount_sweep": [0.03, 0.05, 0.06, 0.08, 0.10],
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")




def calculate():
    """Call the public API on the synthetic inputs and the packaged base case."""
    from digitalmodel.floating_wind import economics as ec

    i = INPUTS
    econ = ec.ProjectEconomics.from_mapping(i["synthetic"])

    def sweep(d):
        data = json.loads(json.dumps(i["synthetic"]))
        data["financial"]["discount_rate"] = d
        return ec.compute_lcoe(ec.ProjectEconomics.from_mapping(data)).model_dump()

    base = ec.base_case()
    bad = json.loads(json.dumps(i["synthetic"]))
    bad["financial"]["design_life_years"] = True
    try:
        ec.ProjectEconomics.from_mapping(bad)
        f1 = "accepted"
    except ValueError as exc:
        f1 = f"ValidationError: {exc.errors()[0]['msg']}"
    return {
        "inputs": i,
        "worked": {"capex_per_kw": econ.capex.total_per_kw, "result": ec.compute_lcoe(econ).model_dump(),
                   "opex_year_20_usd": ec.opex_year_usd(econ, 20)},
        "base_case": {"inputs": base.model_dump(), "result": ec.compute_lcoe(base).model_dump()},
        "discount_sweep": [sweep(d) for d in i["discount_sweep"]],
        "f1_boolean_life": f1,
    }


def public_names():
    """Names in the module's __all__."""
    tree = ast.parse((ROOT / PACKAGE / f"{MODULE}.py").read_text(encoding="utf-8"))
    for node in tree.body:
        if isinstance(node, ast.Assign) and any(isinstance(t, ast.Name) and t.id == "__all__" for t in node.targets):
            return [e.value for e in node.value.elts]
    return []


def inventory_rows():
    """Bind the inventory to the module's __all__."""
    names = public_names()
    if set(names) != set(INVENTORY):
        raise ValueError("Public API inventory has drifted from the module source")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, w = data["inputs"], data["worked"]
    r, b = w["result"], data["base_case"]
    bi, br = b["inputs"], b["result"]
    history = "".join(
        f"<tr><td>{esc(c['revision'])}</td><td>{esc(c['date'])}</td><td>{esc(c['change'])}</td></tr>"
        for c in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    capex_rows = "".join(f"<tr><td>{esc(k)}</td><td>{v:.0f}</td><td>{bi['capex'][k]:.0f}</td></tr>"
                         for k, v in i["synthetic"]["capex"].items())
    split_rows = "".join(
        f"<tr><td>{esc(n)}</td><td>{x['capex_per_mwh']:.3f}</td><td>{x['opex_per_mwh']:.3f}</td>"
        f"<td>{x['decomex_per_mwh']:.3f}</td><td>{x['lcoe_usd_per_mwh']:.3f}</td></tr>"
        for n, x in (("Synthetic, 100 MW", r), ("Packaged base case, 495 MW", br)))
    sweep_rows = "".join(
        f"<tr><td>{d * 100:.0f}</td><td>{x['energy_discounted_mwh']:,.0f}</td><td>{x['totex_discounted_usd'] / 1e6:.3f}</td>"
        f"<td>{x['capex_per_mwh']:.3f}</td><td>{x['lcoe_usd_per_mwh']:.3f}</td></tr>"
        for d, x in zip(i["discount_sweep"], data["discount_sweep"]))
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Floating wind module report: LCOE and TOTEX economics</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Floating wind module report: LCOE and TOTEX economics</h1>
<p>Discounted levelised cost of energy from a CAPEX, OPEX and DECOMEX stack; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>The synthetic 100 MW project (10 &times; 10 MW, capacity factor 0.40, CAPEX 4,000 $/kW, OPEX 100 $/kW/yr escalating at 2 %, DECOMEX 200 $/kW, 5 % discount rate, 20 years) has an LCOE of {r['lcoe_usd_per_mwh']:.3f} $/MWh [H, S]. CAPEX is {r['capex_per_mwh']:.3f} $/MWh of that, OPEX {r['opex_per_mwh']:.3f} and DECOMEX {r['decomex_per_mwh']:.3f}. The engine agrees with closed-form annuity sums to a relative tolerance of 1e-12 [T]. The packaged base case (15 MW &times; 33) gives {br['lcoe_usd_per_mwh']:.3f} $/MWh. The module states that this reproduces the $184/MWh of its public source; that figure is not checked against the source here [S].</p>
<p>The code review found two defects, now fixed. A boolean was read as a count: <code>design_life_years=True</code> became a one-year life, which gave $1,989.78/MWh for the base case, and <code>turbine_count=True</code> became one turbine. Infinite inputs were accepted: an infinite turbine rating gave a NaN LCOE, which no ranking can order, and an infinite cost gave an infinite LCOE. Both are now refused with a ValidationError. Three further findings are recorded in section 8.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds the floating-wind concept screen (floaters, screening, tradespace), the economics stack (economics, reliability, scaling, sweep, tradespace economics, economics report and workflow), qualification and standardisation records, and FOWT model builders and checks for OpenFAST and OrcaFlex [S]. This report covers the core every economics module builds on, <code>{MODULE}</code>. It includes the module's public names, one synthetic worked example, the packaged base case and a discount-rate sweep. The other sub-modules are not covered by this revision and are listed as follow-up work on issue #7105.</p>
<h2 id="s3">3. Input basis</h2>
<p>The synthetic inputs are chosen for clean hand arithmetic [H]. They are not a cost estimate, a site or a project. The base-case values are the packaged YAML file. The module attributes them to public Wood plc / A. Whooley (2021), NREL 2019 Cost of Wind Energy Review and ORE Catapult (2021) sources; they are not checked against those sources here [S].</p>
<table><thead><tr><th>Number</th><th>Synthetic</th><th>Base case</th><th>Unit</th></tr></thead><tbody>
<tr><td>Turbine rating; count</td><td>10; 10</td><td>{bi['turbine_rating_mw']:.0f}; {bi['turbine_count']}</td><td>MW; -</td></tr>
<tr><td>Capacity factor</td><td>0.40</td><td>{bi['capacity_factor']:.2f}</td><td>-</td></tr>
<tr><td>Discount rate; OPEX escalation; life</td><td>0.05; 0.02; 20</td><td>{bi['financial']['discount_rate']:.2f}; {bi['financial']['inflation_rate']:.2f}; {bi['financial']['design_life_years']}</td><td>-; -; years</td></tr>
<tr><td>OPEX, year 1</td><td>100</td><td>{bi['opex_per_kw_year']:.0f}</td><td>$/kW/yr</td></tr>
<tr><td>DECOMEX</td><td>200</td><td>{bi['decomex_per_kw']:.0f}</td><td>$/kW</td></tr>
<tr><td>Hours per year</td><td colspan="2">8760</td><td>h</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used: synthetic [H] and packaged base case [S].</p>
<table><thead><tr><th>CAPEX component</th><th>Synthetic [$/kW]</th><th>Base case [$/kW]</th></tr></thead><tbody>{capex_rows}</tbody></table>
<p class="caption">Table 3. Overnight CAPEX components.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>LCOE = [CAPEX + &Sigma;<sub>t=1..N</sub> OPEX<sub>0</sub> (1 + g)<sup>t-1</sup> / (1 + d)<sup>t</sup> + DECOMEX / (1 + d)<sup>N</sup>] / &Sigma;<sub>t=1..N</sub> AEP / (1 + d)<sup>t</sup>, with AEP = P 8760 CF constant over the life. CAPEX is at t = 0 and DECOMEX at t = N [S]. The sums have closed forms that the engine does not use, and the test uses them as an independent check: &Sigma; (1 + d)<sup>-t</sup> = (1 - (1 + d)<sup>-N</sup>) / d, and &Sigma; (1 + g)<sup>t-1</sup> (1 + d)<sup>-t</sup> = (1 - ((1 + g)/(1 + d))<sup>N</sup>) / (d - g) for d &ne; g [H].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 4. Public names of <code>{MODULE}</code> (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>Capacity 100 MW = 100,000 kW. AEP = 100 &times; 8760 &times; 0.40 = {r['aep_mwh']:,.0f} MWh/yr. Annuity factor (1 - 1.05<sup>-20</sup>) / 0.05 = 12.46221, so discounted energy is {r['energy_discounted_mwh']:,.1f} MWh. CAPEX = 4,000 &times; 100,000 = {r['capex_usd'] / 1e6:.3f} M$. Escalating OPEX: 10.000 M$ &times; (1 - (1.02 / 1.05)<sup>20</sup>) / 0.03 = {r['opex_discounted_usd'] / 1e6:.3f} M$. In year 20 the OPEX is 10.000 &times; 1.02<sup>19</sup> = {w['opex_year_20_usd'] / 1e6:.4f} M$. DECOMEX: 20.000 M$ &times; 1.05<sup>-20</sup> = {r['decomex_discounted_usd'] / 1e6:.3f} M$. Discounted TOTEX {r['totex_discounted_usd'] / 1e6:.3f} M$; LCOE = {r['totex_discounted_usd'] / 1e6:.3f} M$ / {r['energy_discounted_mwh']:,.1f} MWh = {r['lcoe_usd_per_mwh']:.3f} $/MWh [H].</p>
<table><thead><tr><th>Case</th><th>CAPEX [$/MWh]</th><th>OPEX [$/MWh]</th><th>DECOMEX [$/MWh]</th><th>LCOE [$/MWh]</th></tr></thead><tbody>{split_rows}</tbody></table>
<p class="caption">Table 5. Levelised cost split from the public API.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/floating_wind/test_economics_inputs_7105.py</code> checks the refusals. <code>tests/reporting/test_floating_wind_module_report.py</code> recomputes the synthetic case and every sweep row from the closed-form annuities, and checks that the per-MWh split sums to the LCOE. It does this on the committed <a href="results.json">results.json</a> and on a fresh API call. It also rebuilds the report byte for byte and checks the manifest digests [T]. The comparator is hand arithmetic with closed forms that the engine does not use. The base-case figure is a regression value of the module, not an independent comparison [S].</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Discount rate [%]</th><th>Discounted energy [MWh]</th><th>Discounted TOTEX [M$]</th><th>CAPEX share [$/MWh]</th><th>LCOE [$/MWh]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 6. Synthetic project against discount rate, other inputs unchanged.</p>
<p>The discount rate acts mainly through CAPEX. CAPEX is spent at t = 0, while the energy is discounted over the life, so the CAPEX share of LCOE rises with the rate. Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> A boolean was accepted as an integer count. <code>design_life_years=True</code> gave a one-year life ($1,989.78/MWh for the base case), and <code>turbine_count=True</code> gave one turbine. Both now raise <code>{esc(data['f1_boolean_life'])}</code> [S, T].</li>
<li><b>F2, fixed.</b> Infinite inputs passed the range constraints. An infinite turbine rating gave a NaN LCOE, and an infinite CAPEX component or OPEX gave an infinite LCOE. The three input models now refuse non-finite numbers [S, T].</li>
<li><b>F3, open.</b> CAPEX is overnight at t = 0. There is no construction-period spend profile or interest during construction, so the LCOE of a multi-year build is understated relative to a phased-spend model [S].</li>
<li><b>F4, open.</b> AEP is constant over the life: there is no degradation, wake loss beyond the capacity factor, or ramp-up year [S].</li>
<li><b>F5, open.</b> <code>water_depth_m</code>, <code>distance_to_shore_km</code> and <code>fabrication_region</code> are carried for provenance only and do not change any cost. A user who changes them sees the same LCOE [S].</li>
<li>NOT_EVALUATED: taxes, subsidies and revenue; financing structure; currency year of the cost bases; and the sub-modules floaters, screening, tradespace, reliability, scaling, sweep, qualification, standardisation and the FOWT model builders.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F5 is recommended as a note in the result, or as a refusal of site fields that do not affect cost. F3 and F4 need a decision before results change. The reliability and scaling drivers, which adjust this engine's inputs, should be the next report revision, and their calibration to the public source should be checked against that source.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in sections 4 and 5.</li>
<li>[S] Module source, docstrings and the packaged base-case YAML; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Floating wind module report: LCOE and TOTEX economics

The [module report](index.html) reviews `{MODULE}` in `{PACKAGE}`. It works
a synthetic 100 MW project by closed-form annuities, reports the packaged
base case and sweeps the discount rate. It records two fixed defects (a
boolean count was accepted; infinite inputs were accepted) and three open
findings. The other floating_wind sub-modules are not covered yet.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_floating_wind_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_floating_wind_module_report.py` checks the hand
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
