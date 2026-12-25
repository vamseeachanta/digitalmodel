# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the safety-case module report (#7987)."""

import argparse
import ast
import hashlib
import html
import io
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/asset_integrity/safety_case"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: code review, ALARP region classification, "
        "gross-disproportion check and the MAH register worked by hand with "
        "two sweeps. risk_from_likelihood_consequence now raises ValueError "
        "when the product overflows; it had returned inf, which classify_risk "
        "then accepted as an ordinary intolerable risk."
    ),
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "__init__.py", "alarp_demonstration.py", "mah_register.py",
        "qra_mooring_failure.py", "qra_vessel_collision.py", "bowtie.py",
    )
] + [
    "scripts/reports/build_safety_case_module_report.py",
    "tests/reporting/test_safety_case_module_report.py",
    "tests/asset_integrity/test_alarp_demonstration.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
BOWTIE = {"BarrierSide", "BowTie", "BowTieResult", "LopaCriteria", "SIFRequirement",
          "analyse_bowtie", "load_lopa_criteria", "required_sif", "to_major_accident_hazard"}
INVENTORY = {
    "ALARPRegion": ("-", "Enum of the three regions."),
    "ALARPThresholds": (
        "Upper intolerable and lower broadly acceptable lines [1/yr]; defaults 1e-3 and 1e-6.",
        "Validated threshold pair; positive, finite, lower below upper.",
    ),
    "ALARPResult": ("-", "Risk, region, thresholds, demonstration flag and rationale."),
    "GrossDisproportionResult": ("-", "Cost, benefit, GDF, ratio, disposition and rationale."),
    "classify_risk": ("Individual risk per annum [1/yr]; thresholds.", "ALARPResult; equal to a line takes the outer region."),
    "gross_disproportion_check": ("Cost and benefit [currency]; GDF [-], default 3.", "GrossDisproportionResult; measure required iff cost < GDF × benefit."),
    "risk_from_likelihood_consequence": ("Frequency [1/yr]; consequence [-].", "Product [1/yr]; refuses overflow (F1)."),
    "EvaluationStatus": ("-", "EVALUATED or NOT_EVALUATED."),
    "MAHRegister": ("Hazards; or a UTF-8 CSV path or stream.", "Immutable inventory with unique ids and an exact-schema CSV round trip; no total."),
    "MAHValidationError": ("-", "CSV error naming line and field."),
    "MajorAccidentHazard": (
        "Frequency [1/yr] and fatalities per event [-], each optional; bases; barriers; roles.",
        "Expected fatalities per year (PLL contribution) and status.",
    ),
    "MooringFailureResult": ("-", "Hazard plus top and horizontal tension [kN] as context."),
    "assess_mooring_failure": ("CatenaryResult; supplied frequency and consequence with bases.", "MooringFailureResult; tensions set no rate."),
    "PassingShipForceEvidence": ("Surge, sway [N]; yaw [N·m].", "Interaction-load context only."),
    "VesselCollisionInputs": ("Transits [1/yr]; collision probability per transit [-]; fatalities per collision [-]; bases.", "Validated input record."),
    "VesselCollisionResult": ("-", "Hazard, inputs, optional forces and impact screen, missing-input list."),
    "assess_vessel_collision": ("VesselCollisionInputs; ids; optional context.", "VesselCollisionResult; frequency = transits × probability."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a facility or a design case.
INPUTS = {
    "event_frequency_per_year": 1.0e-3,
    "fatality_probability_given_event": 0.2,
    "sweep_irpa_per_year": [1.0e-7, 1.0e-6, 5.0e-6, 1.0e-4, 1.0e-3, 1.0e-2],
    "benefit": 1.0e6, "gdf": 3.0,
    "sweep_cost": [1.0e6, 2.0e6, 2.999e6, 3.0e6, 4.0e6],
    "catenary": {"water_depth": 100.0, "line_length": 500.0,
                 "submerged_weight_per_m": 1000.0, "pretension": 300.0},
    "line_break_frequency_per_year": 0.02, "line_break_fatalities": 0.5,
    "transits_per_year": 1000.0, "collision_probability_per_transit": 0.0002,
    "fatalities_per_collision": 0.5,
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def region_row(result):
    return {"risk": result.risk, "region": result.region.value,
            "requires_alarp_demonstration": result.requires_alarp_demonstration}


def gdf_row(result):
    return {"cost": result.cost, "benefit": result.benefit, "gdf": result.gdf,
            "ratio": result.disproportion_ratio,
            "grossly_disproportionate": result.is_grossly_disproportionate,
            "measure_required": result.measure_required}


def hazard_row(hazard):
    return {"hazard_id": hazard.hazard_id, "frequency_per_year": hazard.frequency_per_year,
            "fatalities_per_event": hazard.fatalities_per_event,
            "expected_fatalities_per_year": hazard.expected_fatalities_per_year,
            "status": hazard.status.value}


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.asset_integrity.safety_case import (
        MAHRegister, VesselCollisionInputs, assess_mooring_failure,
        assess_vessel_collision, classify_risk, gross_disproportion_check,
        risk_from_likelihood_consequence,
    )
    from digitalmodel.orcaflex.mooring_design import solve_catenary

    i = INPUTS
    irpa = risk_from_likelihood_consequence(
        i["event_frequency_per_year"], i["fatality_probability_given_event"])
    design = solve_catenary(**i["catenary"])
    mooring = assess_mooring_failure(
        design, hazard_id="line-break", description="Single line break (synthetic)",
        frequency_per_year=i["line_break_frequency_per_year"],
        fatalities_per_event=i["line_break_fatalities"],
        frequency_basis="Synthetic assumed rate for one line-break scenario",
        consequence_basis="Synthetic assumed conditional mean fatalities",
        barriers=("Inspection",), responsible_roles=("Integrity engineer",))
    traffic = dict(traffic_basis="Synthetic transit exposure",
                   probability_basis="Synthetic probability per transit",
                   consequence_basis="Synthetic conditional mean fatalities")
    collision = assess_vessel_collision(
        VesselCollisionInputs(
            transits_per_year=i["transits_per_year"],
            collision_probability_per_transit=i["collision_probability_per_transit"],
            fatalities_per_collision=i["fatalities_per_collision"], **traffic),
        hazard_id="passing-collision", description="Passing traffic collision (synthetic)",
        barriers=("Traffic control",), responsible_roles=("Marine operations",))
    incomplete = assess_vessel_collision(
        VesselCollisionInputs(
            transits_per_year=i["transits_per_year"], collision_probability_per_transit=None,
            fatalities_per_collision=None, **traffic),
        hazard_id="incomplete-collision", description="Collision without a probability model",
        barriers=(), responsible_roles=("Marine operations",))
    register = MAHRegister(hazards=(mooring.hazard, collision.hazard, incomplete.hazard))
    round_trip = MAHRegister.from_csv(io.StringIO(register.to_csv()))
    return {
        "inputs": i,
        "irpa_per_year": irpa,
        "worked_region": region_row(classify_risk(irpa)),
        "irpa_sweep": [region_row(classify_risk(r)) for r in i["sweep_irpa_per_year"]],
        "worked_gdf": gdf_row(gross_disproportion_check(2.0e6, i["benefit"], i["gdf"])),
        "cost_sweep": [gdf_row(gross_disproportion_check(c, i["benefit"], i["gdf"]))
                       for c in i["sweep_cost"]],
        "mooring_tension_kn": {"top": mooring.top_tension_kn,
                               "horizontal": mooring.horizontal_tension_kn},
        "register": [hazard_row(h) for h in register.hazards],
        "collision_missing_inputs": list(incomplete.missing_inputs),
        "csv_round_trip_equal": round_trip == register,
    }


def inventory_rows():
    """Bind the inventory to the package's declared public names."""
    tree = ast.parse((ROOT / PACKAGE / "__init__.py").read_text(encoding="utf-8"))
    names = []
    for node in tree.body:
        if isinstance(node, ast.Assign) and any(
                isinstance(t, ast.Name) and t.id == "__all__" for t in node.targets):
            names = [e.value for e in node.value.elts]
    if set(names) != set(INVENTORY) | BOWTIE:
        raise ValueError("Public API inventory has drifted from __all__")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names if n in INVENTORY)


def fmt(value):
    return "unknown" if value is None else f"{value:.3e}"


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, w, g = data["inputs"], data["worked_region"], data["worked_gdf"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    sweep_rows = "".join(
        f"<tr><td>{r['risk']:.1e}</td><td>{esc(r['region'])}</td>"
        f"<td>{'yes' if r['requires_alarp_demonstration'] else 'no'}</td></tr>"
        for r in data["irpa_sweep"])
    cost_rows = "".join(
        f"<tr><td>{r['cost']:.4e}</td><td>{r['ratio']:.3f}</td>"
        f"<td>{'yes' if r['grossly_disproportionate'] else 'no'}</td>"
        f"<td>{'yes' if r['measure_required'] else 'no'}</td></tr>"
        for r in data["cost_sweep"])
    reg_rows = "".join(
        f"<tr><td><code>{esc(h['hazard_id'])}</code></td><td>{fmt(h['frequency_per_year'])}</td>"
        f"<td>{fmt(h['fatalities_per_event'])}</td><td>{fmt(h['expected_fatalities_per_year'])}</td>"
        f"<td>{esc(h['status'])}</td></tr>" for h in data["register"])
    t = data["mooring_tension_kn"]
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Safety-case module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Safety-case module report</h1>
<p>ALARP region classification, the gross-disproportion check and the major-accident-hazard register; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic event frequency of 1.0e-3 per year and a conditional fatality probability of 0.2, the public API gives an individual risk of {data['irpa_per_year']:.1e} per year. Against the module default lines of 1e-3 and 1e-6 per year that risk is in the region <code>{esc(w['region'])}</code>, so an ALARP demonstration is required [H, S]. A measure costing 2.0e6 against a monetised benefit of 1.0e6 with GDF 3 has a ratio of {g['ratio']:.3f}; 2.0e6 &lt; 3 × 1.0e6, so the measure is required [H, S]. The register entries give 0.01 and 0.1 expected fatalities per year for the line-break and collision scenarios; the third entry has no collision probability and stays NOT_EVALUATED [H, S]. Every value agrees with the hand arithmetic in section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The code review found one defect, now fixed: <code>risk_from_likelihood_consequence(1e200, 1e200)</code> returned inf, which <code>classify_risk</code> rejects only when passed directly. It now raises ValueError (F1). Four findings are recorded in section 8 without a change in method. The module sets no acceptance criterion of its own; the default lines are the module's stated R2P2 worker values, and their R2P2 paragraph locators are not established in this report (section 8, F2).</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> supports a safety case for a floating asset: a validated hazard inventory with CSV exchange, the three-region ALARP classification of an individual risk per annum, a gross-disproportion cost-benefit test, and two scenario helpers (mooring line break and passing-traffic collision) that form register entries from supplied frequencies and consequences [S]. This report covers <code>alarp_demonstration</code>, <code>mah_register</code>, <code>qra_mooring_failure</code> and <code>qra_vessel_collision</code>. The bow-tie and LOPA sub-module <code>bowtie.py</code> (618 lines, nine public names) is left to a follow-up report.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not facility data, a failure-rate source or a value of preventing a fatality. The monetised benefit is a synthetic currency amount.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Event frequency f</td><td>{i['event_frequency_per_year']:.1e}</td><td>1/yr</td><td>[H]</td></tr>
<tr><td>Fatality probability given the event, one individual</td><td>{i['fatality_probability_given_event']:.1f}</td><td>-</td><td>[H]</td></tr>
<tr><td>Upper intolerable line</td><td>1e-3</td><td>1/yr</td><td>[S] module default, stated as the R2P2 worker value; locator not established (F2)</td></tr>
<tr><td>Lower broadly acceptable line</td><td>1e-6</td><td>1/yr</td><td>[S] module default, stated as the R2P2 value; locator not established (F2)</td></tr>
<tr><td>Monetised benefit of the measure</td><td>{i['benefit']:.1e}</td><td>currency</td><td>[H]</td></tr>
<tr><td>Gross-disproportion factor</td><td>{i['gdf']:.0f}</td><td>-</td><td>[S] module default; no cited source (F3)</td></tr>
<tr><td>Catenary: depth, length, submerged weight, pretension</td><td>100; 500; 1000; 300</td><td>m; m; N/m; kN</td><td>[H], as the shipped example</td></tr>
<tr><td>Line-break frequency and fatalities per break</td><td>{i['line_break_frequency_per_year']}; {i['line_break_fatalities']}</td><td>1/yr; -</td><td>[H]</td></tr>
<tr><td>Transits, collision probability per transit, fatalities per collision</td><td>{i['transits_per_year']:.0f}; {i['collision_probability_per_transit']}; {i['fatalities_per_collision']}</td><td>1/yr; -; -</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Individual risk per annum IRPA = f × P(fatality | event) [S]. The region is Intolerable for IRPA ≥ upper line, Broadly Acceptable for IRPA ≤ lower line, and Tolerable/ALARP between them; a value equal to a line takes the outer region [S]. Gross disproportion: the measure is required if and only if cost &lt; GDF × benefit; the ratio cost / benefit is reported [S]. A register entry's expected fatalities per year is f × N, the PLL contribution of one scenario (the module cites IMO MSC-MEPC.2/Circ.12/Rev.2, appendix 5, section 3.2.3) [S]. The collision frequency is transits per year × collision probability per transit [S]. The register returns no total, because alternative scenarios can overlap [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names covered (package <code>__all__</code> without the nine bow-tie names).</p>
<h2 id="s5">5. Worked example</h2>
<p>IRPA = 1.0e-3 × 0.2 = 2.0e-4 per year. 1e-6 &lt; 2.0e-4 &lt; 1e-3, so the region is Tolerable/ALARP and a demonstration is required [H].</p>
<p>Gross disproportion: GDF × benefit = 3 × 1.0e6 = 3.0e6. A cost of 2.0e6 is below 3.0e6, so the measure is required; ratio 2.0e6 / 1.0e6 = 2.000. At a cost of 3.0e6 the cost equals GDF × benefit and the measure is grossly disproportionate (the test is strict) [H].</p>
<p>Register: catenary top tension T = H + w h, so H = 300 − 1000 × 100 / 1000 = 200 kN; the API returns T = {t['top']:.3f} kN and H = {t['horizontal']:.3f} kN, kept as context only [H, S]. Line break: 0.02 × 0.5 = 0.01 fatalities per year. Collision: 1000 × 0.0002 = 0.2 collisions per year, × 0.5 = 0.1 fatalities per year. Without a collision probability and a consequence, the third entry has no value and lists the missing fields {esc(', '.join(data['collision_missing_inputs']))} [H, S].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_safety_case_module_report.py</code> asserts every value above against the hand arithmetic written out with numbers, checks each sweep row against the boundary rules, rebuilds the report byte for byte and checks the manifest digests [T]. <code>tests/asset_integrity/test_alarp_demonstration.py</code> holds the F1 overflow test. The comparator is hand calculation; no independent reference calculation or published worked example exists for this arithmetic in the repository.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>IRPA [1/yr]</th><th>Region</th><th>ALARP demonstration</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 4. IRPA sweep with the default lines; 1e-6 and 1e-3 sit on the lines and take the outer regions.</p>
<table><thead><tr><th>Cost [currency]</th><th>Cost / benefit [-]</th><th>Grossly disproportionate</th><th>Measure required</th></tr></thead><tbody>{cost_rows}</tbody></table>
<p class="caption">Table 5. Cost sweep at benefit 1.0e6 and GDF 3; the change of disposition is at cost = 3.0e6.</p>
<table><thead><tr><th>Hazard</th><th>Frequency [1/yr]</th><th>Fatalities per event [-]</th><th>Expected fatalities [1/yr]</th><th>Status</th></tr></thead><tbody>{reg_rows}</tbody></table>
<p class="caption">Table 6. Register entries; the CSV round trip returns an equal register: {'yes' if data['csv_round_trip_equal'] else 'no'}.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>risk_from_likelihood_consequence</code> checked that each input is finite but not the product: 1e200 × 1e200 returned inf. It now raises ValueError [S, T].</li>
<li><b>F2, open.</b> The default lines 1e-3 and 1e-6 per year are attributed in the docstring to HSE R2P2 (2001) without a paragraph locator. The R2P2 PDF was not reachable from hse.gov.uk on 2026-12-25 (HTTP 404 at three addresses), so the locators are not established here. Callers should pass project criteria through <code>ALARPThresholds</code>.</li>
<li><b>F3, open.</b> The default GDF of 3 and the docstring range "~1 to ~10" carry no cited source [S]. A GDF is a project choice; the default is recommended to be removed or cited.</li>
<li><b>F4, open.</b> With cost = 0 and benefit = 0 the result is grossly disproportionate (0 ≥ 0) while the ratio reads 0.0, below any GDF [S]. The two fields disagree; the intended disposition of a measure with no benefit needs a decision.</li>
<li><b>F5, open.</b> <code>ALARPThresholds</code> accepts an upper line above 1 per year, which is not a probability per annum [S].</li>
<li>NOT_EVALUATED: the bow-tie and LOPA sub-module, failure-rate data, consequence modelling, societal risk (F-N curves), NORSOK Z-013 and ISO 17776 clause checks, and any regulatory acceptance.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>A follow-up report should cover <code>bowtie.py</code> (LOPA and required SIL). F2 needs the R2P2 text to add locators; F3 to F5 need decisions on intended behaviour before results change.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source; digests below. Its docstrings cite UK SI 2015/398 regulation 16 and IMO MSC-MEPC.2/Circ.12/Rev.2 (2018).</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Safety-case module report

The [module report](index.html) reviews `src/digitalmodel/asset_integrity/safety_case`
(ALARP classification, gross-disproportion check, MAH register and the two
scenario helpers), works a synthetic case by hand and sweeps the individual
risk and the measure cost. It records one fixed defect (an overflowing risk
product returned inf) and four open findings. The bow-tie sub-module is left
to a follow-up report.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_safety_case_module_report.py --output-dir docs/reports/modules/safety_case
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_safety_case_module_report.py` checks the hand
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
