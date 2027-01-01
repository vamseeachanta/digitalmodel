# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the field_development module report: four-axis concept screening (#7104)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/field_development"
CORE = ("concept_screening.py",)
OUT = "docs/reports/modules/field_development_concept_screening"
CHANGES = [{
    "revision": "A", "date": "2026-12-27",
    "change": (
        "Initial module report for field_development/concept_screening.py: public API review of "
        "ProspectSpec, screen_concepts and the four axis estimators, with the six-host screen for "
        "an invented 1500 m, 8-well, 300 MMbbl, 120 000 bopd, 80 km oil prospect worked by hand "
        "(TLP composite 73.81, governing axis capex). No code change and no published value "
        "change; six open findings are recorded."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in CORE] + [
    f"{PACKAGE}/data/concept_params.yml",
    f"{PACKAGE}/concept_selection.py",
    f"{PACKAGE}/capex_estimator.py",
    "tests/field_development/test_concept_screening.py",
    "scripts/reports/build_field_development_concept_screening_module_report.py",
    "tests/reporting/test_field_development_concept_screening_module_report.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "ProspectSpec": ("name; water_depth_m [m, > 0]; well_count [integer, > 0]; reservoir_size_mmbbl "
                     "[MMbbl, > 0]; production_capacity_bopd [bbl/d, > 0]; fluid_type; "
                     "distance_to_infra_km [km, >= 0, or None]; workover_frequency_per_well_decade "
                     "[per well per decade, >= 0, or None].",
                     "Validated prospect inputs; nothing is solved."),
    "AxisScores": ("-", "Raw axis values (weeks, rig-days, USD bn, index), normalised 0 to 100 "
                        "values (higher is better), CAPEX line items and the CAPEX source."),
    "ConceptScreenResult": ("-", "host_type, suitability prior, gated flag, axes, weighted axis "
                                 "score and composite (0 when gated)."),
    "ScreeningResult": ("-", "prospect, weights, ranked results, governing axis, parameter basis, "
                             "rig-day source and the selected (first ungated) host."),
    "load_params": ("params_path (optional YAML path).", "Parameter table; default data/concept_params.yml."),
    "estimate_schedule_weeks": ("host, spec, params.",
                                "base_phase_weeks x concept mult + wells x per_well_weeks [weeks], 0.1."),
    "estimate_rig_days": ("host, spec, params, bsee_benchmark [rig-days per well, > 0, optional].",
                          "wells x per-well rig-days x concept factor [rig-days], 0.1."),
    "capex_line_items": ("host, spec, params, capex_override (host to total USD bn, optional).",
                         "Line items as fractions of estimate_capex base, eng/PM 4 % and contingency "
                         "15 % uplifts [USD bn], 0.0001; or the override total."),
    "intervention_index": ("host, spec, params.",
                           "access factor x workover frequency x wells [-], 0.001."),
    "screen_concepts": ("spec, weights, params_path, candidates, bsee_benchmark, capex_override.",
                        "Min-max normalised axes, weighted sum, 0.85 axes + 0.15 suitability; "
                        "ranked best first."),
}
# [H] invented prospect inputs (the module docstring example); no real field is implied.
CASE = {"name": "Demo", "water_depth_m": 1500.0, "well_count": 8, "reservoir_size_mmbbl": 300.0,
        "production_capacity_bopd": 120000.0, "fluid_type": "oil", "distance_to_infra_km": 80.0}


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
    """Call the public API on the invented case and the probes of section 7."""
    from digitalmodel.field_development.capex_estimator import estimate_capex
    from digitalmodel.field_development.concept_screening import ProspectSpec, screen_concepts
    from digitalmodel.field_development.concept_selection import HostType

    def screen(case=None, **kwargs):
        return screen_concepts(ProspectSpec(**(case or CASE)), **kwargs)

    def short(result):
        return {"order": [r.host_type.value for r in result.ranked],
                "composite": {r.host_type.value: r.composite for r in result.ranked},
                "weighted": {r.host_type.value: r.weighted_axis_score for r in result.ranked},
                "gated": {r.host_type.value: r.gated for r in result.ranked},
                "governing_axis": result.governing_axis}

    base = screen()
    hosts = {}
    for r in base.ranked:
        a = r.axes
        hosts[r.host_type.value] = {
            "suitability": r.suitability, "gated": r.gated,
            "schedule_weeks": a.schedule_weeks, "rig_days": a.rig_days,
            "capex_usd_bn": a.capex_base_usd_bn, "intervention_index": a.intervention_index,
            "capex_line_items_usd_bn": dict(a.capex_line_items_usd_bn), "capex_source": a.capex_source,
            "norm": dict(a.norm), "weighted_axis_score": r.weighted_axis_score, "composite": r.composite,
        }
    capex_base = {}
    for h in HostType:
        tieback = CASE["distance_to_infra_km"] if h is HostType.SUBSEA_TIEBACK else None
        capex_base[h.value] = estimate_capex(h, CASE["production_capacity_bopd"],
                                             CASE["water_depth_m"], tieback).base_usd_bn
    shallow = dict(CASE, water_depth_m=896.0)
    return {
        "case": CASE,
        "base": {"hosts": hosts, "order": [r.host_type.value for r in base.ranked],
                 "selected": base.selected.value, "governing_axis": base.governing_axis,
                 "weights": dict(base.weights), "params_basis": base.params_basis,
                 "rig_day_source": base.rig_day_source,
                 "capex_base_from_estimate_capex_usd_bn": capex_base},
        "probes": {
            "gated_dtu_in": short(screen(shallow)),
            "gated_dtu_out": short(screen(shallow, candidates=[h for h in HostType
                                                               if h is not HostType.DRY_TREE_UNIT])),
            "unknown_weight_key": short(screen(weights={"cost": 0.5})),
            "negative_capex_weight": short(screen(weights={"capex": -1.0})),
            "single_candidate": short(screen(candidates=[HostType.TLP])),
        },
    }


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
    b, p = data["base"], data["probes"]
    hs = b["hosts"]
    t = hs["TLP"]
    axis_rows = "".join(
        f"<tr><td>{esc(h)}</td><td>{r['schedule_weeks']:.1f}</td><td>{r['rig_days']:.1f}</td>"
        f"<td>{r['capex_usd_bn']:.4f}</td><td>{r['intervention_index']:.3f}</td>"
        f"<td>{r['suitability']:.2f}</td><td>{r['weighted_axis_score']:.2f}</td><td>{r['composite']:.2f}</td></tr>"
        for h, r in ((h, hs[h]) for h in b["order"]))
    base_tlp = b["capex_base_from_estimate_capex_usd_bn"]["TLP"]
    li = t["capex_line_items_usd_bn"]

    def probe(key):
        r = p[key]
        return ", ".join(f"{h} {r['composite'][h]:.2f}" for h in r["order"])

    probe_rows = "".join(f"<tr><td>{esc(label)}</td><td>{esc(probe(key))}</td></tr>" for label, key in (
        ("896 m, all six hosts (Spar and Dry_Tree_Unit gated)", "gated_dtu_in"),
        ("896 m, Dry_Tree_Unit left out", "gated_dtu_out"),
        ("weights {cost: 0.5} (unknown key)", "unknown_weight_key"),
        ("weights {capex: -1.0}", "negative_capex_weight"),
        ("candidates [TLP] only", "single_candidate")))
    page = f"""<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>field_development module report: four-axis concept screening</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>field_development module report: four-axis concept screening</h1>
<p>Schedule, rig-day, CAPEX and intervention axes for six offshore host types, through the public API; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For an invented prospect at 1500 m with 8 wells, 300 MMbbl of oil, 120 000 bopd capacity and infrastructure 80 km away, <code>screen_concepts</code> ranks {esc(", ".join(f"{h} {hs[h]['composite']:.2f}" for h in b["order"]))}, selects {esc(b['selected'])} and names <code>{esc(b['governing_axis'])}</code> as the governing axis. The schedule, rig-day and intervention values of all six hosts, the TLP CAPEX split and the TLP and Subsea_Tieback composites equal the hand calculation in section 5 [H, S, T].</p>
<p>The parameter table <code>data/concept_params.yml</code> gives generic Gulf of Mexico defaults with no locators, so the composite is a screening aid and not a concept decision (finding F1). Scores are relative to the candidate set: a gated host still moves the others (F2), a weight under an unknown key dilutes every score (F3) and a negative weight takes the composite outside 0 to 100 (F4). No code change; six open findings are recorded in section 8.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>This report covers <code>concept_screening.py</code> in <code>src/digitalmodel/field_development</code>, one of the follow-up groups listed for issue #7104. It reuses the suitability score of <code>concept_selection.py</code> (report <code>field_development_concept_selection</code>) and the base CAPEX of <code>capex_estimator.estimate_capex</code> (report <code>field_development_cost_estimators</code>); both are taken here as reviewed inputs. No reservoir, flow or structural model is run.</p>
<h2 id="s3">3. Input basis</h2>
<p>All prospect inputs are invented [H] and match the module's docstring example: water depth 1500 m, 8 wells, 300 MMbbl, 120 000 bopd, oil, 80 km. The default weights are capex 0.35, schedule 0.25, rig_days 0.15 and intervention 0.25. Parameters come from <code>data/concept_params.yml</code> (basis <code>{esc(b['params_basis'])}</code>), and the rig-day source is the {esc(b['rig_day_source'])} [S].</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Per host: schedule = 260 × concept multiplier + wells × 9 weeks; rig-days = wells × 95 × concept factor; intervention = access factor × 1.5 workovers per well per decade × wells; CAPEX = the <code>estimate_capex</code> base split by concept fractions, plus 4 % engineering and project management and 15 % contingency on the sum. Each axis is mapped linearly from its candidate-set minimum (100) to maximum (0). The weighted axis score is the sum of weight × normalised value over the four axes, divided by the sum of all weights given. The composite is 0.85 × weighted + 0.15 × suitability, set to 0 when the suitability is 0 (gated). The governing axis is the one with the largest weight × normalised gap between the first two ungated hosts [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 2. Top-level public names of concept_screening.py.</p>
<h2 id="s5">5. Worked example</h2>
<p>Schedule, TLP: 260 × 1.00 + 8 × 9 = 332.0 weeks; Subsea_Tieback 260 × 0.55 + 72 = 215.0; FPSO 260 × 1.20 + 72 = 384.0. Rig-days, TLP: 8 × 95 × 1.00 = 760.0; Dry_Tree_Unit 8 × 95 × 0.98 = 744.8; Subsea_Tieback 8 × 95 × 1.15 = 874.0. Intervention, TLP: 1.00 × 1.5 × 8 = 12.000; Subsea_Tieback 1.70 × 1.5 × 8 = 20.400 [H].</p>
<p>CAPEX, TLP: the <code>estimate_capex</code> base is {base_tlp:g} USD bn. Hull 0.22 × base = {li['hull']:.4f}, topsides 0.30 × base = {li['topsides']:.4f}, SURF 0.18 × base = {li['surf']:.4f}, drilling and completion 0.25 × base = {li['drilling_completion']:.4f}, installation 0.05 × base = {li['installation']:.4f}; the fractions sum to 1. Engineering and project management 0.04 × {base_tlp:g} = {li['eng_pm']:.4f}; contingency 0.15 × ({base_tlp:g} + {li['eng_pm']:.4f}) = {li['contingency']:.4f}; total {t['capex_usd_bn']:.4f} USD bn [H].</p>
<p>Normalised TLP values: schedule 100 × (1 − (332 − 215)/(384 − 215)) = {t['norm']['schedule']:.2f}; rig-days 100 × (1 − (760 − 744.8)/(874 − 744.8)) = {t['norm']['rig_days']:.2f}; capex {t['norm']['capex']:.2f}; intervention 100 (lowest, shared with Dry_Tree_Unit). Weighted 0.35 × {t['norm']['capex']:.2f} + 0.25 × {t['norm']['schedule']:.2f} + 0.15 × {t['norm']['rig_days']:.2f} + 0.25 × 100 = {t['weighted_axis_score']:.2f}. Suitability 0.40 × 100 + 0.30 × 100 + 0.20 × 80 + 0.10 × 90 = 95. Composite 0.85 × {t['weighted_axis_score']:.2f} + 0.15 × 95 = {t['composite']:.2f} [H].</p>
<p>Subsea_Tieback is best on schedule and CAPEX and worst on rig-days and intervention, so weighted = 0.35 × 100 + 0.25 × 100 = 60. Its suitability is 0.40 × 100 + 0.30 × 35 + 0.20 × 3 + 0.10 × 80 = 59.1 (reservoir 50 − (300 − 150)/10 = 35; distance 5 − 0.1 × (80 − 60) = 3), so the composite is 0.85 × 60 + 0.15 × 59.1 = 59.865, reported {hs['Subsea_Tieback']['composite']:.2f} [H].</p>
<table><thead><tr><th>Host</th><th>Schedule, weeks</th><th>Rig-days</th><th>CAPEX, USD bn</th><th>Intervention index</th><th>Suitability</th><th>Weighted</th><th>Composite</th></tr></thead><tbody>{axis_rows}</tbody></table>
<p class="caption">Table 3. Axis values and scores from the API for the invented case, best first.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_field_development_concept_screening_module_report.py</code> writes the parameter values out independently and checks every host's schedule, rig-days and intervention, the TLP CAPEX split and the TLP and Subsea_Tieback scores against the API replay and the committed <a href="results.json">results.json</a>. A misread per-well schedule must fail the oracle, the report must rebuild byte for byte and the manifest digests must match [T]. <code>tests/field_development/test_concept_screening.py</code> covers input refusals and the ranking contract [T]. The comparator is a hand calculation of the same formulas; no published concept decision is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Probe</th><th>Composites, best first</th></tr></thead><tbody>{probe_rows}</tbody></table>
<p class="caption">Table 4. API probes behind findings F2 to F5.</p>
<p><a href="results.json">results.json</a> keeps every axis value, line item, normalised value and score.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, open.</b> Every value in <code>data/concept_params.yml</code> (260 phase weeks, 9 weeks and 95 rig-days per well, the concept multipliers and factors, the line-item fractions, the 4 % and 15 % uplifts, the access factors and 1.5 workovers per decade) and the 0.85/0.15 blend and default weights are not established against a published source; the file names its basis without locators, and the Dry_Tree_Unit values are labelled engineering assumptions [S].</li>
<li><b>F2, open.</b> Gated hosts stay in the normalisation spans. At 896 m Dry_Tree_Unit is gated but has the fewest rig-days, so leaving it out raises TLP from {p['gated_dtu_in']['composite']['TLP']:.2f} to {p['gated_dtu_out']['composite']['TLP']:.2f} [T].</li>
<li><b>F3, open.</b> A weight under an unknown key is added to the divisor but scores nothing: <code>{{"cost": 0.5}}</code> divides every weighted score by 1.5 (Subsea_Tieback 60 to {p['unknown_weight_key']['weighted']['Subsea_Tieback']:.2f}) without a warning [T].</li>
<li><b>F4, open.</b> Negative weights are accepted: <code>{{"capex": -1.0}}</code> gives Subsea_Tieback a composite of {p['negative_capex_weight']['composite']['Subsea_Tieback']:.2f}, outside the documented 0 to 100 [T].</li>
<li><b>F5, open.</b> A single candidate scores 100 on every axis (the span is zero), so TLP alone gets {p['single_candidate']['composite']['TLP']:.2f}; the axis score is relative, not absolute [T].</li>
<li><b>F6, open.</b> The <code>intervention_index</code> docstring and the YAML header give access factor × workover frequency, but the code also multiplies by the well count [S].</li>
<li>NOT_EVALUATED: the CAPEX base values (unsourced by their own docstring); a <code>bsee_benchmark</code> per-well rig-day value (none bundled); the private parameter overlay path.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>Cited per-well rig-days and schedule durations, with a locator for each value, should replace the generic defaults before a screen is quoted. F2 to F4 and F6 are small code or docstring changes, each with a test. The remaining #7104 groups include <code>screening.py</code>, the layout and schematic modules, <code>benchmarks.py</code> and the subsea modules.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Invented inputs and the arithmetic in section 5.</li>
<li>[S] Module source and parameter file; digests below.</li>
<li>[T] The test files named in section 6 and the probes in Table 4.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>"""
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# field_development module report: four-axis concept screening

The [module report](index.html) reviews
`src/digitalmodel/field_development/concept_screening.py`: schedule, rig-day,
CAPEX and intervention axes for six offshore host types, blended with the
concept_selection suitability score. It works an invented prospect by hand and
through the public API. No code change; six open findings are recorded. The
parameter table is not established against a published source.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_concept_screening_module_report.py --output-dir docs/reports/modules/field_development_concept_screening
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_concept_screening_module_report.py` checks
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
    parser.add_argument("--output-dir", required=True)
    output = parser.parse_args().output_dir
    if not output.strip():
        parser.error("--output-dir cannot be empty")
    build(Path(output))


if __name__ == "__main__":
    main()
