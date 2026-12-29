# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the field_development module report: host concept ranking (#7104)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/field_development"
CORE = ("concept_selection.py",)
OUT = "docs/reports/modules/field_development_concept_selection"
CHANGES = [{
    "revision": "A", "date": "2026-12-27",
    "change": (
        "Initial module report for field_development/concept_selection.py: public API review "
        "of concept_selection, concept_selection_with_benchmarks and vessel_type_to_host_type, "
        "with the five-host ranking for 896 m, 100 MMbbl, 50 km, oil worked by hand "
        "(TLP 87.00, FPSO 86.00, Semi 82.34, Subsea_Tieback 75.17, Spar 0.00). No code change "
        "and no published value change; five open findings are recorded."
    ),
}, {
    "revision": "B", "date": "2026-12-27",
    "change": (
        "PR #8964 closes F3 and narrows F4. water_depth=True is now refused with a ValueError. "
        "Weight keys match a host ignoring case and separator, so {'Subsea Tieback': 1.0} now "
        "weights Subsea_Tieback (0.90 x 75.167 + 10 = 77.65, TLP 78.30, FPSO 77.40, "
        "Semi 74.11); a key naming no host, such as ETLP, is still ignored without a warning. "
        "Base-case scores are unchanged."
    ),
}, {
    "revision": "C", "date": "2026-12-29",
    "change": (
        "Correct the source of the worked example and identify which hosts gain "
        "4.00 points at 10 km. The calculated scores are unchanged."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in CORE] + [
    f"{PACKAGE}/benchmarks.py",
    f"{PACKAGE}/capex_estimator.py",
    "tests/field_development/test_concept_selection.py",
    "scripts/reports/build_field_development_concept_selection_module_report.py",
    "tests/reporting/test_field_development_concept_selection_module_report.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "HostType": ("-", "String enum of host types: TLP, Spar, Semi, FPSO, Subsea_Tieback and "
                      "Dry_Tree_Unit (the last is not ranked by concept_selection)."),
    "ConceptOption": ("-", "One ranked host: host_type, score (0 to 100, rounded to 0.01), "
                           "capex_estimate_usd_bn (low, high; USD bn, unsourced screening range) and rationale."),
    "ConceptSelectionResult": ("-", "ranked_options (score descending), selected_host (None when every "
                                    "score is 0) and a summary sentence."),
    "concept_selection": ("water_depth [m, finite real > 0]; reservoir_size_mmbbl [MMbbl, finite real > 0]; "
                          "distance_to_infra_km [km, finite nonnegative real, positive infinity, or None]; booleans, text and "
                          "NaN refused; fluid_type (oil, gas or condensate); empirical_weights (optional "
                          "dict of host name to probability 0 to 1; keys match a host ignoring case and "
                          "separator, keys naming no host are ignored).",
                          "Weighted score 0.40 depth + 0.30 reservoir + 0.20 distance + 0.10 fluid per host; "
                          "optional 0.90 score + 0.10 x 100 x weight blend."),
    "vessel_type_to_host_type": ("vessel_type, vessel_subtype (strings or None).",
                                 "HostType from a fixed lookup, subtype first; None when unmapped."),
    "concept_selection_with_benchmarks": (
        "water_depth, reservoir_size_mmbbl and fluid_type as in concept_selection. "
        "distance_to_infra_km [km, finite nonnegative real or None]. "
        "benchmark_projects (nonempty list of SubseaProject objects).",
        "concept_selection with weights from benchmarks.predict_concept_type.",
    ),
}
# [H] invented field inputs; no real field, operator or prospect is implied.
CASE = {"water_depth": 896.0, "reservoir_size_mmbbl": 100.0, "distance_to_infra_km": 50.0,
        "fluid_type": "oil"}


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
    from digitalmodel.field_development.concept_selection import concept_selection

    def ranking(*args, **kwargs):
        try:
            result = concept_selection(*args, **kwargs)
        except ValueError as exc:
            return {"refused": f"ValueError: {exc}"}
        return {"order": [o.host_type.value for o in result.ranked_options],
                "scores": {o.host_type.value: o.score for o in result.ranked_options},
                "selected": None if result.selected_host is None else result.selected_host.value}

    base = concept_selection(**CASE)
    c = dict(CASE)
    return {
        "case": CASE,
        "base": {
            "order": [o.host_type.value for o in base.ranked_options],
            "scores": {o.host_type.value: o.score for o in base.ranked_options},
            "capex_usd_bn": {o.host_type.value: list(o.capex_estimate_usd_bn) for o in base.ranked_options},
            "selected": base.selected_host.value,
            "rationale_top": base.ranked_options[0].rationale,
        },
        "probes": {
            "distance_9p99_km": ranking(c["water_depth"], c["reservoir_size_mmbbl"], 9.99, "oil"),
            "distance_10_km": ranking(c["water_depth"], c["reservoir_size_mmbbl"], 10.0, "oil"),
            "distance_none": ranking(c["water_depth"], c["reservoir_size_mmbbl"], None, "oil"),
            "water_depth_true": ranking(True, c["reservoir_size_mmbbl"], 50.0, "oil"),
            "weights_tlp_0p5": ranking(**CASE, empirical_weights={"TLP": 0.5}),
            "weights_tieback_space": ranking(**CASE, empirical_weights={"Subsea Tieback": 1.0}),
            "weights_unknown_key": ranking(**CASE, empirical_weights={"ETLP": 1.0}),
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
    s = b["scores"]
    hand = {"TLP": "0.40 × 100 + 0.30 × 73.333 + 0.20 × 80 + 0.10 × 90 = 87.000",
            "FPSO": "0.40 × 100 + 0.30 × 73.333 + 0.20 × 80 + 0.10 × 80 = 86.000",
            "Semi": "0.40 × 89.6 + 0.30 × 73.333 + 0.20 × 80 + 0.10 × 85 = 82.340",
            "Subsea_Tieback": "0.40 × 100 + 0.30 × 75 + 0.20 × 23.333 + 0.10 × 80 = 75.167",
            "Spar": "896 m is below the 1200 m lower limit: 0"}
    rank_rows = "".join(
        f"<tr><td>{esc(h)}</td><td>{esc(hand[h])}</td><td>{s[h]:.2f}</td>"
        f"<td>{b['capex_usd_bn'][h][0]:g} to {b['capex_usd_bn'][h][1]:g}</td></tr>" for h in b["order"])

    def probe(key):
        r = p[key]
        if "refused" in r:
            return f"refused ({r['refused']})"
        return ", ".join(f"{h} {r['scores'][h]:.2f}" for h in r["order"]) + f"; selected {r['selected']}"

    probe_rows = "".join(f"<tr><td>{esc(label)}</td><td>{esc(probe(key))}</td></tr>" for label, key in (
        ("Distance 9.99 km", "distance_9p99_km"),
        ("Distance 10 km", "distance_10_km"),
        ("Distance None (no infrastructure)", "distance_none"),
        ("water_depth=True", "water_depth_true"),
        ("empirical_weights {TLP: 0.5}", "weights_tlp_0p5"),
        ("empirical_weights {'Subsea Tieback': 1.0}", "weights_tieback_space"),
        ("empirical_weights {ETLP: 1.0}", "weights_unknown_key")))
    page = f"""<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>field_development module report: host concept ranking</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>field_development module report: host concept ranking</h1>
<p>Weighted screening scores for five offshore host types, through the public API; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For an invented field at 896 m water depth with 100 MMbbl of oil and existing infrastructure 50 km away, <code>concept_selection</code> ranks TLP {s['TLP']:.2f}, FPSO {s['FPSO']:.2f}, Semi {s['Semi']:.2f}, Subsea_Tieback {s['Subsea_Tieback']:.2f} and Spar {s['Spar']:.2f}, and selects {esc(b['selected'])}. Each score equals the hand-weighted sum in Table 3 to 0.01 [H, S, T].</p>
<p>The scores rank options against the module's own thresholds and weights. Those values are not established against a published source (finding F1), so a ranking is a screening aid and not a concept decision. Revision B records that PR #8964 closed F3 and narrowed F4; three findings stay open and F4 is open in part (section 8).</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>This report covers <code>concept_selection.py</code> in <code>src/digitalmodel/field_development</code>, one of the follow-up groups listed for issue #7104. <code>concept_screening.py</code>, <code>screening.py</code> and <code>benchmarks.py</code> call or feed it and are outside this report. The CAPEX ranges come from <code>capex_estimator.reference_capex_range</code>, whose docstring states that they are an unsourced screening assumption [S].</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are invented [H]: water depth 896 m, recoverable reserves 100 MMbbl, distance to infrastructure 50 km, fluid oil. They match the example in the docstring of the <code>concept_selection</code> function [S].</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>For each of TLP, Spar, Semi, FPSO and Subsea_Tieback the score is 0.40 × depth + 0.30 × reservoir + 0.20 × distance + 0.10 × fluid, each part on 0 to 100. A depth outside the host's limits, or a tieback with no distance (None or infinite), scores 0. Inside the limits the depth part is 100 in the optimal band and ramps linearly from 60 at a limit to 100 at the band. Standalone reservoir parts are 30 below 50 MMbbl, 60 to 100 from 50 to 200 MMbbl and 100 above; the tieback part is 100 to 50 MMbbl, falls to 50 at 150 MMbbl and then by 1 per 10 MMbbl to a floor of 5. Standalone distance parts are 70 for None, 60 below 10 km and 80 from 10 km; the tieback part is 100 to 15 km, 60 at 30 km, 5 at 60 km and then falls by 0.1 per km to 0. Optional empirical weights give 0.90 × score + 0.10 × 100 × weight for feasible hosts. Scores are rounded to 0.01 and sorted with a stable sort, so ties keep the order TLP, Spar, Semi, FPSO, Subsea_Tieback [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 2. Top-level public names of concept_selection.py.</p>
<h2 id="s5">5. Worked example</h2>
<p>Depth parts: 896 m lies in the optimal bands of TLP (500 to 1600 m), FPSO (800 to 2500 m) and Subsea_Tieback (100 to 2000 m), so each scores 100. For Semi, 896 m lies between the 600 m limit and the 1000 m band: 60 + 40 × (896 − 600)/(1000 − 600) = 89.6. Spar's lower limit is 1200 m, so Spar scores 0 [H].</p>
<p>Reservoir parts: standalone 60 + 40 × (100 − 50)/(200 − 50) = 73.333; tieback 100 − 50 × (100 − 50)/(150 − 50) = 75. Distance parts: standalone 80 at 50 km; tieback 60 − 55 × (50 − 30)/(60 − 30) = 23.333. Fluid parts for oil: TLP 90, Semi 85, FPSO 80, Subsea_Tieback 80 [H].</p>
<table><thead><tr><th>Host</th><th>Hand calculation</th><th>API score</th><th>CAPEX range, USD bn (unsourced)</th></tr></thead><tbody>{rank_rows}</tbody></table>
<p class="caption">Table 3. Hand-weighted scores against the API for the invented case.</p>
<p>With empirical weights {{TLP: 0.5}}, TLP becomes 0.90 × 87 + 0.10 × 50 = 83.3 and the other feasible hosts 0.90 × their score (FPSO 77.4) [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_field_development_concept_selection_module_report.py</code> writes the parts and weights out independently and checks them against the API replay and the committed <a href="results.json">results.json</a>. A perturbed score must fail the oracle, the report must rebuild byte for byte and the manifest digests must match [T]. <code>tests/field_development/test_concept_selection.py</code> covers the input refusals and the ranking contract [T]. The comparator is a hand calculation of the same weighted sum; no published concept decision is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Probe</th><th>Ranking</th></tr></thead><tbody>{probe_rows}</tbody></table>
<p class="caption">Table 4. API probes behind findings F2 to F4.</p>
<p><a href="results.json">results.json</a> keeps every score and the top rationale string.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, open.</b> The depth limits and bands, reservoir and distance thresholds, fluid weights and the 0.40/0.30/0.20/0.10 weighting are not established against a published source. The module docstring names a SubseaIQ scan file that is not in this repository, and the summary's analogue depths (for example Mars, TLP, 896 m) carry no locator [S].</li>
<li><b>F2, open.</b> From 9.99 to 10 km the standalone distance score rises from 60 to 80. At 896 m, TLP, FPSO and Semi each gain 4.00 points (0.20 × 20). Spar stays at 0.00 because 896 m is below the model’s 1200 m depth limit for Spar ({esc(probe('distance_9p99_km'))} against {esc(probe('distance_10_km'))}) [S, T].</li>
<li><b>F3, closed (revision B).</b> <code>water_depth=True</code> was accepted as 1 m and returned "no feasible host"; it is now {esc(probe('water_depth_true'))} [T].</li>
<li><b>F4, open in part.</b> Weight keys now match a host ignoring case and separator, so "Subsea Tieback" with a space weights Subsea_Tieback ({esc(probe('weights_tieback_space'))}). A key naming no host, such as ETLP, is still ignored without a warning; every feasible host then scores 0.90 × its score ({esc(probe('weights_unknown_key'))}) [T].</li>
<li><b>F5, open.</b> <code>concept_selection</code> accepts positive infinity as "no infrastructure". The rationale prints "inf km" and the standalone distance part is 80 for positive infinity and 70 for None. <code>concept_selection_with_benchmarks</code> rejects infinite distances before ranking. Pass None for no nearby infrastructure [S].</li>
<li>NOT_EVALUATED: Dry_Tree_Unit (not ranked by this API); <code>concept_selection_with_benchmarks</code> on real SubseaIQ data (none bundled); CAPEX ranges (unsourced by their own docstring).</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>Cited depth ranges per host type, with a locator for each limit, should replace the GoM defaults before a ranking is quoted. F2, F4 (the warning for a key naming no host) and F5 are small code changes, each with a test. The remaining #7104 groups include <code>concept_screening.py</code>, <code>screening.py</code>, the layout and schematic modules, <code>benchmarks.py</code> and the subsea modules.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Invented inputs and the arithmetic in section 5.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6 and the probes in Table 4.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
<h3>Continual improvement</h3>
<p>Keep the distance rules in Table 2 aligned with both entry points as the benchmark model evolves.</p>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>"""
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# field_development module report: host concept ranking

The [module report](index.html) reviews
`src/digitalmodel/field_development/concept_selection.py`: weighted screening
scores for five offshore host types from water depth, reserves, distance to
infrastructure and fluid. It works an invented case by hand and through the
public API. Revision B records that PR #8964 closed F3 and narrowed F4. The thresholds
and weights are not established against a published source.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_concept_selection_module_report.py --output-dir docs/reports/modules/field_development_concept_selection
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_concept_selection_module_report.py` checks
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
