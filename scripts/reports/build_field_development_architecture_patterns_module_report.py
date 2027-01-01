# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the field_development module report: subsea architecture pattern statistics (#7104)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/field_development"
CORE = ("architecture_patterns.py",)
OUT = "docs/reports/modules/field_development_architecture_patterns"
CHANGES = [{
    "revision": "A", "date": "2026-12-29",
    "change": (
        "Initial module report for field_development/architecture_patterns.py: public API review of "
        "layout_distribution, tieback_stats_segmented, equipment_stats_by_concept and "
        "flowline_trends_by_depth, worked by hand on four synthetic project records. Fixes F1: "
        "layout_distribution and equipment_stats_by_concept grouped the raw concept text, so 'FPSO' "
        "and 'fpso' were separate rows while benchmarks.concept_probability_matrix merges them; both "
        "now use the same concept labels. Open finding F2: a metric with no data reports count 0 "
        "with min, max and mean 0."
    ),
}, {
    "revision": "B", "date": "2026-12-30",
    "change": (
        "Fixes F2 in the shared benchmarks._describe: a metric with no data reported count 0 with "
        "min, max and mean 0.0, so the Semi concept read as zero trees per project although no tree "
        "count was given. min, max and mean are now None (not established) when the count is 0; "
        "this applies to subsea_architecture_stats, tieback_stats_segmented, "
        "equipment_stats_by_concept and flowline_trends_by_depth. Metrics with data are unchanged."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in CORE] + [
    "src/digitalmodel/field_development/benchmarks.py",
    "tests/field_development/test_architecture_regions.py",
    "tests/field_development/test_architecture_patterns_concept_labels_7104.py",
    "tests/field_development/test_empty_metric_stats_7104.py",
    "scripts/reports/build_field_development_architecture_patterns_module_report.py",
    "tests/reporting/test_field_development_architecture_patterns_module_report.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "layout_distribution": ("projects (SubseaProject list).",
                            "Count of layout types per concept label; records missing either label are skipped."),
    "tieback_stats_segmented": ("projects; tieback_distance_km [km], water_depth_m [m], fluid_type, region.",
                                "count, min, max and mean tieback distance [km] by depth band, by fluid type "
                                "and by region, each partition independent."),
    "equipment_stats_by_concept": ("projects; num_trees, num_manifolds per record.",
                                   "count, min, max and mean trees and manifolds per project by concept label."),
    "flowline_trends_by_depth": ("projects; water_depth_m [m], flowline_diameter_in [in], flowline_material.",
                                 "Diameter statistics [in] and material counts by depth band, in band order."),
}
# [H] synthetic project records chosen for arithmetic only; not SubseaIQ data.
RECORDS = [
    {"name": "P1", "concept_type": "FPSO", "layout_type": "cluster", "water_depth_m": 1200.0,
     "tieback_distance_km": 20.0, "fluid_type": "oil", "region": "Region A", "num_trees": 4,
     "num_manifolds": 1, "flowline_diameter_in": 10.0, "flowline_material": "CRA"},
    {"name": "P2", "concept_type": "fpso", "layout_type": "cluster", "water_depth_m": 1300.0,
     "tieback_distance_km": 30.0, "fluid_type": "oil", "region": "Region A", "num_trees": 6,
     "num_manifolds": 2, "flowline_diameter_in": 12.0, "flowline_material": "carbon steel"},
    {"name": "P3", "concept_type": "Subsea tieback", "layout_type": "daisy chain", "water_depth_m": 500.0,
     "tieback_distance_km": 10.0, "fluid_type": "gas", "region": "Region B", "num_trees": 2,
     "flowline_diameter_in": 8.0, "flowline_material": "carbon steel"},
    {"name": "P4", "concept_type": "Semi", "layout_type": "cluster", "water_depth_m": 300.0,
     "num_manifolds": 3, "flowline_diameter_in": 14.0, "flowline_material": "carbon steel"},
]


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on the synthetic records."""
    from digitalmodel.field_development.architecture_patterns import (
        equipment_stats_by_concept,
        flowline_trends_by_depth,
        layout_distribution,
        tieback_stats_segmented,
    )
    from digitalmodel.field_development.benchmarks import concept_probability_matrix, load_projects

    projects = load_projects(RECORDS)
    return {
        "inputs": {"records": RECORDS},
        "layout_distribution": layout_distribution(projects),
        "tieback": tieback_stats_segmented(projects),
        "equipment": equipment_stats_by_concept(projects),
        "flowline": flowline_trends_by_depth(projects),
        "concept_probability_matrix": concept_probability_matrix(projects),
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


def stats(d):
    """One stats dict as count; min; max; mean; None (no data) is not established."""
    if d["count"] == 0:
        return "0; not established"
    return f"{d['count']}; {d['min']:g}; {d['max']:g}; {d['mean']:g}"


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
    tb, eq, fl = data["tieback"], data["equipment"], data["flowline"]
    record_rows = "".join(
        f"<tr><td>{esc(r['name'])}</td><td>{esc(r['concept_type'])}</td><td>{esc(r['layout_type'])}</td>"
        f"<td>{r['water_depth_m']:g}</td><td>{r.get('tieback_distance_km', '-')}</td>"
        f"<td>{esc(r.get('fluid_type', '-'))}; {esc(r.get('region', '-'))}</td>"
        f"<td>{r.get('num_trees', '-')}; {r.get('num_manifolds', '-')}</td>"
        f"<td>{r['flowline_diameter_in']:g}; {esc(r['flowline_material'])}</td></tr>" for r in RECORDS)
    rows = []
    for concept, layouts in data["layout_distribution"].items():
        rows.append(("layout_distribution", concept, ", ".join(f"{k} {v}" for k, v in layouts.items())))
    for part in ("by_depth_band", "by_fluid_type", "by_region"):
        for key, d in tb[part].items():
            rows.append((f"tieback {part}", key, stats(d) + " km"))
    for concept, d in eq.items():
        rows.append(("trees per project", concept, stats(d["trees_per_project"])))
        rows.append(("manifolds per project", concept, stats(d["manifolds_per_project"])))
    for band, d in fl.items():
        rows.append(("flowline diameter", band, stats(d["diameter"]) + " in"))
        rows.append(("flowline materials", band, ", ".join(f"{k} {v}" for k, v in d["materials"].items())))
    result_rows = "".join(f"<tr><td>{esc(a)}</td><td>{esc(b)}</td><td>{esc(c)}</td></tr>" for a, b, c in rows)
    page = f"""<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>field_development module report: subsea architecture pattern statistics</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>field_development module report: subsea architecture pattern statistics</h1>
<p>Layout, tieback, equipment and flowline statistics over project records the caller supplies, through the public API; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For four synthetic project records, the FPSO pair (labelled "FPSO" and "fpso") has a mean tieback of {tb['by_depth_band']['800-1500m']['mean']:g} km in the 800-1500 m band. It has {eq['FPSO']['trees_per_project']['mean']:g} trees and {eq['FPSO']['manifolds_per_project']['mean']:g} manifolds per project, and both flowline depth bands have a mean diameter of 11 in. Every value equals the hand count or mean in section 5 [H, S, T].</p>
<p>Fix F1: <code>layout_distribution</code> and <code>equipment_stats_by_concept</code> grouped the raw concept text, so "FPSO" and "fpso" were two rows while <code>benchmarks.concept_probability_matrix</code> counts them as one concept. Both functions now use the same concept labels. Revision B fixes F2: a metric with no data reports count 0 with min, max and mean not established (None) instead of 0 [S, T].</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>This report covers <code>architecture_patterns.py</code> in <code>src/digitalmodel/field_development</code>, one of the subsea modules issue #7104 lists as not yet in a report. It summarises <code>SubseaProject</code> records from <code>benchmarks.py</code>; the depth bands, <code>_classify_depth</code>, <code>_describe</code> and the concept labels come from that module [S]. <code>benchmarks.py</code> itself is outside this report.</p>
<h2 id="s3">3. Input basis</h2>
<table><thead><tr><th>Record</th><th>Concept</th><th>Layout</th><th>Depth [m]</th><th>Tieback [km]</th><th>Fluid; region</th><th>Trees; manifolds</th><th>Flowline [in]; material</th></tr></thead><tbody>{record_rows}</tbody></table>
<p class="caption">Table 2. Synthetic project records, chosen for arithmetic only [H]; they are not SubseaIQ or field data.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Depth bands are 0-300, 300-800, 800-1500 and 1500 m and deeper, each closed below and open above, so 300 m falls in 300-800 m. Statistics are count, min, max and arithmetic mean of the records that carry the field. Concept labels are merged ignoring case and separators, as in <code>concept_probability_matrix</code>; layout, fluid, region and material labels are used verbatim [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Top-level public names of architecture_patterns.py.</p>
<h2 id="s5">5. Worked example</h2>
<p>Layouts: FPSO (P1 "FPSO", P2 "fpso") 2 cluster; Subsea Tieback (P3) 1 daisy chain; Semi (P4) 1 cluster. Tieback by depth band: 800-1500 m holds P1 and P2, (20 + 30) / 2 = 25 km; 300-800 m holds P3, 10 km; P4 has no tieback. By fluid: oil 20 and 30 km, mean 25; gas 10 km. By region: Region A 25 km mean; Region B 10 km. Trees: FPSO (4 + 6) / 2 = 5; Subsea Tieback 2; Semi has no tree count (count 0). Manifolds: FPSO (1 + 2) / 2 = 1.5; Semi 3; Subsea Tieback has none (count 0). Flowlines: 300-800 m holds P3 (8 in) and P4 (300 m, 14 in), mean 11 in, carbon steel 2; 800-1500 m holds P1 (10 in, CRA) and P2 (12 in, carbon steel), mean 11 in [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_field_development_architecture_patterns_module_report.py</code> writes these counts and means out independently and checks them against the API replay and the committed <a href="results.json">results.json</a>. A result that splits the FPSO pair again must fail the oracle. The report must rebuild byte for byte, and the manifest digests must match [T]. <code>tests/field_development/test_architecture_patterns_concept_labels_7104.py</code> pins F1, and it failed on the unfixed code [T]. The comparator is counting by hand; no SubseaIQ record is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Statistic</th><th>Group</th><th>API value (count; min; max; mean)</th></tr></thead><tbody>{result_rows}</tbody></table>
<p class="caption">Table 4. Statistics of the synthetic records through the public API.</p>
<p><a href="results.json">results.json</a> keeps the unrounded API outputs and the matching <code>concept_probability_matrix</code>.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>layout_distribution</code> and <code>equipment_stats_by_concept</code> keyed rows on the raw <code>concept_type</code>. "FPSO" and "fpso" were two concepts, and a blank label was a concept of its own, while <code>concept_probability_matrix</code> merges spellings and treats blank text as missing. Both functions now call the same <code>_concept_label</code> [S, T].</li>
<li><b>F2, fixed (revision B).</b> <code>_describe</code> of an empty list returned count 0 with min, max and mean 0.0, so "Semi trees per project" read as zero trees, although no tree count was given. The shared helper of <code>benchmarks.py</code> now returns min, max and mean None when the count is 0, for every caller: <code>subsea_architecture_stats</code> and the three statistics functions of this module. Metrics with data are unchanged [S, T].</li>
<li>Layout, fluid, region and material labels are used verbatim, so spelling variants of these split rows [S].</li>
<li>NOT_EVALUATED: any SubseaIQ or field record set, sample-size adequacy, and any trend fit. The outputs are descriptive counts and means of the records supplied.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>The remaining #7104 groups include <code>subsea_bridge.py</code>, the layout and schematic modules, <code>benchmarks.py</code> and <code>fdp_summary</code>.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic records and the arithmetic in section 5.</li>
<li>[S] Module source and benchmarks.py; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>"""
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# field_development module report: subsea architecture pattern statistics

The [module report](index.html) reviews
`src/digitalmodel/field_development/architecture_patterns.py`: layout, tieback,
equipment and flowline statistics over project records the caller supplies. It
works four synthetic records by hand and through the public API, and fixes F1:
concept labels are now merged as in `benchmarks.concept_probability_matrix`
("FPSO" and "fpso" are one concept). Revision B fixes F2: a metric with no
data has min, max and mean None (not established), not zero.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_architecture_patterns_module_report.py --output-dir docs/reports/modules/field_development_architecture_patterns
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_architecture_patterns_module_report.py` checks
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
