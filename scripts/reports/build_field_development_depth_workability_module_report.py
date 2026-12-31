# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the field_development module report: host type by water depth workability (#7104)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/field_development"
CORE = ("depth_workability.py",)
CHANGES = [{
    "revision": "A", "date": "2026-12-27",
    "change": (
        "Initial module report for field_development/depth_workability.py: public API "
        "review, a host by depth map for the dry-tree hosts (TLP, Spar, dry-tree unit) at "
        "six synthetic depths, the depth gaps it leaves, the band-edge tolerance and the "
        "CAPEX and schedule envelope, all worked by hand. No code change and no published "
        "value change; three open findings are recorded."
    ),
}, {
    "revision": "B", "date": "2026-12-29",
    "change": (
        "Section 4 now distinguishes the 0.4 capacity exponent for subsea tiebacks "
        "from the 0.6 exponent for floating hosts. The calculated values are unchanged."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in CORE] + [
    f"{PACKAGE}/concept_selection.py",
    f"{PACKAGE}/capex_estimator.py",
    f"{PACKAGE}/data/concept_params.yml",
    "scripts/reports/build_field_development_depth_workability_module_report.py",
    "tests/reporting/test_field_development_depth_workability_module_report.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "DepthWorkability": ("-", "Host type, depth [m] and [ft], status and the hard and optimal bands [m]."),
    "depth_workability_map": ("Depths [m], 1-D; host types or names, optional.",
                              "One DepthWorkability per host and depth, hosts outer."),
    "uncovered_depths": ("Depths [m]; host types, optional; need 'optimal' or 'inside'.",
                         "Depths [m] at which no listed host reaches the need level."),
    "depth_workability_table": ("Depths [m]; host types, optional.", "Markdown table, one row per host."),
    "DepthEnvelope": ("-", "Host type, depth [m], status, CAPEX (low, base, high) [USD bn] and schedule [weeks]."),
    "depth_cost_schedule_envelope": ("Depths [m], capacity [bopd], well count, host types, tieback distance [km].",
                                     "One DepthEnvelope per host and depth; None outside the hard band."),
    "depth_workability_figure": ("Host types, maximum depth [m], output path, all optional.",
                                 "matplotlib Figure of the bands and the optimal gaps."),
}
# [H] synthetic inputs, chosen to fall on each side of the band edges; no real field.
HOSTS = ["TLP", "Spar", "Dry_Tree_Unit"]
MAP_DEPTHS_M = [250.0, 400.0, 1000.0, 1700.0, 2450.0, 2800.0]
ENVELOPE = {"hosts": ["TLP", "Spar"], "depths_m": [1000.0, 1700.0],
            "capacity_bopd": 100000, "well_count": 10}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on the synthetic cases, with host types given as strings."""
    from digitalmodel.field_development.depth_workability import (
        depth_cost_schedule_envelope,
        depth_workability_map,
        depth_workability_table,
        uncovered_depths,
    )

    rows = [{"host_type": r.host_type.value, "water_depth_m": r.water_depth_m,
             "water_depth_ft": r.water_depth_ft, "status": r.status,
             "hard_band_m": list(r.hard_band_m), "optimal_band_m": list(r.optimal_band_m)}
            for r in depth_workability_map(MAP_DEPTHS_M, HOSTS)]
    edge = 0.0
    for _ in range(3000):
        edge += 0.1
    envelope = [{"host_type": e.host_type.value, "water_depth_m": e.water_depth_m, "status": e.status,
                 "capex_usd_bn": None if e.capex_usd_bn is None else list(e.capex_usd_bn),
                 "schedule_weeks": e.schedule_weeks}
                for e in depth_cost_schedule_envelope(ENVELOPE["depths_m"], ENVELOPE["capacity_bopd"],
                                                      ENVELOPE["well_count"], ENVELOPE["hosts"])]
    return {
        "inputs": {"hosts": HOSTS, "map_depths_m": MAP_DEPTHS_M, "envelope": ENVELOPE},
        "map": rows,
        "uncovered_optimal_m": uncovered_depths(MAP_DEPTHS_M, HOSTS),
        "uncovered_inside_m": uncovered_depths(MAP_DEPTHS_M, HOSTS, need="inside"),
        "edge_case": {"host_type": "TLP", "depth_m": edge,
                      "status": depth_workability_map([edge], ["TLP"])[0].status},
        "envelope": envelope,
        "table_markdown": depth_workability_table(ENVELOPE["depths_m"], ENVELOPE["hosts"]),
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


def band(values):
    return f"{values[0]:,.0f} to {values[1]:,.0f}"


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
    first = {r["host_type"]: r for r in data["map"]}
    band_rows = "".join(
        f"<tr><td>{esc(h)}</td><td>{band(first[h]['hard_band_m'])}</td><td>{band(first[h]['optimal_band_m'])}</td></tr>"
        for h in HOSTS)
    heads = "".join(f"<th>{d:,.0f} m ({d / 0.3048:,.0f} ft)</th>" for d in MAP_DEPTHS_M)
    n = len(MAP_DEPTHS_M)
    map_rows = "".join(
        f"<tr><td>{esc(h)}</td>" + "".join(f"<td>{esc(r['status'])}</td>" for r in data["map"][k * n:(k + 1) * n])
        + "</tr>" for k, h in enumerate(HOSTS))

    def capex(e):
        return "None" if e["capex_usd_bn"] is None else ", ".join(f"{v:.3f}" for v in e["capex_usd_bn"])

    def weeks(e):
        return "None" if e["schedule_weeks"] is None else f"{e['schedule_weeks']:.1f}"

    env_rows = "".join(
        f"<tr><td>{esc(e['host_type'])}</td><td>{e['water_depth_m']:,.0f}</td><td>{esc(e['status'])}</td>"
        f"<td>{capex(e)}</td><td>{weeks(e)}</td></tr>" for e in data["envelope"])
    gap = ", ".join(f"{d:,.0f}" for d in data["uncovered_optimal_m"])
    inside = ", ".join(f"{d:,.0f}" for d in data["uncovered_inside_m"])
    edge = data["edge_case"]
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>field_development module report: host type by water depth workability</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>field_development module report: host type by water depth workability</h1>
<p>Whether a water depth lies in a host type's optimal band, its hard band only (marginal) or outside it, the depth gaps a host set leaves, and the screening CAPEX and schedule per in-band row, through the public API; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the dry-tree hosts (TLP, Spar and dry-tree unit) at six synthetic depths from 250 m to 2800 m, every status agrees with a hand comparison against the bands of <code>concept_selection.py</code> [H, S, T]. No dry-tree host has an optimal band at {gap} m: the TLP optimal band starts at 500 m and the Spar band ends at 2500 m. Only {inside} m lies outside every hard band. A TLP at 1700 m is marginal, with a base CAPEX of 4.120 USD bn (4.0 × 1.03) and 350.0 weeks to first oil [H]. The depth bands are generic Gulf of Mexico screening defaults and are not sourced; this report checks the classification and the arithmetic, not the band limits.</p>
<p>No defect needed a code change. Three open findings are recorded in section 8.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>This report covers <code>depth_workability.py</code> in <code>src/digitalmodel/field_development</code>, one of the follow-up groups listed for issue #7104. It reads <code>_DEPTH_LIMITS</code> and <code>_OPTIMAL_DEPTH</code> from <code>concept_selection.py</code> and adds no depth numbers [S]. The CAPEX of the envelope is <code>estimate_capex</code>, reviewed in <a href="../field_development_cost_estimators/index.html">the cost estimators report</a>; the schedule is <code>estimate_schedule_weeks</code> of <code>concept_screening.py</code> with the shipped <code>concept_params.yml</code>. <code>depth_workability_figure</code> is listed in the inventory and not exercised here.</p>
<h2 id="s3">3. Input basis</h2>
<p>All cases are synthetic [H]. Host types are passed as strings. The map depths are {", ".join(f"{d:,.0f}" for d in MAP_DEPTHS_M)} m, chosen to fall below, inside and above the band edges. The envelope uses the TLP and the Spar at 1000 m and 1700 m, 100,000 bopd and 10 wells, with <code>money_year=None</code>.</p>
<table><thead><tr><th>Host type</th><th>Hard band [m]</th><th>Optimal band [m]</th></tr></thead><tbody>{band_rows}</tbody></table>
<p class="caption">Table 2. Screening depth bands from concept_selection.py, both edges inclusive (generic GoM defaults, not sourced) [S].</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>A depth d is <i>outside</i> unless lo ≤ d ≤ hi on the hard band; inside it, <i>optimal</i> when it also lies in the optimal band, otherwise <i>marginal</i>. A depth within a relative 1e-9 of an edge counts as on it [S]. <code>uncovered_depths</code> keeps a depth when no listed host reaches <i>optimal</i> (or, with <code>need="inside"</code>, <i>optimal</i> or <i>marginal</i>) there [S]. The envelope calls <code>estimate_capex</code> and <code>estimate_schedule_weeks</code> for each in-band row only [S].</p>
<p>Floating hosts use the table CAPEX times (Q / 100,000)<sup>0.6</sup> times [1 + 0.00015 × max(0, d − 1500)]. Subsea tiebacks use the distance-dependent CAPEX times (Q / 100,000)<sup>0.4</sup> with no depth multiplier. Q is capacity in bopd and d is depth in metres. The schedule is 260 weeks × the host multiplier + 9 weeks per well, independent of depth [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Top-level public names of depth_workability.py.</p>
<h2 id="s5">5. Worked example</h2>
<p>TLP at 400 m: 300 ≤ 400 ≤ 1800, so inside the hard band; 400 &lt; 500, so not optimal: marginal [H]. Spar at 2800 m: inside 1200 to 3000 and above 2500: marginal. Dry-tree unit at 2450 m: inside 900 to 2600 and above 2400: marginal [H].</p>
<p>Gaps: at 250 m and 400 m no dry-tree host is optimal (TLP from 500 m, dry-tree unit from 1100 m, Spar from 1500 m); at 2800 m the Spar and dry-tree unit bands end at 2500 m and 2400 m. At 250 m all three are also outside their hard bands, the shallowest being the TLP at 300 m [H].</p>
<p>Edge: 3000 additions of 0.1 m give {edge['depth_m']!r} m, below 300 m by 3 × 10<sup>−13</sup> m. It lies within the relative 1e-9 tolerance of the TLP hard-band floor, so it is {esc(edge['status'])}, not outside [H, S].</p>
<p>Envelope: TLP at 1700 m, depth factor 1 + 0.00015 × 200 = 1.03 on (2.0, 4.0, 6.0) gives (2.060, 4.120, 6.180) USD bn; schedule 260 × 1.00 + 10 × 9 = 350.0 weeks. Spar at 1700 m: (3.090, 5.150, 7.210) USD bn and 260 × 1.05 + 90 = 363.0 weeks. Spar at 1000 m is outside, so both are None [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_field_development_depth_workability_module_report.py</code> writes the bands out independently of the module and checks every status, both gap lists, the edge case, the envelope and the Markdown table against the API replay and the committed <a href="results.json">results.json</a>. A perturbed status must fail the oracle, the report must rebuild byte for byte and the manifest digests must match [T]. The comparator is a hand classification on the same bands; no published host depth range is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Host type</th>{heads}</tr></thead><tbody>{map_rows}</tbody></table>
<p class="caption">Table 4. Status from depth_workability_map for the dry-tree hosts.</p>
<table><thead><tr><th>Host type</th><th>Water depth [m]</th><th>Status</th><th>CAPEX low, base, high [USD bn]</th><th>Schedule [weeks]</th></tr></thead><tbody>{env_rows}</tbody></table>
<p class="caption">Table 5. Envelope from depth_cost_schedule_envelope at 100,000 bopd and 10 wells, 2024 basis.</p>
<p><a href="results.json">results.json</a> keeps every map row with its feet value and bands, both gap lists, the edge case and the Markdown table from <code>depth_workability_table</code>.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, open.</b> A marginal row and an optimal row of the same host carry the same schedule. Subsea_Tieback CAPEX varies with distance and capacity (exponent 0.4) and is independent of depth. A reader of the table may still take a marginal row as costed for its depth [S].</li>
<li><b>F2, open.</b> The relative 1e-9 edge tolerance applies to the band edges only. <code>_depth_score</code> in <code>concept_selection.py</code> still compares strictly, so the map and the concept score can disagree for a depth within 1e-9 of an edge; the module docstring records this [S].</li>
<li><b>F3, open.</b> <code>depth_workability_table</code> formats the depth with <code>,g</code> (six significant figures), so two depths that differ below that resolution print the same header while the cells hold the unrounded statuses [S].</li>
<li>NOT_EVALUATED: the band limits themselves (generic GoM screening defaults, not sourced); <code>depth_workability_figure</code> (drawing only).</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>A cited source should replace each band edge before the map is used outside screening. F2 should be settled by giving <code>_depth_score</code> the same edge tolerance, with a test. The remaining #7104 groups include <code>cost_estimation.py</code>, the concept-selection modules and <code>rig_capability.py</code>.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test file named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# field_development module report: host type by water depth workability

The [module report](index.html) reviews
`src/digitalmodel/field_development/depth_workability.py`: whether a water
depth lies in a host type's optimal band, its hard band only (marginal) or
outside it, the depth gaps a host set leaves, and the screening CAPEX and
schedule per in-band row. It works synthetic cases for the dry-tree hosts by
hand and through the public API. No code change; three open findings are
recorded. The depth bands are screening defaults, not sourced.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_depth_workability_module_report.py --output-dir docs/reports/modules/field_development_depth_workability
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_depth_workability_module_report.py` checks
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
