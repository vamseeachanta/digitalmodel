# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the field_development module report: schedule-benchmark timeline (#7104)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/field_development"
CORE = ("timeline.py",)
CHANGES = [{
    "revision": "A", "date": "2026-12-26",
    "change": (
        "Initial module report for field_development/timeline.py: public API review, "
        "six synthetic project timelines worked by hand for the four phase pairs, overall "
        "and by concept type, with the exclusive percentile rule written out. No "
        "correctness defect was found, so no code is changed; four open findings are recorded."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": "Exclude nonpositive calendar years before computing phase durations.",
}]
SOURCES = [f"{PACKAGE}/{name}" for name in CORE] + [
    f"{PACKAGE}/benchmarks.py",
    "scripts/reports/build_field_development_timeline_module_report.py",
    "tests/reporting/test_field_development_timeline_module_report.py",
    "tests/field_development/test_field_input_domains.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "SchedulePercentiles": ("-", "P10, P50 and P90 [y], or None for an empty phase."),
    "DurationStats": ("-", "SchedulePercentiles plus the integer count and the mean [y]."),
    "timeline_duration_stats": ("SubseaProject list with optional concept, FEED, FID and first-oil years [calendar year].",
                                "DurationStats for each of the four phase pairs [y]."),
    "duration_stats_by_concept_type": ("As timeline_duration_stats; projects without a concept type are left out.",
                                       "DurationStats per phase pair for each concept type, types sorted."),
    "schedule_distributions": ("As timeline_duration_stats.", "Percentile columns only, per phase pair [y]."),
}
PAIRS = (("concept_to_feed", "Concept to FEED"), ("feed_to_fid", "FEED to FID"),
         ("fid_to_first_oil", "FID to first oil"), ("concept_to_first_oil", "Concept to first oil"))
YEARS = ("year_concept", "year_feed", "year_fid", "year_first_oil")
# [H] synthetic records, chosen for clean hand arithmetic; not real projects.
PROJECTS = [
    {"name": "P1", "concept_type": "FPSO", "year_concept": 2010, "year_feed": 2012, "year_fid": 2013, "year_first_oil": 2017},
    {"name": "P2", "concept_type": "FPSO", "year_concept": 2011, "year_feed": 2012, "year_fid": 2014, "year_first_oil": 2018},
    {"name": "P3", "concept_type": "TLP", "year_concept": 2008, "year_feed": 2010, "year_fid": 2011, "year_first_oil": 2014},
    {"name": "P4", "concept_type": "Subsea Tieback", "year_concept": 2015, "year_feed": 2015, "year_fid": 2016, "year_first_oil": 2018},
    {"name": "P5", "concept_type": "Subsea Tieback", "year_concept": 2014, "year_feed": None, "year_fid": 2015, "year_first_oil": 2017},
    {"name": "P6", "concept_type": None, "year_concept": 2012, "year_feed": 2011, "year_fid": 2013, "year_first_oil": None},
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
    from digitalmodel.field_development.benchmarks import SubseaProject
    from digitalmodel.field_development.timeline import (
        duration_stats_by_concept_type, schedule_distributions, timeline_duration_stats,
    )

    projects = [SubseaProject(**p) for p in PROJECTS]
    return {
        "inputs": {"projects": PROJECTS},
        "all": {k: dict(v) for k, v in timeline_duration_stats(projects).items()},
        "by_concept_type": {t: {k: dict(v) for k, v in s.items()}
                            for t, s in duration_stats_by_concept_type(projects).items()},
        "distributions": {k: dict(v) for k, v in schedule_distributions(projects).items()},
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


def num(value):
    return "None" if value is None else f"{value:.2f}"


def stat_rows(stats):
    return "".join(
        f"<tr><td>{label}</td><td>{stats[key]['count']}</td><td>{num(stats[key]['mean'])}</td>"
        f"<td>{num(stats[key]['p10'])}</td><td>{num(stats[key]['p50'])}</td><td>{num(stats[key]['p90'])}</td></tr>"
        for key, label in PAIRS)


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
    input_rows = "".join(
        f"<tr><td>{p['name']}</td><td>{esc(p['concept_type'] or 'None')}</td>"
        + "".join(f"<td>{p[y] if p[y] is not None else 'None'}</td>" for y in YEARS) + "</tr>"
        for p in PROJECTS)
    by_type = "".join(
        f"<h3>{esc(t)}</h3><table><thead><tr><th>Phase</th><th>Count</th><th>Mean [y]</th><th>P10 [y]</th>"
        f"<th>P50 [y]</th><th>P90 [y]</th></tr></thead><tbody>{stat_rows(s)}</tbody></table>"
        f'<p class="caption">Table {5 + k}. {esc(t)} projects only, from the public API.</p>'
        for k, (t, s) in enumerate(data["by_concept_type"].items()))
    a = data["all"]
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>field_development module report: schedule-benchmark timeline</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>field_development module report: schedule-benchmark timeline</h1>
<p>Phase durations between concept, FEED, FID and first oil, with P10, P50 and P90 across projects and by concept type, through the public API; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For six synthetic project timelines, the FID to first-oil duration has {a['fid_to_first_oil']['count']} observations with a mean of {num(a['fid_to_first_oil']['mean'])} years and P10, P50 and P90 of {num(a['fid_to_first_oil']['p10'])}, {num(a['fid_to_first_oil']['p50'])} and {num(a['fid_to_first_oil']['p90'])} years [H, S]. The concept to FEED duration has a P10 of {num(a['concept_to_feed']['p10'])} years: the module's exclusive percentile rule extrapolates past the smallest of four observations. That value is a convention of the statistic, not a negative duration (F2). Every value agrees with the hand calculation in section 5 to a relative 1e-12 [T].</p>
<p>Exclude nonpositive calendar years before computing phase durations. Four open findings are recorded in section 8.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>This report covers <code>src/digitalmodel/field_development/timeline.py</code>, one of the follow-up groups listed by the production-profile report in <a href="../field_development/index.html">docs/reports/modules/field_development</a>. The module reads the four year fields of <code>SubseaProject</code> from <code>benchmarks.py</code>. The rest of <code>benchmarks.py</code> (concept prediction, layout and tieback statistics) is not covered here [S].</p>
<h2 id="s3">3. Input basis</h2>
<p>All six records are synthetic and chosen for clean hand arithmetic [H]. They describe no real project. P5 has no FEED year. P6 has a FEED year before its concept year and no concept type, so it tests the reversed-pair exclusion and the concept-type filter [H].</p>
<table><thead><tr><th>Record</th><th>Concept type</th><th>Concept</th><th>FEED</th><th>FID</th><th>First oil</th></tr></thead><tbody>{input_rows}</tbody></table>
<p class="caption">Table 2. Synthetic project years (calendar year), with sources [H].</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>A phase duration is the difference of two whole calendar years. It is kept when both years are present and positive and the later year is not earlier than the first, so a same-year transition counts as 0 years and a reversed pair is dropped [S]. For each phase the module returns the count, the mean and the P10, P50 and P90 from <code>statistics.quantiles(values, n=10)</code> with the default exclusive method [S, R1]. The value at probability p sits at position (n + 1) p of the sorted sample. The bracketing pair is clamped to the first or last pair, so the straight line through that pair extrapolates beyond the observed ends for small samples [R1]. An empty phase gives count 0 and None; a single value is returned for every percentile [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Top-level public names of timeline.py.</p>
<h2 id="s5">5. Worked example</h2>
<p>Concept to FEED: P1 to P4 give 2, 1, 2 and 0 years. P5 has no FEED year and P6 is reversed (2011 before 2012), so n = 4 and the sorted sample is (0, 1, 2, 2). The positions for P10, P50 and P90 are 0.5, 2.5 and 4.5. P10 = 0 + (0.5 − 1) × (1 − 0) = −0.5; P50 = 1 + 0.5 × (2 − 1) = 1.5; P90 = 2 + 1.5 × (2 − 2) = 2.0; mean = 5 / 4 = 1.25 years [H].</p>
<p>FID to first oil: P1 to P5 give 4, 4, 3, 2 and 2 years; P6 has no first-oil year. The sorted sample (2, 2, 3, 4, 4) has positions 0.6, 3 and 5.4, so P10 = 2.0, P50 = 3.0 and P90 = 4.0; mean = 15 / 5 = 3.0 years [H].</p>
<p>By concept type, P6 is left out because it has no type. The single TLP record gives 6 years from concept to first oil for every percentile [H, S].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_field_development_timeline_module_report.py</code> writes the duration filter and the exclusive percentile rule out independently of <code>statistics</code>. It checks every phase overall, by concept type and in the distributions against the API replay and against the committed <a href="results.json">results.json</a>, with the two worked phases also as written-out numbers. A perturbed value must fail the oracle, the report must rebuild byte for byte and the manifest digests must match [T]. The comparator is a hand calculation of the same statistic. No published schedule benchmark is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Phase</th><th>Count</th><th>Mean [y]</th><th>P10 [y]</th><th>P50 [y]</th><th>P90 [y]</th></tr></thead><tbody>{stat_rows(a)}</tbody></table>
<p class="caption">Table 4. All six records, from timeline_duration_stats.</p>
<p><code>schedule_distributions</code> returns the same P10, P50 and P90 as Table 4 [S, T].</p>
{by_type}
<p>Displayed values are rounded to two decimals; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, open.</b> A reversed year pair is dropped without a record. The count shows how many pairs were used but not how many were rejected, so a data-entry error is not visible to the caller [S].</li>
<li><b>F2, open.</b> With 2 to 8 observations, P10 and P90 can fall outside the observed range, as the −0.5 year P10 in section 5 shows. The docstring states this. A caller who needs bounded percentiles should use the inclusive method, which the module does not offer [S, R1].</li>
<li><b>F3, open.</b> Years are whole calendar years, so every duration has a resolution of one year and a same-year transition reads as 0 years [S].</li>
<li><b>F4, open.</b> Each phase pair is filtered on its own. Concept to first oil can have a different count from the three phases it spans, and its percentiles are not the sum of theirs [S].</li>
<li>NOT_EVALUATED: schedule benchmarks from real project data, and the SubseaIQ scrape that fills <code>SubseaProject</code>.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F1 should be settled by returning the number of rejected pairs next to the count, with a test. The other follow-up groups listed in the production-profile report remain, including the rest of <code>benchmarks.py</code>.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[R1] Python Software Foundation, Python 3.12 standard library documentation, <code>statistics.quantiles</code>, method "exclusive", <code>https://docs.python.org/3.12/library/statistics.html#statistics.quantiles</code>.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test file named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# field_development module report: schedule-benchmark timeline

The [module report](index.html) reviews
`src/digitalmodel/field_development/timeline.py`: phase durations between
concept, FEED, FID and first oil, with P10, P50 and P90 across projects and by
concept type. It works six synthetic project timelines by hand and through the
public API. No correctness defect was found; four open findings are recorded.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_timeline_module_report.py --output-dir docs/reports/modules/field_development_timeline
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_timeline_module_report.py` checks the
hand calculation against `results.json`, a byte-identical rebuild and the manifest.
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
