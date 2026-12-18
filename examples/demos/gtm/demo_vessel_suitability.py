#!/usr/bin/env python3
"""Rank vessel classes for offshore operations and render a printable GTM report."""
from __future__ import annotations

import argparse
import json
from html import escape
from os.path import relpath
from pathlib import Path

import pandas as pd

from report_template import GTMReportBuilder
from vessel_suitability import rank_vessels

ROOT = Path(__file__).resolve().parent
BASELINE = ROOT / "inputs/vessel_suitability.json"
MATRIX = "vessel_comparison_matrix.json"
REPORT = "vessel_suitability_report.html"

_PRINT = """
<style>
@media print {
    .report-header, .data-table th { print-color-adjust: exact; }
    .report-header { padding: 1rem; }
    .report-header .case-badge, .report-header .meta { margin-top: .4rem; }
    .report-body, .report-footer { padding: .6rem 0; }
    .section, .data-table { margin-bottom: 1rem; }
    .section h2 { font-size: 1.1rem; margin-bottom: .5rem; }
    .data-table th, .data-table td { font-size: .75rem; padding: .28rem .45rem; }
    .section:not(:first-child):has(.operation), .section:has(.basis) { break-before: page; }
    tr { break-inside: avoid; }
}
</style>
"""


def compare(scenarios: list[dict]) -> dict:
    """Snapshot the inputs, checks and source notes needed for cache-only reports."""
    if not isinstance(scenarios, list) or not scenarios:
        raise ValueError("Expected a nonempty JSON list of scenarios")
    catalogs = {}
    cases = []
    for scenario in scenarios:
        if not isinstance(scenario, dict):
            raise ValueError("Expected an object for each scenario")
        filename = (
            "pipelay_vessels.json"
            if scenario.get("operation") == "pipelay"
            else "csv_hlv_vessels.json"
        )
        if filename not in catalogs:
            catalogs[filename] = json.loads((ROOT / "data" / filename).read_text(encoding="utf-8"))
        cases.append(
            {
                "requirements": scenario,
                "catalog": filename,
                "ranking": rank_vessels(scenario, catalogs[filename]),
            }
        )
    return {
        "scenarios": cases,
        "catalogs": {
            name: {
                "version": data["_version"],
                "sources": data["_sources"],
                "assumptions": data["_assumptions"],
            }
            for name, data in catalogs.items()
        },
    }


def _comparison(check: dict) -> str:
    """Display the screened value next to the inclusive limits."""
    if "required" in check:
        return escape(f"{check['value']} (needs {check['required']})")
    if "min" in check and "max" in check:
        limit = f"{check['min']:g}–{check['max']:g}"
    elif "min" in check:
        limit = f"min {check['min']:g}"
    else:
        limit = f"max {check['max']:g}"
    return f"{check['value']:g} ({limit})"


def _add_case(report: GTMReportBuilder, case: dict) -> None:
    s = case["requirements"]
    rows = case["ranking"]
    operation = s["operation"].replace("_", " ").capitalize()
    if s["operation"] == "pipelay":
        task = f"{s['pipe_od_in']:g} in OD · {s['lay_method']} · {s['tension_te']:g} t tension"
    else:
        task = f"{s['hook_load_te']:g} t hook load at {s['radius_m']:g} m radius"
    summary = [
        {
            "Rank": escape(str(row["rank"])),
            "Vessel class": escape(f"{row['name']} · {row['vessel_id']}"),
            "Screen": escape(row["go_nogo"]),
            "Score / 100": f"{row['suitability_score']:.1f}",
            "Limiting criteria": escape(", ".join(row["limiting_drivers"])),
        }
        for row in rows
    ]
    verdict = (
        f"{rows[0]['name']} leads the shortlist."
        if rows[0]["go_nogo"] == "GO"
        else "No candidate meets every requirement."
    )
    report.add_table(
        f'<span class="operation">{escape(operation)} · {s["water_depth_m"]:g} m water depth</span>',
        pd.DataFrame(summary),
        subtitle=f"<strong>{escape(verdict)}</strong> {escape(task)}",
        status_col="Screen",
    )
    # A radius outside the load chart leaves that candidate without an SWL.
    criteria = dict.fromkeys(key for row in rows for key in row["checks"])
    columns = {"Criterion": [escape(key) for key in criteria]}
    for row in rows:
        cells = []
        for key in criteria:
            check = row["checks"].get(key)
            cell = _comparison(check) if check else "Outside crane chart"
            if key in row["limiting_drivers"]:
                cell = f"<strong>{cell}</strong>"
            cells.append(cell)
        columns[escape(row["name"])] = cells
    report.add_table(
        "Operating limits",
        pd.DataFrame(columns),
        subtitle="Each cell shows the value and its limit in parentheses. Bold entries govern the result.",
    )


def render(suitability: dict, path: Path) -> None:
    cases = suitability["scenarios"]
    count = sum(len(case["ranking"]) for case in cases)
    report = GTMReportBuilder(
        "Vessel suitability",
        "Illustrative offshore operations · Preliminary screening",
        "Vessel comparison",
        count,
        case_description=f"{count} vessel comparisons",
    )
    for case in cases:
        _add_case(report, case)
    report.add_section(
        "Assumptions and limitations",
        _PRINT + '<p class="basis"><strong>GO</strong> means every listed check passes. Confirm '
        "vessel particulars, forecasts and the installation design with a qualified engineer "
        "before selecting a vessel. Standards provide context only.</p>"
        "<p>The score averages the percentage reserve across numeric checks. For a maximum, "
        "reserve is one minus value divided by maximum. For a minimum, it is one minus "
        "minimum divided by value. Ranges use the smaller reserve.</p>"
        "<p>DP class and lay method are pass or fail only. Any failure gives NO_GO and zero "
        "points. Ties use vessel ID. Compare scores within one scenario only.</p>",
    )
    for filename, catalog in suitability["catalogs"].items():
        notes = "".join(f"<li>{escape(note)}</li>" for note in catalog["assumptions"])
        links = []
        for key, ref in catalog["sources"].items():
            url = ref["url"]
            if not url.startswith("https://"):
                raise ValueError(f"Invalid source URL for {key}")
            links.append(f'{escape(key)} · <a href="{escape(url)}">{escape(ref["title"])}</a>')
        report.add_section(
            escape(f"Sources · {filename} v{catalog['version']}"),
            f"<ul>{notes}</ul><p>" + "<br>".join(links) + "</p>",
        )
    report.build(path)


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output-dir", type=Path, help="Write both the matrix and HTML here")
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--input", type=Path, help="Calculate the supplied JSON scenarios")
    mode.add_argument("--force", action="store_true", help="Recompute the bundled scenarios")
    mode.add_argument("--from-cache", action="store_true", help="Render saved rankings only")
    args = parser.parse_args()

    directory = args.output_dir
    if args.input and directory is None:
        directory = ROOT / "output/custom_vessels"
    matrix = (directory or ROOT / "results") / MATRIX
    report = (directory or ROOT / "output") / REPORT
    try:
        data = json.loads(matrix.read_text(encoding="utf-8")) if matrix.exists() else {}
        if args.from_cache and "suitability" not in data:
            parser.error("Missing suitability cache. Run a calculation first.")
        if args.input or args.force or "suitability" not in data:
            scenarios = json.loads((args.input or BASELINE).read_text(encoding="utf-8"))
            data["suitability"] = compare(scenarios)
            matrix.parent.mkdir(parents=True, exist_ok=True)
            matrix.write_text(json.dumps(data, indent=2, allow_nan=False) + "\n", encoding="utf-8")
        render(data["suitability"], report)
    except (ValueError, OSError, KeyError) as exc:
        parser.error(str(exc))
    print(f"Matrix {relpath(matrix)}\nReport {relpath(report)}")


if __name__ == "__main__":
    main()
