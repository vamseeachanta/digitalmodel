# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Table-only view of one supplied riser code-check result (API RP 2RD, DNV-OS-F201).

Supplied verdicts, governing row and point count are cross-checked against the
rows; no utilisation or other engineering quantity is calculated here.
"""
from functools import partial
import json
import math
from numbers import Real
from pathlib import Path
import re

from digitalmodel.reporting import Provenance, ReportSection, SectionMode, assemble_report

from .fatigue import CSS, _bind_sources, _require_text, _section, _table, _text, _validate_metadata

COLUMNS = {
    "API_RP_2RD": ("arc_length", "tension_kN", "bending_moment_kNm", "pressure_diff_MPa", "utilisation", "pass"),
    "DNV_OS_F201": ("arc_length", "tension_kN", "bending_moment_kNm", "utilisation", "pass"),
}
HEADERS = {
    "API_RP_2RD": ("Arc length (m)", "Effective tension (kN)", "Bending moment (kN.m)",
                   "Pressure difference (MPa)", "Utilisation (1)", "Pass"),
    "DNV_OS_F201": ("Arc length (m)", "Design tension (kN)", "Design bending moment (kN.m)",
                    "Utilisation (1)", "Pass"),
}
TRACKED_LIMIT = 1.0  # Both producers set each row verdict from utilisation <= 1.0.


def _real(value, name: str) -> None:
    if isinstance(value, bool) or not isinstance(value, Real) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite real number")


def _validate_results(results: dict, limit: float) -> dict:
    code = results.get("code") if isinstance(results, dict) else None
    if code not in COLUMNS:
        raise ValueError(f"Unsupported code {code!r}; only API_RP_2RD and DNV_OS_F201 riser rows render")
    rows = results.get("results")
    if not isinstance(rows, list) or not rows:
        raise ValueError("Results require a nonempty row list")
    for row in rows:
        if not isinstance(row, dict) or set(row) != set(COLUMNS[code]):
            raise ValueError(f"Each {code} row requires exactly {COLUMNS[code]}")
        for key in COLUMNS[code][:-1]:
            _real(row[key], key)
        if row["utilisation"] < 0:
            raise ValueError("utilisation must be nonnegative")
        if type(row["pass"]) is not bool or row["pass"] != (row["utilisation"] <= limit):
            raise ValueError("Supplied row verdict conflicts with utilisation <= utilisation_limit")
    points = results.get("points")
    if type(points) is not int or points != len(rows):
        raise ValueError("points must be an integer equal to the row count")
    if type(results.get("pass")) is not bool or results["pass"] != all(row["pass"] for row in rows):
        raise ValueError("Overall pass conflicts with the row verdicts")
    governing = max(rows, key=lambda row: row["utilisation"])
    utilisation = results.get("governing_utilisation")
    if results.get("governing_result") != governing or isinstance(utilisation, bool) \
            or not isinstance(utilisation, Real) or utilisation != governing["utilisation"]:
        raise ValueError("Governing result conflicts with the first maximum-utilisation row")
    _require_text(results.get("results_csv"))
    return governing


def _content(results: dict, inputs: dict, metadata: dict, sources: dict, governing: dict, status: str) -> dict:
    code = results["code"]
    evidence = (f'<p>Method: {_text(metadata["method"])}; <a href="#references">supplied references</a>; '
                f'source: {_text(sources["workflow_results"])}; metadata: {_text(sources["metadata"])}.</p>')
    operator = "<=" if governing["pass"] else ">"
    verdict = "PASS" if results["pass"] else "FAIL"
    finding = (f'<p>Governing arc length (m): {_text(governing["arc_length"])}; utilisation (1): '
               f'{_text(governing["utilisation"])} {_text(operator)} {_text(metadata["utilisation_limit"])} '
               f'(supplied limit); supplied verdict: {verdict}.</p>' + evidence)
    note = "Assumptions record not supplied; completeness is not established."
    if metadata["assumptions"] is not None:
        note = "; ".join(metadata["assumptions"]) or "Supplied assumptions record is empty; completeness is not established."
    reference_rows = [[ref[key] for key in ("identifier", "title", "edition", "locator", "qualification")]
                      for ref in metadata["references"]]
    label = re.split(r"[\\/]", results["results_csv"])[-1]
    return {
        "summary": ("Executive summary", f"<p>{_text(code)} {verdict}; {status.upper()} supplied-result view; "
                    "not certified.</p>" + finding),
        "inputs": ("Inputs and assumptions", _table(("Setting", "Supplied value"),
            [(key, json.dumps(value, sort_keys=True, ensure_ascii=False, allow_nan=False))
             for key, value in sorted(inputs.items())]) + f"<p>{_text(note)}</p>"
            f'<p>Source: {_text(sources["spec"])}; metadata: {_text(sources["metadata"])}.</p>'),
        "method": ("Method and standards", f'<p id="references">{_text(metadata["method"])}</p>'
            + _table(("Identifier", "Title", "Edition", "Locator", "Supplied qualification"), reference_rows)
            + f'<p>Workflow version: {_text(metadata["workflow_version"])}; source: {_text(sources["metadata"])}. '
            "Reference qualification is caller-supplied.</p>"),
        "results": ("Results", _table(HEADERS[code], [[row[key] for key in COLUMNS[code]]
            for row in results["results"]]) + f"<p>Points: {results['points']}; supplied CSV label "
            f"(not opened): {_text(label)}.</p>" + evidence),
        "findings": ("Critical-location findings", finding),
        "conclusions": ("Conclusions", finding + "<p>Engineering adequacy requires independent qualification. "
            "No plot is rendered; sensitivities are not supplied and no sensitivity conclusion is established.</p>"),
    }


def render_code_check_view(results: dict, inputs: dict, *, method: str, references: list,
                           assumptions: list[str] | None, workflow_version: str, utilisation_limit: float,
                           provenance: Provenance, title: str = "Riser code check",
                           output_path: Path | str | None = None) -> str | Path:
    """Render one supplied code-check result after shape, verdict and digest checks.

    ``inputs`` is the original ``code_check`` settings mapping. Metadata binds
    method, references, assumptions, workflow_version and utilisation_limit as
    one JSON object; only the tracked limit 1.0 is accepted.
    """
    _require_text(title)
    if not isinstance(inputs, dict):
        raise ValueError("Original code_check settings must be a mapping")
    if isinstance(utilisation_limit, bool) or not isinstance(utilisation_limit, Real) \
            or utilisation_limit != TRACKED_LIMIT:
        raise ValueError("utilisation_limit must equal the tracked limit 1.0")
    governing = _validate_results(results, utilisation_limit)
    metadata = _validate_metadata(method, references, assumptions, workflow_version)
    metadata["utilisation_limit"] = utilisation_limit
    sources = _bind_sources(provenance, inputs, results, metadata)
    data = _content(results, inputs, metadata, sources, governing, str(provenance.validated_path))
    sections = []
    for key, (heading, _) in data.items():
        kinds = ("metadata",) if key == "method" else (
            "spec" if key == "inputs" else "workflow_results", "metadata")
        sections.append(ReportSection(key, heading, SectionMode.ALWAYS,
                                      partial(_section, key=key), reads=[sources[kind] for kind in kinds]))
    return assemble_report(_text(title), provenance=provenance, sections=sections,
                           data=data, css=CSS, output_path=output_path)
