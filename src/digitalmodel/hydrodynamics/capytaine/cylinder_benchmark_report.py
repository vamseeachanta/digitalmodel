# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Write the cylinder comparison as one HTML page and one JSON file."""
from __future__ import annotations

import json
from html import escape
from pathlib import Path
from typing import Any

import plotly.graph_objects as go

TITLES = {"A11": "Surge added mass", "A33": "Heave added mass", "B33": "Heave damping"}
STYLE = (
    "body{font:16px/1.5 system-ui,sans-serif;color:#191919;background:#fff;"
    "max-width:60rem;margin:2rem auto;padding:0 1rem}"
    "table{border-collapse:collapse;width:100%}"
    "th,td{text-align:left;padding:.4rem .6rem;border-bottom:1px solid #ddd}"
    ".note{color:#666}"
)


def _figure(result: dict[str, Any], channel: str) -> go.Figure:
    """Draw the reference as a line and the computed values as points on one axis."""
    curve = result["curves"][channel]
    figure = go.Figure([
        go.Scatter(x=result["reference"]["omegas"], y=curve["reference"], mode="lines",
                   name="Reference", line={"color": "#257de0", "width": 2}),
        go.Scatter(x=result["computed"]["omegas"], y=curve["computed"], mode="markers",
                   name="Computed",
                   marker={"color": "#f47230", "size": 9,
                           "line": {"color": "#ffffff", "width": 2}}),
    ])
    figure.update_layout(
        title=f"{TITLES[channel]} ({channel})", template="plotly_white", height=360,
        hovermode="x unified", legend={"orientation": "h", "y": 1.02, "yanchor": "bottom",
                                       "x": 1, "xanchor": "right"},
        margin={"l": 70, "r": 20, "t": 70, "b": 50}, font={"color": "#191919"})
    figure.update_xaxes(title="Wave frequency (rad/s)", gridcolor="#eeeeee")
    figure.update_yaxes(title=curve["unit"], gridcolor="#eeeeee")
    return figure


def _table(head: list[str], rows: list[list[Any]]) -> str:
    """Return an HTML table with every cell escaped."""
    def line(tag: str, cells: list[Any]) -> str:
        return "<tr>" + "".join(f"<{tag}>{escape(str(c))}</{tag}>" for c in cells) + "</tr>"
    return "<table>" + line("th", head) + "".join(line("td", row) for row in rows) + "</table>"


def write_cylinder_report(result: dict[str, Any], output_dir: Path) -> tuple[Path, Path]:
    """Write ``cylinder_benchmark.html`` and ``cylinder_benchmark.json``.

    Args:
        result: Record from ``compare_cylinder_coefficients``.
        output_dir: Folder for the two files; it is created if missing.

    Returns:
        Paths of the HTML page and the JSON file. The page needs no network access.
    """
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    metrics = [[m["name"], "-" if m["value"] is None else f"{m['value']:.5f}",
                f"{m['operator']} {m['limit']}", m["status"], m["reason"] or ""]
               for m in result["metrics"]]
    plots = "".join(
        _figure(result, channel).to_html(full_html=False, include_plotlyjs=index == 0)
        for index, channel in enumerate(result["curves"]))
    evidence = [["Computed data", result["computed"]["source"]],
                ["Kind of computed data", result["computed"]["kind"]],
                ["Reference", result["reference"]["source"]],
                ["Reference file SHA-256", result["reference"]["source_sha256"]],
                ["Criteria", f"{result['criteria_version']}: {result['criteria_basis']}"],
                *[[key, value] for key, value in result["case"].items()]]
    page = (
        "<!doctype html><html lang='en'><head><meta charset='utf-8'>"
        f"<title>Cylinder benchmark</title><style>{STYLE}</style></head><body>"
        f"<h1>Cylinder benchmark: {escape(result['status'])}</h1>"
        + _table(["Metric", "Value", "Limit", "Status", "Reason"], metrics)
        + plots + "<h2>Evidence</h2>" + _table(["Item", "Value"], evidence)
        + "<p class='note'>The limits are screening tolerances. "
          "They do not show compliance with a standard.</p></body></html>")
    html_path = output_dir / "cylinder_benchmark.html"
    json_path = output_dir / "cylinder_benchmark.json"
    html_path.write_text(page, encoding="utf-8")
    json_path.write_text(json.dumps(result, indent=2, allow_nan=False), encoding="utf-8")
    return html_path, json_path
