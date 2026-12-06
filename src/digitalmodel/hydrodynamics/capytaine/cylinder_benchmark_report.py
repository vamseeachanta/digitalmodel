"""Overlay plots and metric table for one cylinder benchmark result (#465)."""
from __future__ import annotations

import json
from html import escape
from pathlib import Path

import plotly.graph_objects as go

UNITS = {"A11": "added mass (kg)", "A33": "added mass (kg)", "B33": "damping (N.s/m)"}


def overlay_figures(result):
    """One figure per channel, drawn only from the result's recorded curves."""
    return {label: go.Figure(
        [go.Scatter(x=c["omega"], y=c["value"], name=side, mode="lines+markers")
         for side, c in sides.items()],
        layout={"title": f"{label}: {result['input_kind']} vs reference",
                "xaxis_title": "omega (rad/s)", "yaxis_title": UNITS[label]})
        for label, sides in result["curves"].items()}


def cells(*values):
    return "<tr>" + "".join(f"<td>{escape(str(v))}</td>" for v in values) + "</tr>"


def write_cylinder_report(result, out_dir):
    """Write result.json and a self-contained report.html; return both paths."""
    (out := Path(out_dir)).mkdir(parents=True, exist_ok=True)
    (out / "result.json").write_text(json.dumps(result, indent=2, allow_nan=False), encoding="utf-8")
    rows = "".join(cells(m["name"], m["value"], f"{m['operator']} {m['threshold']}", m["status"],
                         m["reason"] or "") for m in result["metrics"])
    plots = "".join(figure.to_html(full_html=False, include_plotlyjs=(n == 0))
                    for n, figure in enumerate(overlay_figures(result).values()))
    src, gaps = result["reference_source"] or {}, "".join(
        f"<li>{escape(r)}</li>" for r in result["qualification"]["reasons"])
    (out / "report.html").write_text(
        "<!DOCTYPE html><html><head><meta charset='utf-8'><title>Cylinder benchmark</title></head>"
        f"<body><h1>Cylinder case 2.1: offline comparison</h1><p>Criteria {escape(result['criteria_version'])}; "
        f"input kind {escape(result['input_kind'])}; reference {escape(str(src.get('file')))} "
        f"[{escape(str(src.get('solver_key')))}] sha256 {escape(str(src.get('sha256')))}.</p>"
        f"<p>Overall: {result['overall']}</p><ul>{gaps}</ul><table>"
        f"{cells('Metric', 'Value', 'Criterion', 'Status', 'Reason')}{rows}</table>{plots}</body></html>",
        encoding="utf-8")
    return out / "result.json", out / "report.html"
