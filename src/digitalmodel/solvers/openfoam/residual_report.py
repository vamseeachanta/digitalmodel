# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Residual-history report for a solver log, as one offline HTML file (#9052).

The initial residual is the value the solver writes on each linear-solver line
(OpenFOAM User Guide, "Monitoring and managing jobs"); the log is read with
:func:`foam_monitor_files.read_log`, which keeps the first initial residual of
a field in each time step. No solver is run, no plotting library is used and
the HTML holds no link or external resource.

Per field, with ``n`` logged steps:

* ``first`` and ``last``: the first and last initial residual.
* ``rate``: least-squares slope of ``log10(residual)`` against time, in
  decades per unit time, over the last ``ceil(n / 2)`` steps. Only finite,
  positive residuals enter; fewer than two such points, or a single time,
  give ``nan``.
* ``diverging``: the mean of the last ``ceil(n / 10)`` steps reaches
  ``factor`` times the mean of the first ``ceil(n / 10)`` steps (a ratio equal
  to the factor within ``rel_tol = 1e-9`` counts as reaching it). Means use
  finite residuals only; a window with none gives ``None`` (not judged). Two
  zero means give ``False``.
"""

from __future__ import annotations

import math
from pathlib import Path
from typing import Any, Iterable

from digitalmodel.common.validate import positive
from digitalmodel.solvers.openfoam.foam_monitor_files import read_log
from digitalmodel.solvers.openfoam.report import _esc, _line_plot_svg

__all__ = ["summarize_residuals", "write_residual_report"]


def _factor(value: object) -> float:
    number = positive("factor", value)
    if number < 1.0:
        raise ValueError(f"factor must be at least 1, got {value!r}")
    return number


def _fields(requested: Iterable[str] | None, available: list[str]) -> list[str]:
    if requested is None:
        return available
    if isinstance(requested, (str, bytes)):
        raise TypeError("fields must be a list of field names, not one string")
    names = list(requested)
    if not names:
        raise ValueError("fields must name at least one field")
    for name in names:
        if not isinstance(name, str):
            raise TypeError(f"field name must be text, got {name!r}")
        if name not in available:
            raise ValueError(f"field {name!r} is not in the log")
    return names


def _slope(points: list[tuple[float, float]]) -> float:
    pts = [(t, math.log10(r)) for t, r in points
           if math.isfinite(t) and math.isfinite(r) and r > 0]
    if len(pts) < 2 or all(t == pts[0][0] for t, _ in pts):
        return math.nan
    t_mean = sum(t for t, _ in pts) / len(pts)
    y_mean = sum(y for _, y in pts) / len(pts)
    sxx = sum((t - t_mean) ** 2 for t, _ in pts)
    if sxx == 0:
        return math.nan
    return sum((t - t_mean) * (y - y_mean) for t, y in pts) / sxx


def _mean(values: list[float]) -> float:
    good = [v for v in values if math.isfinite(v)]
    return sum(good) / len(good) if good else math.nan


def _diverging(values: list[float], factor: float) -> bool | None:
    k = -(-len(values) // 10)
    first, last = _mean(values[:k]), _mean(values[-k:])
    if math.isnan(first) or math.isnan(last):
        return None
    if last == 0:
        return False
    limit = factor * first
    return math.isclose(last, limit, rel_tol=1e-9) or last > limit


def summarize_residuals(
    log_path: Path, factor: float, fields: Iterable[str] | None = None
) -> dict[str, dict[str, Any]]:
    """Return per-field residual history and verdicts (see module docstring).

    ``factor`` is a real, finite number of at least 1 (booleans, text, None,
    NaN and complex values are refused). ``fields`` is ``None`` (every field
    in the log) or a non-empty list of names present in the log.
    """
    factor = _factor(factor)
    log = read_log(log_path)
    out: dict[str, dict[str, Any]] = {}
    for name in _fields(fields, list(log.residuals)):
        points = log.residuals[name]
        values = [r for _, r in points]
        half = points[len(points) // 2:]
        out[name] = {
            "times": [t for t, _ in points],
            "residuals": values,
            "first": values[0],
            "last": values[-1],
            "rate": _slope(half),
            "diverging": _diverging(values, factor),
        }
    return out


def _verdict(flag: bool | None) -> str:
    return {True: "diverging", False: "not diverging", None: "not judged"}[flag]


def write_residual_report(
    log_path: Path, html_path: Path, factor: float, fields: Iterable[str] | None = None
) -> dict[str, dict[str, Any]]:
    """Write one offline HTML file with an inline SVG per field; return the summary.

    Inputs as :func:`summarize_residuals`. Each plot shows ``log10`` of the
    finite, positive initial residuals against time.
    """
    factor = _factor(factor)
    summary = summarize_residuals(log_path, factor, fields)
    html_path = Path(html_path)
    if html_path.exists() and html_path.samefile(log_path):
        raise ValueError("html_path must differ from the input log")
    rows, plots = [], []
    for name, res in summary.items():
        rows.append(
            f"<tr><td>{_esc(name)}</td><td>{res['first']:.3e}</td>"
            f"<td>{res['last']:.3e}</td><td>{res['rate']:.6g}</td>"
            f"<td>{_verdict(res['diverging'])}</td></tr>"
        )
        pts = [(t, math.log10(r)) for t, r in zip(res["times"], res["residuals"])
               if math.isfinite(t) and math.isfinite(r) and r > 0]
        plots.append(_line_plot_svg(
            [t for t, _ in pts],
            [{"label": name, "values": [y for _, y in pts]}],
            title=f"{name}: initial residual", ylabel="log10 residual", xlabel="Time or iteration",
        ))
    doc = (
        '<!doctype html>\n<html lang="en"><head><meta charset="utf-8">'
        f"<title>Residual history</title></head><body><h1>Residual history</h1>"
        f"<p>Log: {_esc(Path(log_path).name)}; divergence factor {factor:g}.</p>"
        "<table><tr><th>Field</th><th>First</th><th>Last</th>"
        "<th>Rate, decades per time unit or iteration</th><th>Verdict</th></tr>"
        + "".join(rows) + "</table>"
        "<p>Table 1. Initial residual per field.</p>"
        + "".join(plots) + "</body></html>"
    )
    html_path.write_text(doc, encoding="utf-8")
    return summary
