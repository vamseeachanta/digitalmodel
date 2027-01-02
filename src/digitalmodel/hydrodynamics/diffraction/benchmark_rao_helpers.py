"""Benchmark RAO trace helper functions.

ABOUTME: Low-level helpers for building Plotly traces in RAO comparison plots.
Split from benchmark_rao_plots.py (WRK-593 God Object split).

Leaf module — imports from benchmark_helpers and output_schemas only.
No circular dependencies.
"""
from __future__ import annotations

import html
from copy import copy
from pathlib import Path
from typing import Any, Dict, List, Optional

import numpy as np
import plotly.graph_objects as go

from digitalmodel.common.validate import finite, finite_values, non_negative_values
from digitalmodel.hydrodynamics.diffraction.benchmark_helpers import _SOLVER_STYLES
from digitalmodel.hydrodynamics.diffraction.output_schemas import (
    DOF,
    RAOComponent,
)


def report_component(result, dof_name: str) -> RAOComponent:
    """Copy finite degree columns on a positive rad/s frequency/period grid.

    Accepted axes: positive finite periods (s) and, when present, one positive
    finite frequency per period in rad/s or Hz (Hz is converted, 2*pi*f). Any
    other axis withholds every coordinate of this component: it is displayed
    with no headings, so callers never repeat the failed validation.
    A missing or repeated heading has no display coordinate. A bad magnitude
    (negative or nonfinite) or nonfinite phase leaves a gap only in that
    channel. Validate original samples before any unit or sign conversion.
    """
    component = copy(getattr(result.raos, dof_name))
    component.headings = copy(component.headings)
    component.frequencies = copy(component.frequencies)
    try:
        periods = finite_values("period", component.frequencies.periods)
        if periods.ndim != 1 or not periods.size or np.any(periods <= 0):
            raise ValueError("Expected a positive period vector")
        if hasattr(component.frequencies, "values"):
            scale = {"rad/s": 1.0, "Hz": 2 * np.pi}[
                getattr(component.frequencies, "unit", "rad/s")]
            grid = finite_values("frequency", component.frequencies.values)
            if grid.shape != periods.shape or np.any(grid <= 0):
                raise ValueError("Expected one positive frequency per period")
            component.frequencies.values = scale * grid
            component.frequencies.unit = "rad/s"
    except (TypeError, ValueError, KeyError):
        periods = np.empty(0)
        component.frequencies.values = periods
        component.frequencies.unit = "rad/s"
    component.frequencies.periods = periods

    angles = []
    indices = []
    if periods.size:
        for i, value in enumerate(component.headings.values):
            try:
                angles.append(finite("heading", value))
            except (TypeError, ValueError):
                continue
            indices.append(i)
    repeated = [np.isclose(angles, a, atol=1e-6, rtol=0).sum() > 1 for a in angles]
    angles = [a for a, r in zip(angles, repeated) if not r]
    indices = [i for i, r in zip(indices, repeated) if not r]
    component.headings.values = np.asarray(angles)
    component.headings.count = len(angles)
    for name, check in (("magnitude", non_negative_values), ("phase", finite_values)):
        source = getattr(component, name)
        values = np.full((periods.size, len(indices)), np.nan)
        for j, i in enumerate(indices):
            try:
                column = check(name, source[:, i])
            except (TypeError, ValueError, IndexError):
                continue
            if column.shape == periods.shape:
                values[:, j] = column
        setattr(component, name, values)
    if getattr(component, "unit", None) == "rad/m" and dof_name in ("roll", "pitch", "yaw"):
        component.magnitude = np.rad2deg(component.magnitude)
        component.unit = "deg/m"
    if getattr(result, "phase_convention", None) == "iso_lead":
        component.phase = -component.phase
    return component


def heading_column(component, heading):
    """Find a unique finite degree heading on a finite degree axis."""
    heading = finite("heading", heading)
    headings = finite_values("headings", component.headings.values)
    if headings.ndim != 1 or getattr(component.headings, "unit", "deg") != "deg":
        raise ValueError("Expected a vector of headings in degrees")
    indices = np.flatnonzero(np.isclose(headings, heading, atol=1e-6, rtol=0))
    if len(indices) != 1:
        raise ValueError(f"Expected one response at heading {heading} degrees")
    return int(indices[0])


def _optional_column(component, heading):
    """Column of a displayed heading, or None when the solver withholds it."""
    try:
        return heading_column(component, heading)
    except ValueError:
        return None


def aligned_heading(first, second, heading):
    """Compare a degree heading on positive rad/s grids with finite phase
    and nonnegative finite magnitudes. Legacy axes default to rad/s.
    """
    from digitalmodel.hydrodynamics.diffraction.benchmark_abscissa import (
        InsufficientSampling, align_responses,
    )

    samples = []
    for component in (first, second):
        if getattr(component.frequencies, "unit", "rad/s") != "rad/s":
            raise ValueError("RAO frequency unit must be rad/s")
        column = heading_column(component, heading)
        grid = finite_values("frequency", component.frequencies.values)
        if grid.ndim != 1 or not grid.size or np.any(grid <= 0):
            raise ValueError("Expected positive RAO frequencies")
        shape = (grid.size, len(component.headings.values))
        if component.magnitude.shape != shape or component.phase.shape != shape:
            raise ValueError("RAO response shape must match frequency and heading axes")
        magnitude = non_negative_values("magnitude", component.magnitude[:, column])
        phase = finite_values("phase", component.phase[:, column])
        samples.append((grid, magnitude, phase))
    (a, ma, pa), (b, mb, pb) = samples
    if np.array_equal(a, b):
        return a, ma, mb, pa, pb
    aligned = align_responses(a, ma, pa, b, mb, pb)
    if isinstance(aligned, InsufficientSampling):
        raise ValueError("Insufficient sampling for RAO differences")
    return (aligned.frequencies, aligned.first.magnitude, aligned.second.magnitude,
            aligned.first.phase_degrees, aligned.second.phase_degrees)


def get_solver_style(solver_idx: int) -> dict:
    """Return dash and colour style for a solver index."""
    return _SOLVER_STYLES.get(
        solver_idx % len(_SOLVER_STYLES),
        _SOLVER_STYLES[0],
    )


def get_x_values(
    component: RAOComponent,
    x_axis: str,
) -> np.ndarray:
    """Return period or frequency array based on *x_axis*."""
    if x_axis == "frequency":
        return component.frequencies.values
    return component.frequencies.periods


def x_axis_label(x_axis: str, heading_x_axis: bool) -> str:
    """Human-readable label for the x-axis."""
    if heading_x_axis:
        return "Heading (deg)"
    if x_axis == "frequency":
        return "Frequency (rad/s)"
    return "Period (s)"


def get_heading_indices(
    component: RAOComponent,
    headings: Optional[List[float]],
) -> List[int]:
    """Match a finite degree filter against a finite degree vector.

    Falls back to all headings when *headings* is ``None`` or no
    matches are found within a 1-degree tolerance.
    """
    angles = finite_values("headings", component.headings.values)
    if angles.ndim != 1:
        raise ValueError("Expected a heading vector")
    requested = finite_values("heading filter", [] if headings is None else headings)
    if requested.ndim != 1:
        raise ValueError("Expected a heading filter vector")
    if not angles.size:
        return []
    indices: List[int] = []
    for h in requested:
        diffs = np.abs(angles - h)
        idx = int(np.argmin(diffs))
        if diffs[idx] < 1.0:
            indices.append(idx)
    return indices or list(range(angles.size))


def get_significant_heading_indices(
    dof: DOF,
    solver_results: Dict[str, Any],
    solver_names: List[str],
    headings: Optional[List[float]],
    threshold: float = 0.01,
) -> List[int]:
    """Return heading indices where the DOF response is significant.

    A heading is significant if *any* solver has a peak amplitude
    exceeding ``threshold`` times the overall peak for that DOF across
    all solvers and headings.
    """
    dof_name = dof.name.lower()
    first_comp: RAOComponent = getattr(
        solver_results[solver_names[0]].raos, dof_name,
    )
    candidate_indices = get_heading_indices(first_comp, headings)

    overall_peak = 0.0
    for solver in solver_names:
        comp = report_component(solver_results[solver], dof_name)
        for hi in candidate_indices:
            column = _optional_column(comp, first_comp.headings.values[hi])
            if column is None:
                continue
            peak = float(np.max(np.abs(comp.magnitude[:, column])))
            if peak > overall_peak:
                overall_peak = peak

    if overall_peak < 1e-30:
        return candidate_indices

    cutoff = overall_peak * threshold
    significant: List[int] = []
    for hi in candidate_indices:
        for solver in solver_names:
            comp = report_component(solver_results[solver], dof_name)
            column = _optional_column(comp, first_comp.headings.values[hi])
            if column is not None and float(np.max(np.abs(comp.magnitude[:, column]))) > cutoff:
                significant.append(hi)
                break

    return significant if significant else candidate_indices


def add_solver_traces(
    fig: go.Figure,
    dof: DOF,
    headings: Optional[List[float]],
    row: int,
    col: int,
    value_type: str,
    show_legend: bool,
    solver_results: Dict[str, Any],
    solver_names: List[str],
    x_axis: str,
    heading_x_axis: bool,
    heading_indices: Optional[List[int]] = None,
) -> None:
    """Plot each solver's finite headings or selected reference columns.

    Subplot coordinates are positive integers. Explicit heading indices
    are nonnegative integers into the first solver's displayed axis.
    """
    dof_name = dof.name.lower()
    coords = non_negative_values("subplot", [row, col])
    if np.any(coords < 1) or np.any(coords != np.floor(coords)):
        raise ValueError("Expected positive integer subplot coordinates")
    row, col = map(int, coords)
    if headings is not None:
        headings = finite_values("heading filter", headings)
    selected = None
    if heading_indices is not None:
        indices = non_negative_values("heading indices", heading_indices)
        if indices.ndim != 1 or np.any(indices != np.floor(indices)):
            raise ValueError("Expected integer heading indices")
        reference = report_component(solver_results[solver_names[0]], dof_name)
        if np.any(indices >= reference.headings.count):
            raise ValueError("Heading index outside the displayed axis")
        selected = reference.headings.values[indices.astype(int)]

    for si, solver in enumerate(solver_names):
        style = get_solver_style(si)
        comp = report_component(solver_results[solver], dof_name)
        columns = (get_heading_indices(comp, headings) if selected is None else
                   [heading_column(comp, angle) for angle in selected])
        data = comp.magnitude if value_type == "amplitude" else comp.phase
        if heading_x_axis:
            x_vals = comp.headings.values[columns]
            traces = ((f"{period:.2f}s", data[i, columns])
                      for i, period in enumerate(comp.frequencies.periods))
        else:
            x_vals = get_x_values(comp, x_axis)
            traces = ((f"H{comp.headings.values[i]:.0f}", data[:, i]) for i in columns)
        for label, values in traces:
            if not np.isfinite(values).any():
                continue
            fig.add_trace(
                go.Scatter(
                    x=x_vals, y=values,
                    mode="lines+markers" if heading_x_axis else "lines",
                    name=f"{solver} {label}", legendgroup=f"{solver}_{label}",
                    showlegend=show_legend,
                    line=dict(dash=style["dash"], color=style["color_base"]),
                ),
                row=row, col=col,
            )


def apply_layout(fig: go.Figure, title: str) -> None:
    """Apply common Plotly layout: white template, vertical legend."""
    fig.update_layout(
        title_text=title,
        template="plotly_white",
        legend=dict(
            orientation="v",
            yanchor="top",
            y=1.0,
            xanchor="left",
            x=1.02,
            font=dict(size=10),
            tracegroupgap=2,
        ),
        margin=dict(l=60, r=160, t=80, b=40),
    )


def save_figure(
    fig: go.Figure, filename: str, output_dir: Path,
    page_title: Optional[str] = None,
) -> Path:
    """Write figure to HTML with CDN Plotly.js and return the path."""
    path = output_dir / f"{filename}.html"
    if page_title is None:
        fig.write_html(str(path), include_plotlyjs="cdn")
    else:
        title = html.escape(page_title)
        plot = fig.to_html(full_html=False, include_plotlyjs="cdn")
        path.write_text(
            f"<html><head><title>{title}</title></head><body>"
            f"<h1>{title}</h1>{plot}</body></html>\n", encoding="utf-8",
        )
    return path
