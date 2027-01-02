"""Benchmark per-DOF HTML report section builder.

ABOUTME: _add_phase_annotations and build_dof_report_sections.
Split from benchmark_correlation.py (WRK-593 God Object split).

Depends on: benchmark_helpers, benchmark_rao_plots (re-exports from helpers),
benchmark_dof_tables, diffraction_units, multi_solver_comparator, output_schemas.
"""
from __future__ import annotations

import html
import math
from dataclasses import dataclass, replace
from typing import Any, Dict, List, Optional

import numpy as np
import plotly.graph_objects as go
from plotly.subplots import make_subplots

from digitalmodel.common.validate import (
    finite, finite_values, non_negative, non_negative_values, positive,
)
from digitalmodel.hydrodynamics.diffraction.benchmark_helpers import (
    DOF_ORDER,
    _AMPLITUDE_UNITS,
    _is_phase_at_negligible_amplitude,
    generate_dof_observations,
    format_optional_correlation,
)
from digitalmodel.hydrodynamics.diffraction.benchmark_rao_plots import (
    add_solver_traces,
    aligned_heading,
    report_component,
    apply_layout,
    get_heading_indices,
    get_significant_heading_indices,
    get_x_values,
    x_axis_label,
)
from digitalmodel.hydrodynamics.diffraction.benchmark_rao_helpers import heading_column
from digitalmodel.hydrodynamics.diffraction.benchmark_dof_tables import (
    _build_solver_column_table,
    _compute_dof_amplitude_rows,
    _compute_dof_phase_rows,
)
from digitalmodel.hydrodynamics.diffraction.diffraction_units import (
    rad_per_s_to_period_s,
)
from digitalmodel.hydrodynamics.diffraction.comparison_framework import (
    DeviationStatistics,
)
from digitalmodel.hydrodynamics.diffraction.multi_solver_comparator import (
    BenchmarkReport,
    MultiSolverComparator,
)
from digitalmodel.hydrodynamics.diffraction.output_schemas import (
    DOF,
)


def _add_phase_annotations(
    fig: go.Figure,
    dof: DOF,
    max_phase_diff: float,
    mag_at_max_pd: float,
    peak_mag: float,
    max_pd_freq: float,
    unit: str,
    x_axis: str,
    solver_results: Dict[str, Any],
    solver_names: List[str],
    phase_diff_heading_idx: int = 0,
    visible_heading_indices: Optional[List[int]] = None,
) -> None:
    """Mark the selected pair on a positive rad/s grid with a finite lag.

    Differences and magnitudes are nonnegative, heading indices integral.
    """
    max_phase_diff = non_negative("phase difference", max_phase_diff)
    mag_at_max_pd = non_negative("magnitude", mag_at_max_pd)
    peak_mag = non_negative("peak magnitude", peak_mag)
    max_pd_freq = positive("frequency", max_pd_freq)
    index = non_negative("heading index", phase_diff_heading_idx)
    if not index.is_integer():
        raise ValueError("Expected an integer heading index")
    phase_diff_heading_idx = int(index)
    if visible_heading_indices is not None:
        visible = non_negative_values("visible heading indices", visible_heading_indices)
        if visible.ndim != 1 or np.any(visible != np.floor(visible)):
            raise ValueError("Expected integer heading indices")
        if phase_diff_heading_idx not in visible:
            return

    if max_phase_diff < 20:
        return

    if x_axis == "period":
        x_val = rad_per_s_to_period_s(max_pd_freq)
    else:
        x_val = max_pd_freq

    dof_name = dof.name.lower()
    first_comp = report_component(solver_results[solver_names[0]], dof_name)
    second_comp = report_component(solver_results[solver_names[1]], dof_name)
    heading = first_comp.headings.values[phase_diff_heading_idx]
    grid, _, _, phase, _ = aligned_heading(first_comp, second_comp, heading)
    y_val = finite("lag phase", phase[np.argmin(np.abs(grid - max_pd_freq))])
    pair = " vs ".join(html.escape(name) for name in solver_names)
    x_label = f"{x_val:.1f}s" if x_axis == "period" else (
        f"{x_val:.2f} rad/s"
    )

    negligible = _is_phase_at_negligible_amplitude(
        mag_at_max_pd, peak_mag,
    )

    if negligible:
        text = (
            f"<b>\u0394\u03c6 = {max_phase_diff:.0f}\u00b0</b> "
            f"at ({x_label}, {y_val:.0f}\u00b0)<br>"
            f"Amplitude here: {mag_at_max_pd:.2e} {unit}<br>"
            f"<i>Ignore \u2014 magnitude is insignificant</i>"
        )
        bg_color = "rgba(241, 196, 15, 0.4)"
        border_color = "#f39c12"
    else:
        text = (
            f"<b>\u0394\u03c6 = {max_phase_diff:.0f}\u00b0</b> "
            f"at ({x_label}, {y_val:.0f}\u00b0)<br>"
            f"Amplitude: {mag_at_max_pd:.4g} {unit}<br>"
            f"<i>Review phase convention</i>"
        )
        bg_color = "rgba(231, 76, 60, 0.4)"
        border_color = "#e74c3c"

    fig.add_annotation(
        x=x_val,
        y=y_val,
        text=f"{pair}<br>{text}",
        showarrow=True,
        arrowhead=2,
        arrowsize=1,
        arrowwidth=2,
        arrowcolor=border_color,
        ax=40,
        ay=-60,
        bgcolor=bg_color,
        bordercolor=border_color,
        borderwidth=1,
        borderpad=6,
        font=dict(size=11, color="#2c3e50"),
        align="left",
        row=2,
        col=1,
    )


# Comparator qualities that leave a pair without difference metrics. A
# constant phase (INSUFFICIENT_DATA) still has valid differences.
_NO_METRIC_QUALITIES = frozenset({
    "INSUFFICIENT_SAMPLING", "INVALID_ABSCISSA", "UNTRUSTED_SOURCE",
})


@dataclass
class _DisplayedPair:
    """Pair statistics recomputed on the displayed (normalized) responses."""

    solver_a: str
    solver_b: str
    magnitude_stats: DeviationStatistics
    phase_stats: DeviationStatistics
    max_magnitude_diff: float
    max_phase_diff: float
    magnitude_at_max_phase_diff: float
    peak_magnitude: float
    max_phase_diff_x: float
    max_phase_diff_heading_idx: int


def _heading_sets_match(solver_results, solver_names, dof_name) -> bool:
    """True when every solver has the same finite heading set (1e-6 deg)."""
    try:
        sets = [np.sort(finite_values(
            "headings", getattr(solver_results[s].raos, dof_name).headings.values))
            for s in solver_names]
    except (TypeError, ValueError):
        return False
    return all(h.shape == sets[0].shape and np.allclose(h, sets[0], atol=1e-6, rtol=0)
               for h in sets[1:])


def _same_statistic(original, shown) -> bool:
    """Whether a comparator statistic matches its displayed recomputation.

    Only statistics that do not change with rad/m to deg/m conversion or with
    lead to lag negation are compared: both correlations and the phase RMS.
    The magnitude RMS scales with the unit, so it is not compared. A relative
    tolerance of 1e-9 absorbs rounding from the wrapped phase arithmetic.
    """
    if original is None or shown is None:
        return original is None and shown is None
    return math.isclose(original, shown, rel_tol=1e-9, abs_tol=1e-12)


def _displayed_pair(solver_results, comparison, dof_name, first_comp) -> _DisplayedPair:
    """Recompute one pair's statistics in deg/m and lag phase.

    Raises ValueError when the pair has no valid aligned response.
    """
    first = report_component(solver_results[comparison.solver_a], dof_name)
    second = report_component(solver_results[comparison.solver_b], dof_name)
    columns = [aligned_heading(first, second, h) for h in first.headings.values]
    freqs = columns[0][0]
    if any(c[0].shape != freqs.shape or not np.array_equal(c[0], freqs) for c in columns):
        raise ValueError("RAO headings aligned on different frequency grids")
    ma, mb, pa, pb = (np.column_stack([c[k] for c in columns]) for k in range(1, 5))
    mag = MultiSolverComparator._calculate_deviation_stats(ma, mb, freqs)
    avg = 0.5 * (ma + mb)
    peak = float(np.max(avg))
    if peak == 0.0 or comparison.phase_stats.quality == "NULL_RESPONSE":
        # Same rule as the comparator: phase of a null response is undefined.
        mag = replace(mag, correlation=None, quality="NULL_RESPONSE")
        phase = DeviationStatistics(
            mean_error=0.0, max_error=0.0, rms_error=0.0, mean_abs_error=0.0,
            correlation=1.0, frequencies=freqs, errors=np.zeros_like(pa),
            quality="NULL_RESPONSE",
        )
    else:
        phase = MultiSolverComparator._calculate_phase_deviation_stats(pa, pb, freqs)
    # Normalization rescales or negates whole columns, so a correlation the
    # comparator could not establish stays unavailable with its quality.
    if comparison.magnitude_stats.correlation is None:
        mag = replace(mag, correlation=None, quality=comparison.magnitude_stats.quality)
    if comparison.phase_stats.correlation is None:
        phase = replace(phase, correlation=None, quality=comparison.phase_stats.quality)
    phase_diff = np.abs(phase.errors)
    idx = np.unravel_index(np.argmax(phase_diff), phase_diff.shape)
    return _DisplayedPair(
        solver_a=comparison.solver_a, solver_b=comparison.solver_b,
        magnitude_stats=mag, phase_stats=phase,
        max_magnitude_diff=mag.max_error,
        max_phase_diff=float(np.max(phase_diff)),
        magnitude_at_max_phase_diff=float(avg[idx]),
        peak_magnitude=peak,
        max_phase_diff_x=float(freqs[idx[0]]),
        max_phase_diff_heading_idx=heading_column(first_comp, first.headings.values[idx[1]]),
    )


def build_dof_report_sections(
    report: BenchmarkReport,
    solver_results: Dict[str, Any],
    solver_names: List[str],
    x_axis: str,
    heading_x_axis: bool,
    headings: Optional[List[float]] = None,
) -> str:
    """Render finite degree headings, nonnegative magnitudes and finite lag phases.

    Comparisons require matched headings and positive rad/s grids.
    """
    if headings is not None:
        headings = finite_values("heading filter", headings).tolist()
    parts: List[str] = []
    for dof in DOF_ORDER:
        dof_name = dof.name.lower()
        dof_upper = dof.name.upper()
        dof_cap = dof.name.capitalize()

        cm = report.consensus_by_dof.get(dof_upper)
        consensus_level = (
            (cm.consensus_level or cm.comparison_status)
            if cm else "UNKNOWN"
        )
        comparisons = [pair.rao_comparisons[dof_name] for pair in report.pairwise_results.values()
                       if dof_name in pair.rao_comparisons]
        first_comp = getattr(solver_results[solver_names[0]].raos, dof_name)
        # A constant phase can prevent consensus even when pairwise
        # differences are available. Only a failed pair lacks those metrics.
        # Headings are checked here too: a comparator that ignores them
        # must not lead the renderer onto a shared-heading path.
        refusal = next((c.refusal_reason for c in comparisons if c.refusal_reason), None)
        refusal = refusal or next(
            (q for c in comparisons for q in (c.magnitude_stats.quality, c.phase_stats.quality)
             if q in _NO_METRIC_QUALITIES), None)
        if refusal is None and not _heading_sets_match(solver_results, solver_names, dof_name):
            refusal = "Incompatible RAO headings"
        displayed = []
        if refusal is None:
            try:
                displayed = [_displayed_pair(solver_results, c, dof_name, first_comp)
                             for c in comparisons]
            except (TypeError, ValueError) as exc:
                refusal = f"{type(exc).__name__}: {exc}"
        refused = refusal is not None
        refusal_reason = refusal or (cm.refusal_reason if cm else None)
        if refused:
            consensus_level = "REFUSED"
        elif any(
            not _same_statistic(getattr(original, stats).correlation,
                                getattr(shown, stats).correlation)
            for original, shown in zip(comparisons, displayed)
            for stats in ("magnitude_stats", "phase_stats")
        ) or any(
            not _same_statistic(original.phase_stats.rms_error, shown.phase_stats.rms_error)
            for original, shown in zip(comparisons, displayed)
        ):
            # A positional verdict cannot certify different, aligned evidence.
            consensus_level = "REFUSED"
            refusal_reason = "Comparator statistics differ from displayed RAOs"
        sig_indices = []
        skipped_headings = []
        if refused:
            # There may be no shared heading axis. Keep each solver's own
            # columns for both the plots and the tables, including unique ones.
            groups = []
            for solver in solver_names:
                comp = report_component(solver_results[solver], dof_name)
                angles = finite_values("headings", comp.headings.values)
                indices = [i for i, angle in enumerate(angles) if headings is None
                           or np.isclose(angle, headings, atol=1e-6, rtol=0).any()]
                groups.append(([solver], indices))
        else:
            sig_indices = get_significant_heading_indices(
                dof, solver_results, solver_names, headings,
            )
            groups = [(solver_names, sig_indices)]
            skipped_headings = [
                f"{first_comp.headings.values[hi]:.0f}"
                for hi in get_heading_indices(first_comp, headings) if hi not in sig_indices
            ]

        consensus_color = {
            "FULL": "#27ae60",
            "MAJORITY": "#f39c12",
            "NO_CONSENSUS": "#e74c3c",
            "REFUSED": "#7f8c8d",
        }.get(consensus_level, "#999")

        rao_comp = max(displayed, key=lambda c: c.max_phase_diff, default=None)
        mag_rms = max((c.magnitude_stats.rms_error for c in displayed), default=0)
        max_mag_diff = max((c.max_magnitude_diff for c in displayed), default=0)
        max_phase_diff = rao_comp.max_phase_diff if rao_comp else 0
        mag_corr = min((c.magnitude_stats.correlation for c in displayed
                        if c.magnitude_stats.correlation is not None), default=None)
        phase_corr = min((c.phase_stats.correlation for c in displayed
                          if c.phase_stats.correlation is not None), default=None)
        scope = ("<caption>Worst pair per metric across all solvers</caption>"
                 if len(comparisons) > 1 else "")
        mag_at_max_pd = (
            rao_comp.magnitude_at_max_phase_diff if rao_comp else 0
        )
        peak_mag = rao_comp.peak_magnitude if rao_comp else 0
        max_pd_freq = rao_comp.max_phase_diff_x if rao_comp else 0
        max_pd_hi = (
            rao_comp.max_phase_diff_heading_idx if rao_comp else 0
        )

        fig = make_subplots(
            rows=2, cols=1, shared_xaxes=True,
            subplot_titles=[
                f"Amplitude ({_AMPLITUDE_UNITS[dof]})",
                "Phase (deg)",
            ],
            vertical_spacing=0.15,
        )
        amp_rows, phase_rows = [], []
        for names, indices in groups:
            for row, kind in enumerate(("amplitude", "phase"), start=1):
                add_solver_traces(
                    fig, dof, headings, row, 1, kind,
                    show_legend=row == 1, heading_indices=indices,
                    solver_results=solver_results, solver_names=names,
                    x_axis=x_axis, heading_x_axis=heading_x_axis,
                )
            amp_rows.extend(_compute_dof_amplitude_rows(dof, indices, solver_results, names))
            phase_rows.extend(_compute_dof_phase_rows(dof, indices, solver_results, names))
        fig.update_xaxes(
            title_text=x_axis_label(x_axis, heading_x_axis), row=2, col=1,
        )
        fig.update_yaxes(
            title_text=_AMPLITUDE_UNITS[dof], row=1, col=1,
        )
        fig.update_yaxes(title_text="deg", row=2, col=1)

        if rao_comp and max_phase_diff >= 20 and max_pd_hi in sig_indices and not heading_x_axis:
            pair_first = report_component(solver_results[rao_comp.solver_a], dof_name)
            _add_phase_annotations(
                fig, dof, max_phase_diff, mag_at_max_pd,
                peak_mag, max_pd_freq, _AMPLITUDE_UNITS[dof],
                x_axis=x_axis, solver_results=solver_results,
                solver_names=[rao_comp.solver_a, rao_comp.solver_b],
                phase_diff_heading_idx=heading_column(pair_first, first_comp.headings.values[max_pd_hi]),
            )

        fig.update_layout(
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
            margin=dict(l=50, r=140, t=30, b=30),
            height=400,
        )
        plot_div = fig.to_html(
            full_html=False,
            include_plotlyjs=False,
            div_id=f"plot_{dof_name}",
        )

        amp_table = _build_solver_column_table(
            amp_rows, "amplitude", solver_names,
        )
        phase_table = _build_solver_column_table(
            phase_rows, "phase", solver_names,
        )

        skipped_note = ""
        if skipped_headings:
            skipped_note = (
                f'<p class="skipped-note">Headings with negligible '
                f'response omitted: {", ".join(skipped_headings)}&deg;</p>'
            )

        pd_heading_visible = max_pd_hi in sig_indices
        magnitude_quality = (
            rao_comp.magnitude_stats.quality if rao_comp else None
        )
        phase_quality = rao_comp.phase_stats.quality if rao_comp else None
        if consensus_level == "REFUSED":
            obs = generate_dof_observations(
                dof_cap, consensus_level, mag_corr or 0.0, phase_corr or 0.0,
                max_mag_diff, max_phase_diff, _AMPLITUDE_UNITS[dof],
                refusal_reason=refusal_reason,
            )
        elif mag_corr is None or phase_corr is None:
            obs = (
                "Comparison unavailable: "
                f"magnitude {format_optional_correlation(mag_corr, magnitude_quality)}, "
                f"phase {format_optional_correlation(phase_corr, phase_quality)}."
            )
        else:
            obs = generate_dof_observations(
                dof_cap, consensus_level, mag_corr, phase_corr,
                max_mag_diff, max_phase_diff, _AMPLITUDE_UNITS[dof],
                magnitude_at_max_phase_diff=mag_at_max_pd,
                peak_magnitude=peak_mag,
                phase_diff_at_visible_heading=pd_heading_visible,
            )

        if (not refused and headings is not None and not heading_x_axis
                and len(sig_indices) < first_comp.headings.count):
            visible = []
            for comparison in displayed:
                first = report_component(solver_results[comparison.solver_a], dof_name)
                second = report_component(solver_results[comparison.solver_b], dof_name)
                for hi in sig_indices:
                    try:
                        _, a, b, pa, pb = aligned_heading(first, second, first_comp.headings.values[hi])
                    except ValueError:
                        continue
                    valid = (a > 0) & (b > 0) & np.isfinite(pa) & np.isfinite(pb)
                    if valid.any():
                        visible.append(np.max(np.abs((pa[valid] - pb[valid] + 180) % 360 - 180)))
            if visible:
                obs += f"<p>Maximum phase difference at displayed headings {max(visible):.1f}&deg;.</p>"
            skipped_note += "<p>Heading filter applied.</p>"

        rms_text = "Unavailable" if refused else f"{mag_rms:.4f}"
        amplitude_text = "Unavailable" if refused else f"{max_mag_diff:.4f} {_AMPLITUDE_UNITS[dof]}"
        phase_text = "Unavailable" if refused else f"{max_phase_diff:.1f} deg"
        parts.append(f"""
<div class="dof-section" id="dof-{dof_name}">
  <h3 class="dof-title">{dof_cap}</h3>
  <div class="dof-grid">
    <div class="dof-text">
      <div class="consensus-badge" style="background:{consensus_color};">
        {"" if consensus_level == "REFUSED" else "Magnitude consensus: "}{consensus_level}
      </div>
      <table class="stats-table">
        {scope}
        <tr><th>Metric</th><th>Value</th></tr>
        <tr><td>Magnitude correlation</td><td>{format_optional_correlation(mag_corr, magnitude_quality)}</td></tr>
        <tr><td>Phase correlation</td><td>{format_optional_correlation(phase_corr, phase_quality)}</td></tr>
        <tr><td>Magnitude RMS error</td><td>{rms_text}</td></tr>
        <tr><td>Max amplitude diff</td>
            <td>{amplitude_text}</td></tr>
        <tr><td>Max phase diff</td><td>{phase_text}</td></tr>
      </table>
      <h4>Amplitude Comparison</h4>
      {amp_table}
      <h4>Phase Comparison</h4>
      {phase_table}
      <div class="observations">{obs}</div>
      {skipped_note}
    </div>
    <div class="dof-plot">{plot_div}</div>
  </div>
</div>""")

    return "\n".join(parts)
