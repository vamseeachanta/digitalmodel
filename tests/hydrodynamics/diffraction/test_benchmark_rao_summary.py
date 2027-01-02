"""Tests for benchmark_rao_summary — amplitude/phase summary and HTML rendering.

ABOUTME: Tests for compute_amplitude_summary, compute_phase_summary,
build_summary_table, and render_html_with_table.
"""
from __future__ import annotations

from pathlib import Path

import numpy as np
import plotly.graph_objects as go
import pytest

from digitalmodel.hydrodynamics.diffraction.benchmark_rao_summary import (
    build_summary_table,
    compute_amplitude_summary,
    compute_phase_summary,
    render_html_with_table,
)
from digitalmodel.hydrodynamics.diffraction.output_schemas import DOF

from tests.hydrodynamics.diffraction.conftest import (
    _make_solver_results,
    HEADINGS,
    N_HEAD,
)


def _build_two_solver_results():
    return {
        "AQWA": _make_solver_results("AQWA", seed_offset=0),
        "OrcaWave": _make_solver_results("OrcaWave", seed_offset=0, magnitude_scale=1.02),
    }


def _build_three_solver_results():
    return {
        "AQWA": _make_solver_results("AQWA", seed_offset=0),
        "OrcaWave": _make_solver_results("OrcaWave", seed_offset=0, magnitude_scale=1.02),
        "BEMRosetta": _make_solver_results(
            "BEMRosetta", seed_offset=0, magnitude_scale=1.01, heave_bias=0.15,
        ),
    }


# ---------------------------------------------------------------------------
# compute_amplitude_summary
# ---------------------------------------------------------------------------


class TestComputeAmplitudeSummary:
    def test_returns_six_sections(self):
        results = _build_two_solver_results()
        names = list(results.keys())
        sections = compute_amplitude_summary(results, names, None)
        assert len(sections) == 6

    def test_section_keys(self):
        results = _build_two_solver_results()
        names = list(results.keys())
        sections = compute_amplitude_summary(results, names, None)
        for sec in sections:
            assert "dof" in sec
            assert "unit" in sec
            assert "rows" in sec

    def test_dof_names(self):
        results = _build_two_solver_results()
        names = list(results.keys())
        sections = compute_amplitude_summary(results, names, None)
        dof_names = [s["dof"] for s in sections]
        assert "Surge" in dof_names
        assert "Heave" in dof_names
        assert "Yaw" in dof_names

    def test_rows_non_empty(self):
        results = _build_two_solver_results()
        names = list(results.keys())
        sections = compute_amplitude_summary(results, names, None)
        for sec in sections:
            assert len(sec["rows"]) > 0

    def test_row_contains_diff_pct(self):
        results = _build_two_solver_results()
        names = list(results.keys())
        sections = compute_amplitude_summary(results, names, None)
        for sec in sections:
            for row in sec["rows"]:
                assert "diff_pct" in row

    def test_units_are_valid(self):
        results = _build_two_solver_results()
        names = list(results.keys())
        sections = compute_amplitude_summary(results, names, None)
        valid_units = {"m/m", "deg/m"}
        for sec in sections:
            assert sec["unit"] in valid_units

    def test_with_specific_headings(self):
        results = _build_two_solver_results()
        names = list(results.keys())
        sections = compute_amplitude_summary(results, names, [0.0, 90.0])
        for sec in sections:
            # 2 headings * 2 solvers = 4 rows
            assert len(sec["rows"]) == 4

    def test_three_solvers(self):
        results = _build_three_solver_results()
        names = list(results.keys())
        sections = compute_amplitude_summary(results, names, [0.0])
        for sec in sections:
            # 1 heading * 3 solvers = 3 rows
            assert len(sec["rows"]) == 3


# ---------------------------------------------------------------------------
# compute_phase_summary
# ---------------------------------------------------------------------------


class TestComputePhaseSummary:
    def test_returns_six_sections(self):
        results = _build_two_solver_results()
        names = list(results.keys())
        sections = compute_phase_summary(results, names, None)
        assert len(sections) == 6

    def test_section_keys(self):
        results = _build_two_solver_results()
        names = list(results.keys())
        sections = compute_phase_summary(results, names, None)
        for sec in sections:
            assert "dof" in sec
            assert "rows" in sec

    def test_rows_have_phase_keys(self):
        results = _build_two_solver_results()
        names = list(results.keys())
        sections = compute_phase_summary(results, names, None)
        for sec in sections:
            for row in sec["rows"]:
                assert "phase_at_peak" in row
                assert "long_period_phase" in row
                assert "phase_diff" in row

    def test_with_headings_filter(self):
        results = _build_two_solver_results()
        names = list(results.keys())
        sections = compute_phase_summary(results, names, [0.0, 180.0])
        for sec in sections:
            assert len(sec["rows"]) == 4  # 2 headings * 2 solvers

    def test_phase_diff_ref_solver_is_zero(self):
        results = _build_two_solver_results()
        names = list(results.keys())
        sections = compute_phase_summary(results, names, [0.0])
        for sec in sections:
            # First solver's diff from itself should be 0.0
            ref_row = sec["rows"][0]
            assert ref_row["solver"] == names[0]
            assert ref_row["phase_diff"] == "0.0"


# ---------------------------------------------------------------------------
# build_summary_table
# ---------------------------------------------------------------------------


class TestBuildSummaryTable:
    def test_amplitude_mode(self):
        results = _build_two_solver_results()
        names = list(results.keys())
        sections = compute_amplitude_summary(results, names, [0.0])
        html = build_summary_table(sections, "Amplitude")
        assert "<table>" in html
        assert "Peak" in html

    def test_phase_mode(self):
        results = _build_two_solver_results()
        names = list(results.keys())
        sections = compute_phase_summary(results, names, [0.0])
        html = build_summary_table(sections, "Phase")
        assert "<table>" in html
        assert "Phase@Peak" in html

    def test_contains_dof_headings(self):
        results = _build_two_solver_results()
        names = list(results.keys())
        sections = compute_amplitude_summary(results, names, None)
        html = build_summary_table(sections, "Amplitude")
        assert "Surge" in html
        assert "Heave" in html

    def test_contains_unit(self):
        results = _build_two_solver_results()
        names = list(results.keys())
        sections = compute_amplitude_summary(results, names, None)
        html = build_summary_table(sections, "Amplitude")
        assert "m/m" in html

    def test_empty_sections(self):
        html = build_summary_table([], "Amplitude")
        assert isinstance(html, str)

    def test_returns_string(self):
        results = _build_two_solver_results()
        names = list(results.keys())
        sections = compute_phase_summary(results, names, [0.0])
        html = build_summary_table(sections, "Phase")
        assert isinstance(html, str)


# ---------------------------------------------------------------------------
# render_html_with_table
# ---------------------------------------------------------------------------


class TestRenderHtmlWithTable:
    def test_creates_html_file(self, tmp_path):
        fig = go.Figure()
        fig.add_trace(go.Scatter(x=[1, 2], y=[3, 4]))
        fig.update_layout(title_text="Test")
        results = _build_two_solver_results()
        names = list(results.keys())
        summary = compute_amplitude_summary(results, names, [0.0])
        path = render_html_with_table(fig, summary, "test_render", "Amplitude", tmp_path)
        assert path.exists()
        assert path.suffix == ".html"

    def test_returns_path(self, tmp_path):
        fig = go.Figure()
        fig.update_layout(title_text="T")
        results = _build_two_solver_results()
        names = list(results.keys())
        summary = compute_phase_summary(results, names, [0.0])
        path = render_html_with_table(fig, summary, "test_path", "Phase", tmp_path)
        assert isinstance(path, Path)

    def test_html_contains_plotly(self, tmp_path):
        fig = go.Figure()
        fig.add_trace(go.Scatter(x=[1], y=[1]))
        fig.update_layout(title_text="Plot")
        results = _build_two_solver_results()
        names = list(results.keys())
        summary = compute_amplitude_summary(results, names, None)
        path = render_html_with_table(fig, summary, "check_plotly", "Amplitude", tmp_path)
        content = path.read_text()
        assert "plotly" in content.lower()

    def test_html_contains_table(self, tmp_path):
        fig = go.Figure()
        fig.update_layout(title_text="T")
        results = _build_two_solver_results()
        names = list(results.keys())
        summary = compute_amplitude_summary(results, names, [0.0])
        path = render_html_with_table(fig, summary, "check_table", "Amplitude", tmp_path)
        content = path.read_text()
        assert "<table>" in content

    def test_html_contains_title(self, tmp_path):
        fig = go.Figure()
        fig.update_layout(title_text="My RAO Title")
        results = _build_two_solver_results()
        names = list(results.keys())
        summary = compute_amplitude_summary(results, names, [0.0])
        path = render_html_with_table(fig, summary, "title_check", "Amplitude", tmp_path)
        content = path.read_text()
        assert "My RAO Title" in content

    def test_filename_matches(self, tmp_path):
        fig = go.Figure()
        fig.update_layout(title_text="T")
        results = _build_two_solver_results()
        names = list(results.keys())
        summary = compute_phase_summary(results, names, [0.0])
        path = render_html_with_table(fig, summary, "my_output", "Phase", tmp_path)
        assert path.name == "my_output.html"

    def test_html_has_grid_layout(self, tmp_path):
        fig = go.Figure()
        fig.update_layout(title_text="T")
        results = _build_two_solver_results()
        names = list(results.keys())
        summary = compute_amplitude_summary(results, names, [0.0])
        path = render_html_with_table(fig, summary, "grid_check", "Amplitude", tmp_path)
        content = path.read_text()
        assert "grid" in content

    def test_phase_mode_rendering(self, tmp_path):
        fig = go.Figure()
        fig.update_layout(title_text="Phase Test")
        results = _build_two_solver_results()
        names = list(results.keys())
        summary = compute_phase_summary(results, names, [0.0])
        path = render_html_with_table(fig, summary, "phase_render", "Phase", tmp_path)
        content = path.read_text()
        assert "Phase@Peak" in content


def _grid_results(names="AB"):
    results = {s: _make_solver_results(s) for s in names}
    for result in results.values():
        for dof in DOF:
            comp = getattr(result.raos, dof.name.lower())
            comp.frequencies.values = np.array([0.8, 0.85, 0.9, 0.95, 1])
            comp.frequencies.periods = 2*np.pi / comp.frequencies.values
            comp.frequencies.count = 5
            comp.headings.values = np.array([0., 90.])
            comp.headings.count = 2
            comp.magnitude = np.arange(1., 6.)[:, None] * np.ones((1, 2))
            comp.phase = np.zeros((5, 2))
    return results


def test_report_rotation_units():
    from digitalmodel.hydrodynamics.diffraction.benchmark_correlation import build_raw_rao_data_html

    results = _grid_results()
    roll = results["B"].raos.roll
    roll.unit = "rad/m"
    roll.magnitude[:] = 0.01
    html = build_raw_rao_data_html(results, list(results))
    assert "<td>0.572958</td>" in html
    roll.magnitude[:] = np.pi / 180
    results["A"].raos.roll.magnitude[:] = 1
    row = compute_amplitude_summary(results, list(results), [0])[3]["rows"][1]
    assert float(row["peak_amp"]) == 1 and float(row["diff_pct"]) == 0


def test_raw_grids_independent():
    from digitalmodel.hydrodynamics.diffraction.benchmark_correlation import build_raw_rao_data_html

    results = _grid_results()
    comp = results["B"].raos.surge
    comp.frequencies.values = np.array([0.9, 0.925, 0.95, 1.025, 1.1])
    comp.frequencies.periods = 2*np.pi / comp.frequencies.values
    comp.magnitude[:, 0] = [1, 1.5, 2, 3.5, 5]
    html = build_raw_rao_data_html(results, list(results), [0])
    assert "<td>6.6139</td><td>2</td>" in html.replace("\n", "")


def test_report_phase_sign():
    results = _grid_results()
    results["A"].phase_convention = "iso_lead"
    results["B"].phase_convention = "orcina_lag"
    results["A"].raos.surge.phase[:] = 60
    results["B"].raos.surge.phase[:] = -60
    row = compute_phase_summary(results, list(results), [0])[0]["rows"][1]
    assert float(row["phase_diff"]) == 0


@pytest.mark.parametrize("bad", [np.nan, 0])
def test_no_peak_phase(bad):
    results = _grid_results()
    mag = results["B"].raos.surge.magnitude
    if np.isnan(bad):
        mag[2] = bad
    else:
        mag[:] = 0
    row = compute_phase_summary(results, list(results), [0])[0]["rows"][1]
    assert row["phase_at_peak"] == row["phase_diff"] == "unavailable"


def test_longest_period():
    results = _grid_results()
    comp = results["A"].raos.surge
    comp.frequencies.values = comp.frequencies.values[::-1]
    comp.frequencies.periods = comp.frequencies.periods[::-1]
    comp.phase[:, 0] = [80, 50, 20, 15, 10]
    amp = compute_amplitude_summary(results, list(results), [0])[0]["rows"][0]
    phase = compute_phase_summary(results, list(results), [0])[0]["rows"][0]
    assert float(amp["long_period_amp"]) == 5 and float(phase["long_period_phase"]) == 10


@pytest.mark.parametrize("case", ["rotation", "frequency", "heading", "axis"])
def test_difference_coordinates(case, tmp_path, monkeypatch):
    from digitalmodel.hydrodynamics.diffraction import benchmark_rao_plots as plots

    results = _grid_results()
    first, second = (r.raos.surge for r in results.values())
    if case == "rotation":
        results["B"].raos.roll.unit = "rad/m"
        results["B"].raos.roll.magnitude *= np.pi / 180
    elif case == "frequency":
        second.frequencies.values = np.array([0.8, 0.825, 0.85, 0.925, 1])
        second.frequencies.periods = 2*np.pi / second.frequencies.values
        for comp in (first, second):
            comp.magnitude[:, 0] = 2 * comp.frequencies.values
    elif case == "heading":
        first.magnitude[:, 1] = 0.2
        second.headings.values = first.headings.values[::-1]
        second.magnitude = first.magnitude[:, ::-1]
    monkeypatch.setattr(plots, "save_figure", lambda fig, *args: fig)
    fig = plots.plot_difference("A", results, list(results), tmp_path, "period", True, [0])
    if case == "axis":
        assert fig.layout.xaxis6.title.text == "Period (s)"
    trace = fig.data[3 if case == "rotation" else 0]
    assert trace.y == pytest.approx(np.zeros(5), abs=1e-12)


def test_worst_pair_report():
    from digitalmodel.hydrodynamics.diffraction.benchmark_dof_sections import build_dof_report_sections
    from digitalmodel.hydrodynamics.diffraction.multi_solver_comparator import MultiSolverComparator

    results = _grid_results("ABC")
    results["C"].raos.surge.magnitude *= 2
    report = MultiSolverComparator(results).generate_report()
    html = build_dof_report_sections(report, results, list(results), "period", False)
    assert "3.3166</td>" in html and "5.0000 m/m" in html


def test_filtered_phase_report():
    from digitalmodel.hydrodynamics.diffraction.benchmark_dof_sections import build_dof_report_sections
    from digitalmodel.hydrodynamics.diffraction.multi_solver_comparator import MultiSolverComparator

    results = _grid_results()
    results["B"].raos.surge.phase[:] = [100, 120]
    report = MultiSolverComparator(results).generate_report()
    html = build_dof_report_sections(report, results, list(results), "period", False, [0])
    assert "displayed headings 100.0&deg;" in html and "120.0 deg" in html
    assert "good phase agreement" not in html


def test_difference_converts_hz_before_alignment(tmp_path, monkeypatch):
    from digitalmodel.hydrodynamics.diffraction import benchmark_rao_plots as plots

    results = _grid_results()
    results["B"].raos.surge.frequencies.unit = "Hz"
    monkeypatch.setattr(plots, "save_figure", lambda fig, *args: fig)
    fig = plots.plot_difference("A", results, list(results), tmp_path, "period", False)
    # 0.8..1 Hz is 5.03..6.28 rad/s, outside A's 0.8..1 rad/s: no surge difference.
    assert {t.name for t in fig.data if t.yaxis == "y"} == set()
    assert {t.name for t in fig.data if t.yaxis == "y2"} == {"B H0", "B H90"}


@pytest.mark.parametrize("bad", [True, np.bool_(True), np.ma.masked, np.nan,
                                 None, np.timedelta64(1, "s"), np.datetime64("NaT"),
                                 1j, "bad"])
def test_difference_refuses_missing_or_invalid_column(bad):
    from digitalmodel.hydrodynamics.diffraction.benchmark_rao_helpers import aligned_heading

    results = _grid_results()
    a, b = (r.raos.surge for r in results.values())
    b.magnitude = b.magnitude.astype(object)
    b.magnitude[:, 1] = [bad] * 5
    with pytest.raises((TypeError, ValueError)):
        aligned_heading(a, b, np.int32(90))


def test_report_preserves_heading_refusal():
    from digitalmodel.hydrodynamics.diffraction.benchmark_dof_sections import build_dof_report_sections
    from digitalmodel.hydrodynamics.diffraction.multi_solver_comparator import MultiSolverComparator

    results = _grid_results()
    for dof in DOF:
        getattr(results["B"].raos, dof.name.lower()).headings.values = np.array([0, 45])
    report = MultiSolverComparator(results).generate_report()
    html = build_dof_report_sections(report, results, list(results), "period", False)
    assert "REFUSED" in html and "Comparison was refused" in html
    assert "A H90" in html and "B H45" in html
    assert "B H90" not in html and "A H45" not in html
    assert "0.0000 m/m" not in html


def _dof_html(html, dof):
    return html.split(f'id="dof-{dof}"')[1].split('class="dof-section"')[0].replace("\n", "")


def _strip_pair_refusals(report):
    """Mimic a comparator that ignores headings: no pair-level refusal."""
    for pair in report.pairwise_results.values():
        for comparison in pair.rao_comparisons.values():
            comparison.refusal_reason = None
            comparison.magnitude_stats.quality = comparison.phase_stats.quality = "COMPARED"


def test_report_heading_refusal_without_pair_reason():
    from digitalmodel.hydrodynamics.diffraction.benchmark_dof_sections import build_dof_report_sections
    from digitalmodel.hydrodynamics.diffraction.multi_solver_comparator import MultiSolverComparator

    results = _grid_results()
    for dof in DOF:
        getattr(results["B"].raos, dof.name.lower()).headings.values = np.array([0, 45])
    report = MultiSolverComparator(results).generate_report()
    _strip_pair_refusals(report)
    html = build_dof_report_sections(report, results, list(results), "period", False)
    surge = _dof_html(html, "surge")
    assert "REFUSED" in surge and "Incompatible RAO headings" in surge
    assert "A H90" in surge and "B H45" in surge and "B H90" not in surge
    assert "<td>Unavailable</td>" in surge


def _normalized_roll_results(comparator_sees_raw_units):
    from digitalmodel.hydrodynamics.diffraction.multi_solver_comparator import MultiSolverComparator

    results = _grid_results("ABC")
    lag = np.array([12., 24, 36, 48, 60])[:, None] * np.ones((1, 2))
    for name, result in results.items():
        result.phase_convention = "iso_lead" if name == "C" else "orcina_lag"
        for dof in DOF:
            getattr(result.raos, dof.name.lower()).phase = -lag if name == "C" else lag.copy()
    roll = results["C"].raos.roll
    roll.magnitude = roll.magnitude * np.pi / 180
    roll.unit = "deg/m" if comparator_sees_raw_units else "rad/m"
    report = MultiSolverComparator(results).generate_report()
    roll.unit = "rad/m"
    if comparator_sees_raw_units:
        _strip_pair_refusals(report)
    return report, results


def test_worst_pair_uses_normalized_values():
    from digitalmodel.hydrodynamics.diffraction.benchmark_dof_sections import build_dof_report_sections

    report, results = _normalized_roll_results(comparator_sees_raw_units=True)
    roll = _dof_html(build_dof_report_sections(report, results, list(results), "period", False), "roll")
    assert "<td>Magnitude RMS error</td><td>0.0000</td>" in roll
    assert "0.0000 deg/m" in roll and "<td>0.0 deg</td>" in roll


def test_worst_pair_unit_refusal_is_unavailable():
    from digitalmodel.hydrodynamics.diffraction.benchmark_dof_sections import build_dof_report_sections

    report, results = _normalized_roll_results(comparator_sees_raw_units=False)
    roll = _dof_html(build_dof_report_sections(report, results, list(results), "period", False), "roll")
    assert "<td>Magnitude RMS error</td><td>Unavailable</td>" in roll
    assert "4.9127" not in roll and "3.2587" not in roll


def test_insufficient_sampling_metrics_unavailable():
    from digitalmodel.hydrodynamics.diffraction.benchmark_dof_sections import build_dof_report_sections
    from digitalmodel.hydrodynamics.diffraction.multi_solver_comparator import MultiSolverComparator

    results = _grid_results()
    for scale, result in zip((1, 2), results.values()):
        for dof in DOF:
            comp = getattr(result.raos, dof.name.lower())
            comp.frequencies.values = np.array([0.8, 0.85, 0.9])
            comp.frequencies.periods = 2*np.pi / comp.frequencies.values
            comp.frequencies.count = 3
            comp.magnitude = scale * np.array([1., 2, 3])[:, None] * np.ones((1, 2))
            comp.phase = np.zeros((3, 2))
    report = MultiSolverComparator(results).generate_report()
    assert report.pairwise_results["A-vs-B"].rao_comparisons["surge"].magnitude_stats.quality == "INSUFFICIENT_SAMPLING"
    surge = _dof_html(build_dof_report_sections(report, results, list(results), "period", False), "surge")
    assert "<td>Magnitude RMS error</td><td>Unavailable</td>" in surge
    assert "0.0000" not in surge


@pytest.mark.parametrize("case", ["nan", "missing_column", "int32"])
def test_report_metrics_unusual_inputs(case):
    from digitalmodel.hydrodynamics.diffraction.benchmark_dof_sections import build_dof_report_sections
    from digitalmodel.hydrodynamics.diffraction.multi_solver_comparator import MultiSolverComparator

    results = _grid_results()
    report = MultiSolverComparator(results).generate_report()
    _strip_pair_refusals(report)
    surge = results["B"].raos.surge
    if case == "nan":
        surge.magnitude[2, 0] = np.nan
    elif case == "missing_column":
        surge.magnitude = surge.magnitude.astype(object)
        surge.magnitude[:, 1] = None
    else:
        for result in results.values():
            result.raos.surge.headings.values = np.array([0, 90], dtype=np.int32)
        surge.magnitude[:, :] *= 2
    html = _dof_html(build_dof_report_sections(report, results, list(results), "period", False), "surge")
    if case == "int32":
        # Differences 1..5 at both headings: RMS sqrt(55/5) = sqrt(11) = 3.3166.
        assert "<td>Magnitude RMS error</td><td>3.3166</td>" in html and "5.0000 m/m" in html
    else:
        assert "<td>Magnitude RMS error</td><td>Unavailable</td>" in html
        assert "unavailable" in html and ">nan<" not in html


def test_runner_keeps_each_solver_heading(tmp_path):
    from digitalmodel.hydrodynamics.diffraction.benchmark_runner import BenchmarkConfig, BenchmarkRunner

    results = _grid_results()
    for dof in DOF:
        getattr(results["B"].raos, dof.name.lower()).headings.values = np.array([0, 45], dtype=np.int32)
    run = BenchmarkRunner(BenchmarkConfig(output_dir=tmp_path, reference_solver="A")).run_from_results(results)
    assert run.success
    for kind in ("amplitude", "phase", "combined"):
        html = (tmp_path / f"benchmark_{kind}.html").read_text()
        assert "A H90" in html and "B H45" in html
        assert "A H45" not in html and "B H90" not in html
    diff = (tmp_path / "benchmark_difference.html").read_text()
    assert "B H0" in diff and "B H90" not in diff and "B H45" not in diff
    assert "REFUSED" in run.report_html_path.read_text()


def test_report_withholds_positional_verdict():
    from digitalmodel.hydrodynamics.diffraction.benchmark_dof_sections import build_dof_report_sections
    from digitalmodel.hydrodynamics.diffraction.multi_solver_comparator import ComparisonPolicy, MultiSolverComparator

    results = _grid_results()
    for result in results.values():
        result.raos.roll.magnitude[:, 1] *= 2
        result.raos.roll.phase[:] = np.arange(10, 51, 10)[:, None]
    # Capture the verdict a positional comparator supplies, then expose the labels.
    policy = ComparisonPolicy(0.02, 0.0001, 0.95, "test")
    report = MultiSolverComparator(results, policy=policy).generate_report()
    assert report.consensus_by_dof["ROLL"].consensus_level == "FULL"
    results["B"].raos.roll.headings.values = np.array([90, 0], dtype=np.int32)
    roll = _dof_html(build_dof_report_sections(report, results, list(results), "period", False), "roll")
    # Centered cross sum 220 - 10*4.5², squared sum 275 - 10*4.5².
    assert "0.2414" in roll and "3.3166" in roll and "5.0000 deg/m" in roll
    assert "FULL" not in roll and "full agreement" not in roll and "REFUSED" in roll


@pytest.mark.parametrize("case", ["phase", "magnitude", "heading"])
def test_runner_keeps_usable_columns(tmp_path, case):
    import yaml
    from digitalmodel.hydrodynamics.diffraction.benchmark_runner import BenchmarkConfig, BenchmarkRunner
    from digitalmodel.hydrodynamics.diffraction.benchmark_rao_plots import plot_amplitude_overlay

    results = _grid_results()
    comp = results["B"].raos.roll
    if case == "phase":
        results["B"].phase_convention = "iso_lead"
        comp.phase = np.full((5, 2), 30, dtype=object)
        comp.phase[2, 1] = None
    elif case == "magnitude":
        comp.unit = "rad/m"
        comp.magnitude = np.full((5, 2), np.pi / 180, dtype=object)
        comp.magnitude[:, 1] = None
    else:
        comp.headings.values = np.array([0, np.nan])
    plot_amplitude_overlay(results, list(results), tmp_path, "period", False)
    run = BenchmarkRunner(BenchmarkConfig(output_dir=tmp_path)).run_from_results(results)
    assert run.success
    roll = _dof_html(run.report_html_path.read_text(), "roll")
    assert "B H0" in roll
    if case == "heading":
        assert "B H90" not in roll
    assert "REFUSED" in roll and "<td>Unavailable</td>" in roll and ">nan<" not in roll
    raw = yaml.safe_load(run.hydro_data_yaml_path.read_text())["solvers"]["B"]["raos"]["roll"]
    if case == "phase":
        assert raw["phase_deg"][2][1] is None
        rows = compute_phase_summary(results, list(results), None)[3]["rows"]
        assert rows[2]["phase_at_peak"] == "-30.0" and rows[3]["phase_at_peak"] == "unavailable"
    elif case == "magnitude":
        assert all(row[1] is None for row in raw["magnitude"])
        rows = compute_amplitude_summary(results, list(results), None)[3]["rows"]
        assert rows[2]["peak_amp"] == "1" and rows[3]["peak_amp"] == "unavailable"


@pytest.mark.parametrize("bad", [True, np.bool_(True), np.ma.masked, np.nan, None,
                                 np.timedelta64(1, "s"), np.datetime64("NaT"), 1j, "bad"])
def test_invalid_samples_refused_before_conversion(bad):
    from digitalmodel.hydrodynamics.diffraction.benchmark_rao_helpers import report_component

    result = _grid_results()["B"]
    result.phase_convention = "iso_lead"
    roll = result.raos.roll
    roll.unit = "rad/m"
    roll.magnitude = np.full((5, 2), np.pi / 180, dtype=object)
    roll.phase = np.full((5, 2), np.int32(30), dtype=object)
    roll.phase[2, 1] = roll.magnitude[2, 1] = bad
    displayed = report_component(result, "roll")
    assert displayed.magnitude[:, 0] == pytest.approx(np.ones(5))
    assert np.all(displayed.phase[:, 0] == -30)
    assert np.isnan(displayed.magnitude[:, 1]).all() and np.isnan(displayed.phase[:, 1]).all()
    assert roll.unit == "rad/m" and roll.phase[0, 0] == 30


def test_annotation_uses_worst_pair():
    from digitalmodel.hydrodynamics.diffraction.benchmark_dof_sections import build_dof_report_sections
    from digitalmodel.hydrodynamics.diffraction.multi_solver_comparator import MultiSolverComparator

    results = _grid_results("ABC")
    for result, phase in zip(results.values(), (30, -30, 90)):
        result.phase_convention = "orcina_lag"
        result.raos.roll.phase[:] = phase
    report = MultiSolverComparator(results).generate_report()
    roll = _dof_html(build_dof_report_sections(report, results, list(results), "period", False), "roll")
    # 90 - (-30) = 120 at the first period 2*pi/0.8.
    assert "120.0 deg" in roll and "at (7.9s, -30" in roll and "B vs C" in roll


def test_masked_response_keeps_shared_difference(tmp_path):
    from digitalmodel.hydrodynamics.diffraction.benchmark_correlation import build_raw_rao_data_html
    from digitalmodel.hydrodynamics.diffraction.benchmark_rao_plots import plot_difference

    results = _grid_results()
    for result in results.values():
        roll = result.raos.roll
        roll.magnitude = np.ma.array(roll.magnitude, mask=False)
        roll.magnitude[:, 1] = np.ma.masked
    raw = build_raw_rao_data_html(results, list(results))
    assert "<td>unavailable</td>" in raw and ">nan<" not in raw
    html = plot_difference("A", results, list(results), tmp_path, "period", False).read_text()
    # The five other DOFs keep both headings. Roll keeps only the shared valid heading.
    assert html.count("B H0") == 6 and html.count("B H90") == 5


@pytest.mark.parametrize("bad", [True, np.bool_(False), np.ma.masked, np.nan, None,
                                 np.timedelta64(0, "s"), np.datetime64("NaT"), 1j, "bad"])
def test_refuse_invalid_heading_axis(bad):
    from digitalmodel.hydrodynamics.diffraction.benchmark_rao_helpers import get_heading_indices

    roll = _grid_results()["A"].raos.roll
    roll.headings.values = np.array([np.int32(0), bad], dtype=object)
    with pytest.raises((ValueError, TypeError)):
        get_heading_indices(roll, None)


def test_magnitude_consensus_is_not_a_phase_verdict():
    from digitalmodel.hydrodynamics.diffraction.benchmark_dof_sections import build_dof_report_sections
    from digitalmodel.hydrodynamics.diffraction.multi_solver_comparator import ComparisonPolicy, MultiSolverComparator

    results = _grid_results()
    for name, result in results.items():
        result.phase_convention = "orcina_lag" if name == "A" else "iso_lead"
        result.raos.roll.phase = np.array([10., 20, 30, 40, 50])[:, None] * np.ones((1, 2))
    report = MultiSolverComparator(results, policy=ComparisonPolicy(0.02, 0.0001, 0.95, "test")).generate_report()
    roll = _dof_html(build_dof_report_sections(report, results, list(results), "period", False), "roll")
    # Normalized lag phases 10..50 against -10..-50: largest difference 2 x 50 = 100 deg.
    assert "0.4411" in roll and "100.0 deg" in roll
    assert "Magnitude consensus: FULL" in roll
    assert "on Roll magnitude; the consensus rule does not test phase" in roll
    assert "Roll response" not in roll


def _set_axis(results, solver, frequencies, periods=None, unit="rad/s"):
    for dof in DOF:
        comp = getattr(results[solver].raos, dof.name.lower())
        comp.frequencies.values = np.asarray(frequencies, dtype=float)
        comp.frequencies.periods = (2 * np.pi / comp.frequencies.values if periods is None
                                    else np.asarray(periods, dtype=float))
        comp.frequencies.unit = unit
        n = len(frequencies)
        comp.frequencies.count = n
        comp.magnitude = comp.magnitude[:n]
        comp.phase = comp.phase[:n]


@pytest.mark.parametrize("case", ["overlap", "sampling", "nan_frequency", "repeated_heading"])
def test_runner_completes_with_refused_comparison(tmp_path, case):
    from digitalmodel.hydrodynamics.diffraction.benchmark_runner import BenchmarkConfig, BenchmarkRunner

    results = _grid_results()
    if case == "overlap":
        _set_axis(results, "B", np.linspace(0.81, 1.01, 5))
    elif case == "sampling":
        _set_axis(results, "A", [0.8, 0.85, 0.9])
        _set_axis(results, "B", [0.81, 0.86, 0.91])
    elif case == "nan_frequency":
        periods = 2 * np.pi / np.array([0.8, 0.85, 0.9, 0.95, 1])
        _set_axis(results, "B", [0.8, 0.85, np.nan, 0.95, 1], periods=periods)
    else:
        for dof in DOF:
            getattr(results["B"].raos, dof.name.lower()).headings.values = np.array([0., 0.])
    run = BenchmarkRunner(BenchmarkConfig(output_dir=tmp_path, reference_solver="A")).run_from_results(results)
    assert run.success
    report = run.report_html_path.read_text()
    assert "REFUSED" in report and "Magnitude consensus" not in report
    diff = (tmp_path / "benchmark_difference.html").read_text()
    assert "B H0" not in diff and "B H90" not in diff
    if case in ("nan_frequency", "repeated_heading"):
        # The unusable axis or ambiguous heading has no displayed coordinate.
        assert "B H0" not in _dof_html(report, "surge")


def test_hz_overlay_is_plotted_in_rad_s(tmp_path, monkeypatch):
    from digitalmodel.hydrodynamics.diffraction import benchmark_rao_plots as plots

    results = _grid_results()
    f = np.array([0.8, 0.85, 0.9, 0.95, 1])
    _set_axis(results, "B", f, periods=1 / f, unit="Hz")
    monkeypatch.setattr(plots, "render_html_with_table", lambda fig, *args: fig)
    fig = plots.plot_amplitude_overlay(results, list(results), tmp_path, "frequency", False)
    trace = next(t for t in fig.data if t.name == "B H0")
    # 2 * pi * 0.8 = 5.026548 rad/s.
    assert trace.x[0] == pytest.approx(5.026548, abs=1e-6)
    assert fig.layout.xaxis6.title.text == "Frequency (rad/s)"
    assert results["B"].raos.surge.frequencies.unit == "Hz"


@pytest.mark.parametrize("conventions", [("iso_lead", "iso_lead"), ("iso_lead", "orcina_lag"),
                                         ("orcina_lag", "orcina_lag"), ("orcina_lag", "iso_lead")])
def test_phase_rounding_keeps_magnitude_verdict(conventions):
    from digitalmodel.hydrodynamics.diffraction.benchmark_dof_sections import build_dof_report_sections
    from digitalmodel.hydrodynamics.diffraction.multi_solver_comparator import ComparisonPolicy, MultiSolverComparator

    results = _grid_results()
    phase_a = np.array([[10., 0], [20, 0], [30, 0], [40, 0], [50, 0]])
    phase_b = phase_a.copy()
    phase_b[3, 0] += 100.1
    phase_b[:, 1] = np.arange(1, 6)
    for result, convention, phase in zip(results.values(), conventions, (phase_a, phase_b)):
        result.phase_convention = convention
        result.raos.roll.phase = phase
    report = MultiSolverComparator(results, policy=ComparisonPolicy(0.02, 0.0001, 0.95, "test")).generate_report()
    assert report.consensus_by_dof["ROLL"].consensus_level == "FULL"
    roll = _dof_html(build_dof_report_sections(report, results, list(results), "period", False), "roll")
    # Lead/lead: (x+180)%360-180 at 100.1 and its negated form differ in the
    # last bit, so the phase RMS differs by about 1e-14 deg, not a real change.
    assert "Magnitude consensus: FULL" in roll and "statistics differ" not in roll


def test_rad_per_m_rotation_keeps_magnitude_verdict():
    from digitalmodel.hydrodynamics.diffraction.benchmark_dof_sections import build_dof_report_sections
    from digitalmodel.hydrodynamics.diffraction.multi_solver_comparator import ComparisonPolicy, MultiSolverComparator

    results = _grid_results()
    for result in results.values():
        result.raos.roll.unit = "rad/m"
        result.raos.roll.magnitude = result.raos.roll.magnitude * np.pi / 180
        result.raos.roll.phase = np.arange(10., 51, 10)[:, None] * np.ones((1, 2))
    results["B"].raos.roll.magnitude = results["B"].raos.roll.magnitude * 1.001
    report = MultiSolverComparator(results, policy=ComparisonPolicy(0.02, 0.0001, 0.95, "test")).generate_report()
    assert report.consensus_by_dof["ROLL"].consensus_level == "FULL"
    roll = _dof_html(build_dof_report_sections(report, results, list(results), "period", False), "roll")
    # The displayed RMS is in deg/m, 180/pi = 57.3 times the comparator's rad/m RMS.
    assert "Magnitude consensus: FULL" in roll and "statistics differ" not in roll
