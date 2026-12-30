# ABOUTME: TDD tests for the interactive HTML report builder with Tom Select
# ABOUTME: Validates HTML structure, Tom Select presence, chart divs, and code toggles

import os
import tempfile
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    DesignFactors,
    DesignLoads,
    PipeGeometry,
    PipeMaterial,
    SafetyClass,
)
from digitalmodel.structural.analysis.wall_thickness_phases import (
    PhaseAnalysisRunner,
    PhaseComparisonResult,
    PipeDefinition,
    PipelinePhase,
    create_standard_phases,
)
from digitalmodel.structural.analysis.wall_thickness_interactive_report import (
    InteractiveReportBuilder,
)


def make_builder_with_util_chart():
    builder = InteractiveReportBuilder()
    geom = PipeGeometry(outer_diameter=0.27305, wall_thickness=0.0214, corrosion_allowance=0.001)
    mat = PipeMaterial(grade="X65", smys=448e6, smts=531e6)
    builder.add_utilisation_vs_wt_chart(
        geometry=geom,
        material=mat,
        internal_pressure=20e6,
        external_pressure=5e6,
        codes=[DesignCode.DNV_ST_F101, DesignCode.API_RP_1111, DesignCode.PD_8010_2],
        wt_steps=5,
    )
    return builder


def make_builder_with_phase_chart():
    builder = InteractiveReportBuilder()
    pipe = PipeDefinition(
        outer_diameter=0.27305, wall_thickness=0.0214,
        grade="X65", smys=448e6, smts=531e6,
        corrosion_allowance=0.001,
    )
    phases = create_standard_phases(water_depth=500, design_pressure=20e6)
    codes = [DesignCode.DNV_ST_F101, DesignCode.API_RP_1111]
    runner = PhaseAnalysisRunner(pipe, phases, codes)
    comparison = runner.run()
    builder.add_phase_comparison_chart(comparison)
    return builder


class TestInteractiveReportStructure:
    def test_build_returns_html_string(self):
        builder = make_builder_with_util_chart()
        with tempfile.TemporaryDirectory() as tmpdir:
            path = os.path.join(tmpdir, "report.html")
            html = builder.build(path)
            assert isinstance(html, str)
            assert len(html) > 0

    def test_build_creates_file(self):
        builder = make_builder_with_util_chart()
        with tempfile.TemporaryDirectory() as tmpdir:
            path = os.path.join(tmpdir, "report.html")
            builder.build(path)
            assert os.path.isfile(path)

    def test_html_contains_doctype(self):
        builder = make_builder_with_util_chart()
        with tempfile.TemporaryDirectory() as tmpdir:
            path = os.path.join(tmpdir, "report.html")
            html = builder.build(path)
            assert "<!DOCTYPE html>" in html

    def test_html_contains_title(self):
        builder = make_builder_with_util_chart()
        with tempfile.TemporaryDirectory() as tmpdir:
            path = os.path.join(tmpdir, "report.html")
            html = builder.build(path, title="Test Report")
            assert "Test Report" in html


class TestTomSelectPresence:
    def test_html_contains_tom_select_css(self):
        builder = make_builder_with_util_chart()
        with tempfile.TemporaryDirectory() as tmpdir:
            path = os.path.join(tmpdir, "report.html")
            html = builder.build(path)
            assert "tom-select.css" in html

    def test_html_contains_tom_select_js(self):
        builder = make_builder_with_util_chart()
        with tempfile.TemporaryDirectory() as tmpdir:
            path = os.path.join(tmpdir, "report.html")
            html = builder.build(path)
            assert "tom-select.complete.min.js" in html

    def test_html_contains_code_select_element(self):
        builder = make_builder_with_util_chart()
        with tempfile.TemporaryDirectory() as tmpdir:
            path = os.path.join(tmpdir, "report.html")
            html = builder.build(path)
            assert 'id="code-select"' in html

    def test_html_contains_code_options(self):
        builder = make_builder_with_util_chart()
        with tempfile.TemporaryDirectory() as tmpdir:
            path = os.path.join(tmpdir, "report.html")
            html = builder.build(path)
            assert "DNV-ST-F101" in html
            assert "API-RP-1111" in html
            assert "PD-8010-2" in html

    def test_html_options_are_pre_selected(self):
        builder = make_builder_with_util_chart()
        with tempfile.TemporaryDirectory() as tmpdir:
            path = os.path.join(tmpdir, "report.html")
            html = builder.build(path)
            # All options should have 'selected' attribute
            assert html.count("selected") >= 3


class TestChartPresence:
    def test_html_contains_utilisation_chart_div(self):
        builder = make_builder_with_util_chart()
        with tempfile.TemporaryDirectory() as tmpdir:
            path = os.path.join(tmpdir, "report.html")
            html = builder.build(path)
            assert "chart-util-vs-wt" in html

    def test_html_contains_plotly_cdn(self):
        builder = make_builder_with_util_chart()
        with tempfile.TemporaryDirectory() as tmpdir:
            path = os.path.join(tmpdir, "report.html")
            html = builder.build(path)
            assert "plotly" in html.lower()

    def test_html_contains_phase_chart_div(self):
        builder = make_builder_with_phase_chart()
        with tempfile.TemporaryDirectory() as tmpdir:
            path = os.path.join(tmpdir, "report.html")
            html = builder.build(path)
            assert "chart-phase-comparison" in html


class TestToggleJavaScript:
    def test_html_contains_plotly_restyle(self):
        builder = make_builder_with_util_chart()
        with tempfile.TemporaryDirectory() as tmpdir:
            path = os.path.join(tmpdir, "report.html")
            html = builder.build(path)
            assert "Plotly.restyle" in html

    def test_html_contains_change_listener(self):
        builder = make_builder_with_util_chart()
        with tempfile.TemporaryDirectory() as tmpdir:
            path = os.path.join(tmpdir, "report.html")
            html = builder.build(path)
            assert "on('change'" in html

    def test_html_contains_meta_code_reference(self):
        builder = make_builder_with_util_chart()
        with tempfile.TemporaryDirectory() as tmpdir:
            path = os.path.join(tmpdir, "report.html")
            html = builder.build(path)
            assert "meta" in html
            assert "code" in html


class TestMultipleCharts:
    def test_both_charts_present(self):
        builder = InteractiveReportBuilder()
        geom = PipeGeometry(outer_diameter=0.27305, wall_thickness=0.0214, corrosion_allowance=0.001)
        mat = PipeMaterial(grade="X65", smys=448e6, smts=531e6)
        builder.add_utilisation_vs_wt_chart(
            geometry=geom, material=mat,
            internal_pressure=20e6, external_pressure=5e6,
            codes=[DesignCode.DNV_ST_F101, DesignCode.API_RP_1111],
            wt_steps=3,
        )
        pipe = PipeDefinition(
            outer_diameter=0.27305, wall_thickness=0.0214,
            grade="X65", smys=448e6, smts=531e6, corrosion_allowance=0.001,
        )
        phases = create_standard_phases(water_depth=500, design_pressure=20e6)
        runner = PhaseAnalysisRunner(pipe, phases, [DesignCode.DNV_ST_F101, DesignCode.API_RP_1111])
        comparison = runner.run()
        builder.add_phase_comparison_chart(comparison)

        with tempfile.TemporaryDirectory() as tmpdir:
            path = os.path.join(tmpdir, "report.html")
            html = builder.build(path)
            assert "chart-util-vs-wt" in html
            assert "chart-phase-comparison" in html


def _wall_chart(**overrides):
    inputs = dict(
        geometry=PipeGeometry(0.4, 0.02), material=PipeMaterial("synthetic", 400e6, 500e6),
        internal_pressure=20e6, external_pressure=0, codes=[DesignCode.ASME_B31_8],
        wt_min=0.01, wt_max=0.02, wt_steps=3,
    )
    builder = InteractiveReportBuilder()
    builder.add_utilisation_vs_wt_chart(**(inputs | overrides))
    return builder._charts[0]["fig"]


def test_unsigned_pressures_keep_signed_burst_differential():
    fig = _wall_chart(internal_pressure=np.uint32(0), external_pressure=np.uint32(1_000_000))
    burst = next(trace for trace in fig.data if trace.name.endswith("burst"))
    # Hand check in MPa. Net pressure is -1. Barlow resistance is 2 S t F / D.
    assert list(burst.x) == pytest.approx([10, 15, 20])
    assert list(burst.y) == pytest.approx([-1 / (2 * 400 * t * 0.72 / 400) for t in burst.x])


@pytest.mark.parametrize("name, value", [
    ("wt_min", float("nan")), ("wt_min", False), ("wt_min", -0.01),
    ("wt_max", 0.2), ("wt_max", None), ("wt_max", "0.02"), ("wt_min", None),
    ("wt_max", np.timedelta64(1)), ("wt_min", np.int32(0)),
    ("wt_steps", True), ("wt_steps", 0), ("wt_steps", None),
    ("internal_pressure", float("nan")), ("external_pressure", -1),
    ("codes", []), ("codes", ["ASME-B31.8"]), ("safety_class", "high"),
    ("geometry", None), ("material", None),
])
def test_wall_chart_refuses_invalid_inputs(name, value):
    with pytest.raises((TypeError, ValueError), match=name):
        _wall_chart(**{name: value})


def test_wall_chart_does_not_drop_exhausted_wall():
    # 10 mm minus 10 mm corrosion leaves zero, even though thicker walls pass.
    with pytest.raises(ValueError, match="Remaining wall"):
        _wall_chart(geometry=PipeGeometry(0.4, 0.02, 0.01), internal_pressure=5e6)


def test_empty_phase_changelog_cites_chart_guard():
    # Commit 1c3fb99f4 added the chart guard and its regression in #8743.
    root = Path(__file__).resolve().parents[1]
    fragment = root / "changelog.d/9284-empty-phase-report-test.md"
    release = fragment if fragment.exists() else root / "CHANGELOG.md"
    entries = release.read_text(encoding="utf-8").splitlines()
    assert any("#9284" in line and "#8743" in line.partition("PhaseComparisonResult")[2]
               for line in entries)


def test_empty_phase_run_has_no_utilisation_to_compare():
    pipe = PipeDefinition(outer_diameter=0.4, wall_thickness=0.02,
                          grade="synthetic", smys=400e6, smts=500e6)
    # The runner refuses an empty phase list (#8728), so build the empty
    # comparison directly to check that the chart refuses it as well (#8743).
    with pytest.raises(ValueError, match="at least one PipelinePhase"):
        PhaseAnalysisRunner(pipe, [], [DesignCode.ASME_B31_8]).run()
    empty = PhaseComparisonResult(pipe=pipe, phases=[], codes=[DesignCode.ASME_B31_8])
    for comparison in (empty, None):
        with pytest.raises(ValueError, match="comparison"):
            InteractiveReportBuilder().add_phase_comparison_chart(comparison)


@pytest.mark.parametrize("od", [0.0603, 0.073, 0.080])
def test_report_command_accepts_small_diameter_pipe(od, tmp_path):
    from click.testing import CliRunner
    from digitalmodel.structural.analysis.cli import cli

    out = tmp_path / "report.html"
    result = CliRunner().invoke(cli, [
        "report", "--od", str(od), "--wt", "0.00554", "--codes", "ASME", "--output", str(out),
    ])
    assert result.exit_code == 0, result.output + repr(result.exception)
    html = out.read_text()
    assert "chart-util-vs-wt" in html and "chart-phase-comparison" in html


@pytest.mark.parametrize("od, low_mm, high_mm", [
    # wt_max = min(40, 0.45 OD); wt_min = min(10, wt_max / 4), in mm.
    (0.0603, 6.78375, 27.135),   # 0.45 * 60.3 = 27.135; 27.135 / 4 = 6.78375
    (0.080, 9.0, 36.0),          # 0.45 * 80 = 36; 36 / 4 = 9
    (0.1143, 10.0, 40.0),        # 0.45 * 114.3 = 51.435 > 40, so unchanged
])
def test_default_sweep_follows_diameter(od, low_mm, high_mm):
    builder = InteractiveReportBuilder()
    builder.add_utilisation_vs_wt_chart(
        geometry=PipeGeometry(od, 0.00554), material=PipeMaterial("synthetic", 400e6, 500e6),
        internal_pressure=20e6, external_pressure=0, codes=[DesignCode.ASME_B31_8], wt_steps=3,
    )
    fig = builder._charts[0]["fig"]
    x = list(fig.data[0].x)
    assert x[0] == pytest.approx(low_mm)
    assert x[-1] == pytest.approx(high_mm)
    assert x[-1] < od * 1000 / 2


def test_explicit_bounds_at_half_diameter_still_refused():
    with pytest.raises(ValueError, match="half the outer diameter"):
        _wall_chart(geometry=PipeGeometry(0.0603, 0.00554), wt_min=0.01, wt_max=0.04)


@pytest.mark.parametrize("value", [np.timedelta64(3), np.datetime64(3, "D"), np.bool_(True), 3.0])
def test_wall_chart_refuses_non_integer_step_counts(value):
    with pytest.raises((TypeError, ValueError), match="wt_steps"):
        _wall_chart(wt_steps=value)


def test_wall_chart_rechecks_changed_strength():
    material = PipeMaterial("synthetic", 400e6, 500e6)
    material.smys = 800e6
    with pytest.raises(ValueError, match="SMTS"):
        _wall_chart(material=material, internal_pressure=30e6)


def _two_phases(code):
    pipe = PipeDefinition(0.4, 0.01, "synthetic", 400e6, 500e6)
    phases = [PipelinePhase("Test", 17e6, 0, 0, 0), PipelinePhase("Operation", 10e6, 0, 0, 0)]
    return PhaseAnalysisRunner(pipe, phases, [code]).run()


def test_phase_chart_cannot_drop_overloaded_phase():
    comparison = _two_phases(DesignCode.ASME_B31_8)
    # Barlow limit = 2 * 400 * 10 * 0.72 / 400 = 14.4 MPa.
    assert comparison.results[0].wt_result.checks["burst"] == pytest.approx(17 / 14.4)
    comparison.phases.pop(0)
    with pytest.raises(ValueError, match="phase"):
        InteractiveReportBuilder().add_phase_comparison_chart(comparison)


@pytest.mark.parametrize("value", [True, "0.2", None, float("nan")])
def test_phase_chart_refuses_invalid_check(value):
    comparison = _two_phases(DesignCode.ASME_B31_8)
    comparison.results[0].wt_result.checks["burst"] = value
    with pytest.raises((TypeError, ValueError), match="utilisation"):
        InteractiveReportBuilder().add_phase_comparison_chart(comparison)


def test_interactive_report_identifies_unbounded_failures(tmp_path):
    # API STD 2RD strategy pressure limit = 0.8 * 0.45 * 900 * ln(400/380)
    # = 16.619 MPa. At 17 MPa the interaction is outside its domain.
    code = DesignCode.API_STD_2RD
    builder = InteractiveReportBuilder()
    builder.add_utilisation_vs_wt_chart(PipeGeometry(0.4, 0.02), PipeMaterial("synthetic", 400e6, 500e6),
                                        17e6, 0, [code], wt_min=0.01, wt_max=0.02, wt_steps=3)
    comparison = _two_phases(code)
    assert comparison.results[0].wt_result.checks["combined"] == float("inf")
    builder.add_phase_comparison_chart(comparison)
    html = builder.build(tmp_path / "report.html")
    assert "FAIL — API-STD-2RD — combined at 10.000 mm" in html
    assert "FAIL — API-STD-2RD — combined at Test" in html
    assert "FAIL — API-STD-2RD — combined at Operation" not in html
