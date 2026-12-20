"""What the reader sees for fail, missing, not-evaluated and just-over results (#5438).

Area C: hydrodynamics, orcaflex, orcawave, solvers, ansys, infrastructure and
naval_architecture writers. Each test feeds one probe through the writer's real
code path and fails on origin/main (checked by running this file with
PYTHONPATH set to an ``origin/main`` export of ``src``).
"""

from __future__ import annotations

import csv
import json
import math
from copy import deepcopy
from pathlib import Path

import pytest

NAN = float("nan")


# --------------------------------------------------------------------------- berth mooring

BERTH_INPUT = (
    Path(__file__).resolve().parents[3]
    / "examples/domains/mooring/berth_mooring/inputs.yml"
)


@pytest.fixture(scope="module")
def _berth_prepared(tmp_path_factory):
    from digitalmodel.hydrodynamics.berth_mooring import load_spec, write_campaign

    spec = load_spec(BERTH_INPUT)
    spec["sampling"]["time_step_s"] = 10
    return spec, write_campaign(spec, tmp_path_factory.mktemp("berth"))


def _berth_report(prepared, line_a_peak):
    """Lines have a 100 kN criterion, fenders none (their utilisation is missing)."""
    from digitalmodel.hydrodynamics.berth_mooring import (
        build_campaign,
        evaluate_results,
        input_digest,
    )
    from digitalmodel.hydrodynamics.berth_mooring_report import build_report

    spec, manifest = deepcopy(prepared)
    spec["criteria"] = {
        item["name"]: {"allowable_kn": 100, "source": "synthetic test criterion"}
        for item in spec["lines"]
    }
    cases = [case["name"] for case in build_campaign(spec)]
    stored = {
        "solver_version": "synthetic-test",
        "input_sha256": input_digest(spec),
        "cases": {
            name: {item["name"]: [10, 20] for item in spec["lines"] + spec["fenders"]}
            for name in cases
        },
    }
    stored["cases"][cases[0]]["line_a"] = [line_a_peak]
    manifest["response"] = evaluate_results(spec, stored)
    manifest["solver_version"] = stored["solver_version"]
    manifest["input_sha256"] = stored["input_sha256"]
    return build_report(spec, manifest)


def test_berth_headline_utilisation_just_over_limit_shows_more_digits(_berth_prepared):
    report = _berth_report(_berth_prepared, 100.4)
    summary = next(s for s in report.sections if s.key == "summary").blocks[0].markdown
    assert "Line/fender response: **FAIL**" in summary
    assert "**1.004**" in summary


def test_berth_response_table_missing_utilisation_reads_not_evaluated(_berth_prepared):
    report = _berth_report(_berth_prepared, 100.4)
    table = next(s for s in report.sections if s.key == "response").blocks[1]
    fender_rows = [row for row in table.rows if row[5] == "NOT_EVALUATED"]
    assert fender_rows
    assert all(row[4] == "not evaluated" for row in fender_rows)
    assert "1.004" in [row[4] for row in table.rows]


# --------------------------------------------------------------------------- passing ship


def test_passing_ship_benchmark_sway_badge_follows_computed_error(monkeypatch):
    from digitalmodel.hydrodynamics.passing_ship import benchmark_report as module

    real = module._run_checks

    def off_by_ten_percent(calc):
        checks = real(calc)
        checks["abeam"] = dict(checks["abeam"], sway=checks["abeam"]["sway"] * 1.1)
        return checks

    monkeypatch.setattr(module, "_run_checks", off_by_ten_percent)
    html = module.generate_benchmark_report(None)
    sway = html.split('id="dof-sway"')[1].split('id="dof-yaw"')[0]
    assert ">FAIL</div>" in sway
    assert '#27ae60;">PASS' not in sway
    executive = html.split('id="exec"')[1].split('id="vessel"')[0]
    assert "PASS" not in executive


# --------------------------------------------------------------------------- roll damping chart


def test_roll_damping_deviation_chart_missing_value_is_not_green():
    from digitalmodel.hydrodynamics import roll_damping_report as rr

    svg = rr.deviation_chart([("missing", NAN, "green"), ("b", -40.0, "red")], "t", 10, 25)
    missing = svg.split(">missing<")[1].split('text-anchor="end">b<')[0]
    assert "not evaluated" in missing
    assert "sv-good" not in missing and "Green" not in missing
    assert "nan" not in missing


# --------------------------------------------------------------------------- ANSYS


def test_ansys_results_utilisation_just_over_limit_shows_more_digits():
    from digitalmodel.ansys.report_generator import ReportGenerator, ResultEntry

    text = ReportGenerator().generate_results_summary(
        [ResultEntry(result_type="Stress", max_value=138.0552, allowable=138.0,
                     utilization=1.0004, status="FAIL")]
    )
    assert "100.04%" in text
    assert "100.0%" not in text


def test_ansys_results_missing_utilisation_is_not_shown_as_pass():
    from digitalmodel.ansys.report_generator import ReportGenerator, ResultEntry

    text = ReportGenerator().generate_results_summary(
        [ResultEntry(result_type="Stress", max_value=NAN, allowable=138.0, utilization=NAN)]
    )
    row = text.strip().splitlines()[-1]
    assert "PASS" not in row
    assert "nan" not in row and "N/A" not in row
    assert "not evaluated" in row


def test_ansys_mesh_missing_metric_reads_not_evaluated():
    from digitalmodel.ansys.report_generator import ReportGenerator, MeshMetrics

    text = ReportGenerator().generate_mesh_summary(MeshMetrics(max_aspect_ratio=NAN))
    row = next(line for line in text.splitlines() if "Max aspect ratio" in line)
    assert "nan" not in row
    assert "NOT EVALUATED" in row and "FAIL" not in row


def test_ansys_batch_csv_missing_result_is_not_an_empty_cell():
    from digitalmodel.ansys.batch_runner import BatchResultEntry, BatchResults, BatchRunner, RunStatus

    results = BatchResults(project_name="p", entries=[
        BatchResultEntry(load_case_name="lc1", status=RunStatus.FAILED,
                         error_message="No output found"),
    ])
    rows = list(csv.reader(BatchRunner().generate_summary_report(results).splitlines()))
    assert rows[1][2] == "not evaluated" and rows[1][3] == "not evaluated"


# --------------------------------------------------------------------------- diffraction


def test_geometry_quality_export_shows_blocking_normals_failure_as_fail(tmp_path):
    from digitalmodel.hydrodynamics.diffraction.geometry_quality import (
        GeometryQualityChecker,
        GeometryQualityReport,
    )

    report = GeometryQualityReport(geometry_file="g.gdf", check_date="2026-12-20",
                                   normals_consistent=False, overall_status="FAIL")
    out = tmp_path / "q.json"
    GeometryQualityChecker().export_report(report, out)
    data = json.loads(out.read_text(encoding="utf-8"))
    assert data["quality_checks"]["normals"]["status"] == "FAIL"


def test_diffraction_validation_sanity_missing_verdict_reads_not_evaluated():
    from digitalmodel.hydrodynamics.diffraction.report_generator import (
        _build_validation_sanity_html,
    )

    html = _build_validation_sanity_html({})
    assert "NOT EVALUATED" in html
    assert "UNKNOWN" not in html


def _wamit_case(deviation, status):
    from digitalmodel.hydrodynamics.diffraction.wamit_l00_validation import (
        CaseValidation,
        DofComparison,
    )

    return CaseValidation("c1", status, [
        DofComparison("added_mass", "heave", status, deviation_pct=deviation,
                      tolerance_pct=5.0, n_points=10),
    ])


def test_wamit_report_missing_deviation_reads_not_evaluated():
    from digitalmodel.hydrodynamics.diffraction.wamit_l00_validation import (
        render_html,
        render_markdown,
    )

    case = _wamit_case(None, "NOT_ESTABLISHED")
    row = render_markdown([case]).split("| added_mass | heave |")[1].splitlines()[0]
    assert "not evaluated" in row and "| - |" not in row
    assert "<td>-</td>" not in render_html([case])


def test_wamit_report_deviation_just_over_tolerance_shows_more_digits():
    from digitalmodel.hydrodynamics.diffraction.wamit_l00_validation import render_markdown

    row = render_markdown([_wamit_case(5.004, "FAIL")]).split("| added_mass | heave |")[1]
    assert "5.004" in row.splitlines()[0]


def _diffraction_data(**values):
    from digitalmodel.hydrodynamics.diffraction.report_data_models import DiffractionReportData

    return DiffractionReportData(vessel_name="v", **values)


def test_diffraction_summary_missing_gm_is_not_ok_green():
    from digitalmodel.hydrodynamics.diffraction.report_builders_header import (
        _build_executive_summary_html,
    )

    html = _build_executive_summary_html(_diffraction_data(gm_transverse=NAN))
    row = html.split("GM_T (transverse)")[1].split("</tr>")[0]
    assert "OK" not in row and "#27ae60" not in row and "nan" not in row
    assert "NOT EVALUATED" in row


def test_diffraction_summary_missing_roll_damping_is_not_ok_green():
    from digitalmodel.hydrodynamics.diffraction.report_builders_header import (
        _build_executive_summary_html,
    )
    from digitalmodel.hydrodynamics.diffraction.report_data_models import RollDampingData

    damping = RollDampingData(frequencies_rad_s=[0.5], periods_s=[12.6],
                              roll_damping_percent_critical=[1.0], B_44=[1.0], A_44=[1.0],
                              C_44=1.0, I_44=1.0, zeta_at_peak=NAN)
    html = _build_executive_summary_html(_diffraction_data(roll_damping=damping))
    row = html.split("Roll Damping at Resonance")[1].split("</tr>")[0]
    assert "OK" not in row and "#27ae60" not in row
    assert "NOT EVALUATED" in row


def test_diffraction_summary_missing_peak_response_is_not_zero():
    from digitalmodel.hydrodynamics.diffraction.report_builders_header import (
        _build_executive_summary_html,
    )

    html = _build_executive_summary_html(
        _diffraction_data(peak_responses={"heave": {"unit": "m/m"}}))
    row = html.split("<td>Heave</td>")[1].split("</tr>")[0]
    assert ">0<" not in row and "0.00" not in row
    assert row.count("not evaluated") == 3


def test_diffraction_stability_missing_gm_is_not_ok_green():
    from digitalmodel.hydrodynamics.diffraction.report_builders_hydrostatics import (
        _build_stability_html,
    )
    from digitalmodel.hydrodynamics.diffraction.report_data_models import HydrostaticData

    hs = HydrostaticData(volume=1.0, mass=1.0, centre_of_buoyancy=[0, 0, -1],
                         centre_of_mass=[0, 0, 0], waterplane_area=1.0,
                         restoring_matrix=[[0.0] * 6 for _ in range(6)])
    html = _build_stability_html(_diffraction_data(hydrostatics=hs, gm_transverse=NAN))
    row = html.split("GM_T (transverse metacentric height)")[1].split("</tr>")[0]
    assert "OK" not in row and "#27ae60" not in row and "nan" not in row
    assert "NOT EVALUATED" in row


# --------------------------------------------------------------------------- infrastructure


def test_benchmark_basic_report_missing_metric_and_verdict_are_not_zero_or_fail(tmp_path):
    from digitalmodel.infrastructure.base_solvers.benchmarks.report_generator import (
        BenchmarkReportGenerator,
    )

    path = BenchmarkReportGenerator(results_dir=tmp_path)._generate_basic_html_report(
        {"summary": {"total": 1}, "results": [{"name": "t1", "category": "c"}]}, "r")
    html = path.read_text(encoding="utf-8")
    row = html.split("<td>t1</td>")[1].split("</tr>")[0]
    assert "0.00" not in row and "Fail" not in row and "Pass" not in row
    assert row.count("not evaluated") == 3
    assert "Pass Rate: 0.0%" not in html


# --------------------------------------------------------------------------- solvers


def test_solver_benchmark_missing_time_reads_not_evaluated():
    from digitalmodel.solvers.benchmark import report

    assert report._seconds(None) == "not evaluated"
    assert report._seconds(NAN) == "not evaluated"


def _openfoam_history(validation):
    channel = {"values": [0.0, 1.0, 0.5], "units": "m"}
    return {
        "case_id": "case_00",
        "time": [0.0, 1.0, 2.0],
        "channels": {name: dict(channel) for name in (
            "free_surface_elevation", "wall_pressure", "liquid_mass", "com_x", "com_y",
            "com_z", "inlet_flow_rate", "outlet_flow_rate", "roll_angle")},
        "validation": validation,
        "metadata": {"solver": "gravity_conduit_surrogate"},
    }


def test_openfoam_case_report_missing_validation_is_not_pass():
    from digitalmodel.solvers.openfoam.report import render_case_report

    html = render_case_report(_openfoam_history({}))
    assert "PASS - valid" not in html
    assert "NOT EVALUATED" in html
    assert ">nan<" not in html


def test_openfoam_aggregate_missing_period_and_verdict_are_not_zero_or_na():
    from digitalmodel.solvers.openfoam.report import render_aggregate_report

    manifest = {"study_name": "s", "schema_version": "1", "cases": [
        {"case_id": "case_00", "fill_fraction": 0.5, "period_ratio": 1.0},
    ]}
    html = render_aggregate_report(manifest)
    row = html.split('<td class="k">case_00</td>')[-1].split("</tr>")[0]
    assert "<td>0</td>" not in row and "n/a" not in row
    assert row.count("not evaluated") == 3


def test_openfoam_aggregate_unevaluated_case_is_not_counted_as_passed():
    from digitalmodel.solvers.openfoam.report import render_aggregate_report

    full = {"mass_balance_ok": True, "dry_out": False, "overflow": False, "impact": False,
            "mass_balance_residual": 0.0}
    manifest = {"study_name": "s", "cases": [
        {"case_id": "a", "fill_fraction": 0.5, "period_ratio": 1.0},
        {"case_id": "b", "fill_fraction": 0.5, "period_ratio": 1.2},
    ]}
    histories = {"a": _openfoam_history(full), "b": _openfoam_history({"dry_out": False})}
    html = render_aggregate_report(manifest, histories)
    assert "All cases passed validation." not in html
    assert "1 not evaluated" in html


# --------------------------------------------------------------------------- OrcaFlex pre-processing


def test_sling_achieved_safety_factor_below_requirement_does_not_read_as_requirement():
    from digitalmodel.orcaflex.installation_analysis import SlingConfig

    config = SlingConfig(num_slings=1, sling_angle_deg=60.0, sling_mbl_kN=2000.0,
                         safety_factor=4.0, tilt_factor=1.0)
    hook = 2000.0 * math.sin(math.radians(60.0)) / (4.0 * 0.999)
    result = config.calculate_sling_tension(hook)
    assert result["pass"] is False
    assert result["achieved_safety_factor"] != 4.0
    assert result["achieved_safety_factor"] < 4.0


def test_pipelay_strain_utilisation_just_over_limit_does_not_read_as_limit():
    from digitalmodel.orcaflex.pipelay_analysis import SLayConfig

    config = SLayConfig()
    od = config.pipe.outer_diameter
    config = SLayConfig(stinger_radius=od / (2.0 * 0.002 * 1.0004))
    shown = config.calculate_overbend_stress()["overbend_strain_utilisation"]
    assert shown > 1.0


def test_orcaflex_qa_summary_without_verdicts_is_not_pass(tmp_path, monkeypatch):
    from digitalmodel.orcaflex.reporting.sections import qa_summary

    (tmp_path / "a_qa_results.json").write_text(
        json.dumps({"example_id": "a", "checks": []}), encoding="utf-8")
    (tmp_path / "b_qa_results.json").write_text(
        json.dumps({"example_id": "b", "checks": [{"name": "x", "passed": None}]}),
        encoding="utf-8")
    monkeypatch.setattr(qa_summary, "_QA_DIR", tmp_path)
    html = qa_summary.build_qa_summary(None, None)
    assert ">PASS<" not in html
    assert html.count("NOT EVALUATED") == 2


# --------------------------------------------------------------------------- OrcaFlex input validation reporters


def _validation_results():
    from digitalmodel.solvers.orcaflex.modular_input_validation.models import (
        ValidationResult,
        ValidationStatus,
    )

    return [ValidationResult(file_path=Path("a.yml"), overall_status=ValidationStatus.INCOMPLETE)]


def test_input_validation_html_counts_unevaluated_results_and_levels(tmp_path):
    from digitalmodel.solvers.orcaflex.modular_input_validation.reporters import HTMLReporter

    reporter = HTMLReporter(tmp_path / "r.html")
    summary = reporter._generate_summary_html(_validation_results())
    assert "Not evaluated" in summary.split("Total Issues")[0]
    table = reporter._generate_results_table(_validation_results())
    assert "N/A" not in table and "not evaluated" in table


def test_input_validation_markdown_counts_unevaluated_results(tmp_path):
    from digitalmodel.solvers.orcaflex.modular_input_validation.reporters import MarkdownReporter

    summary = MarkdownReporter(tmp_path / "r.md")._generate_summary(_validation_results())
    assert "| Not evaluated | 1 |" in summary


def test_input_validation_csv_unrun_levels_are_not_ok_zero_or_na(tmp_path):
    from digitalmodel.solvers.orcaflex.modular_input_validation.reporters import CSVReporter

    out = tmp_path / "r.csv"
    CSVReporter(out).report(_validation_results())
    with out.open(encoding="utf-8", newline="") as handle:
        rows = list(csv.reader(handle))
    row = dict(zip(rows[0], rows[1]))
    assert row["Comments"] != "OK"
    assert row["Level 3 Status"] == "not evaluated"
    assert row["Critical Issues"] == "not evaluated"
    assert row["YAML Valid"] == "not evaluated"


# --------------------------------------------------------------------------- OrcaFlex analysis report


def _orcaflex_report(checks):
    from digitalmodel.solvers.orcaflex.reporting.models import OrcaFlexAnalysisReport
    from digitalmodel.solvers.orcaflex.reporting.models.design_checks import (
        DesignCheckData,
        UtilizationData,
    )

    return OrcaFlexAnalysisReport(
        project_name="p", structure_id="s", structure_type="riser",
        design_checks=DesignCheckData(code="API RP 2RD",
                                      checks=[UtilizationData(**c) for c in checks]),
    )


def test_orcaflex_design_check_table_uc_just_over_limit_shows_more_digits():
    from digitalmodel.solvers.orcaflex.reporting.section_builders.design_checks import (
        _build_design_checks_html,
    )

    html = _build_design_checks_html(_orcaflex_report([
        {"name": "Stress", "value": 100.04, "allowable": 100.0, "uc": 1.0004,
         "load_case": "LC1"},
    ]), include_plotlyjs=False)
    table = html.split("<tbody>")[1].split("</tbody>")[0]
    assert "1.0004" in table and "100.04" in table
    assert "<td>1.000</td>" not in table


def test_orcaflex_design_check_missing_uc_is_grey_not_green():
    from digitalmodel.solvers.orcaflex.reporting.section_builders.executive_summary import (
        _build_executive_summary_html,
    )

    html = _build_executive_summary_html(_orcaflex_report([
        {"name": "Missing", "uc": NAN, "load_case": "LC0"},
        {"name": "Stress", "uc": 0.5, "load_case": "LC1"},
    ]), include_plotlyjs=False)
    assert '"#27ae60","#27ae60"' not in html.replace(" ", "")
    headline = html.split("Max Utilization")[1].split("UC Summary Chart")[0]
    assert "nan" not in headline
    assert "0.500" in headline and "LC1" in headline


def test_orcaflex_design_check_heatmap_missing_cell_is_labelled():
    from digitalmodel.solvers.orcaflex.reporting.section_builders.design_checks import (
        _build_design_checks_html,
    )

    html = _build_design_checks_html(_orcaflex_report([
        {"name": "Stress", "uc": 1.004, "location_arc_m": 0.0, "load_case": "LC1"},
        {"name": "Stress", "uc": 0.5, "location_arc_m": 10.0, "load_case": "LC1"},
        {"name": "Tension", "uc": 0.4, "location_arc_m": 0.0, "load_case": "LC1"},
    ]), include_plotlyjs=False)
    assert html.count("not evaluated") >= 2  # heatmap text and annotation
    assert "1.004" in html


def test_orcaflex_mesh_ratio_below_limit_does_not_read_as_limit():
    from digitalmodel.solvers.orcaflex.reporting.models.mesh import MeshData, MeshQualityData
    from digitalmodel.solvers.orcaflex.reporting.models import OrcaFlexAnalysisReport
    from digitalmodel.solvers.orcaflex.reporting.section_builders.mesh import _build_mesh_html

    report = OrcaFlexAnalysisReport(
        project_name="p", structure_id="s", structure_type="riser",
        mesh=MeshData(total_segment_count=3, quality=MeshQualityData(
            max_adjacent_ratio=2.996, worst_ratio_arc_length_m=5.0, verdict="PASS")),
    )
    html = _build_mesh_html(report, include_plotlyjs=False)
    assert "2.996" in html and "<td>3.00</td>" not in html


def test_operability_critical_heading_utilisation_just_over_limit_shows_more_digits(tmp_path):
    import pandas as pd

    from digitalmodel.solvers.orcaflex.operability_analysis import OperabilityAnalyzer

    envelope = tmp_path / "envelope.html"
    envelope.write_text("<div></div>", encoding="utf-8")
    critical = pd.DataFrame({"heading": [0.0], "max_tension": [1000.4],
                             "utilization_ratio": [1.0004], "status": ["FAIL"]})
    html = OperabilityAnalyzer(tmp_path)._build_html_report(
        envelope, critical, None, 2000.0, 2.0, 1.5, None)
    row = html.split("<td>0°</td>")[1].split("</tr>")[0]
    assert "1.0004" in row and "1.000<" not in row


def test_diffraction_coupling_missing_ratio_is_not_green():
    from digitalmodel.hydrodynamics.diffraction.report_builders_hydrostatics import (
        _build_coupling_assessment_html,
    )

    html = _build_coupling_assessment_html(
        _diffraction_data(coupling_significance={"A_15": NAN}))
    row = html.split("<td>A_15</td>")[1].split("</tr>")[0]
    assert "#27ae60" not in row and "nan" not in row
    assert "not evaluated" in row


def test_benchmark_plotly_figures_show_missing_verdict_in_grey_not_red():
    from digitalmodel.infrastructure.base_solvers.benchmarks.report_generator import (
        BenchmarkReportGenerator,
    )

    data = {"summary": {"total": 2, "passed": 1, "failed": 0},
            "results": [{"name": "a", "passed": True, "metrics": {"execution_time_ms": 1.0}},
                        {"name": "b", "metrics": {}}]}
    generator = BenchmarkReportGenerator.__new__(BenchmarkReportGenerator)
    bars = generator._create_execution_time_figure(data).data[0]
    assert list(bars.marker.color) == ["green", "grey"]
    assert list(bars.y) == [1.0, None]
    pie = generator._create_pass_fail_figure(data).data[0]
    assert dict(zip(pie.labels, pie.values))["Not evaluated"] == 1


def test_solver_benchmark_fingerprint_table_missing_value_reads_not_evaluated():
    from digitalmodel.solvers.benchmark import report

    row_a = {"machine": "m1", "comparable": True, "entry": {"fingerprint": {"drag": 1.0}}}
    row_b = {"machine": "m2", "comparable": True, "entry": {"fingerprint": {}}}
    case = {"machines": ["m1", "m2"], "variant_label": "mesh", "variants": [{
        "variant": None, "rows": [row_a, row_b],
        "agreement": {"status": report.NOT_COMPARED, "key_status": {}},
    }]}
    html = report._fingerprint_table(case)
    assert ">–<" not in html
    assert "not evaluated" in html


def test_openfoam_heatmap_missing_cell_reads_not_evaluated():
    from digitalmodel.solvers.openfoam.report import _heatmap_svg

    svg = _heatmap_svg(["fill 0.5"], ["1", "1.2"], [[1.0, None]], "t", "x", "y")
    assert ">n/a<" not in svg
    assert ">not evaluated<" in svg


def test_operability_ratio_formatter_is_bound_before_the_script_entry_point():
    # Review note on #5445: running the module as a script calls the report
    # before a helper defined after the __main__ block would exist.
    source = (Path(__file__).resolve().parents[3]
              / "src/digitalmodel/solvers/orcaflex/operability_analysis.py").read_text(encoding="utf-8")
    assert source.index("def _ratio_text(") < source.index('if __name__ == "__main__":')
