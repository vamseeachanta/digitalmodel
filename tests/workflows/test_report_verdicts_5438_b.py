"""Report verdict display probes for area B (#5438, PRO-112).

Each test feeds a failing, missing, not-evaluated or just-over-the-limit result
through a writer's real code path and checks what the reader sees.
"""

from __future__ import annotations

import math
import re

import pytest


def _text(html: str) -> str:
    return re.sub(r"\s+", " ", re.sub(r"<[^>]+>", " ", html))


# --- floating_wind/report.py ---------------------------------------------------


@pytest.fixture
def fw_variant():
    from digitalmodel.floating_wind.floaters import IEA_15MW_RNA
    from digitalmodel.floating_wind.screening import (
        LoadCase,
        ScreeningCriteria,
        screen_concept,
    )
    from digitalmodel.orcaflex.batch_parametric import ParameterSweep

    base = dict(
        n_columns=3,
        column_diameter=12.5,
        column_radius=51.75,
        draft=20.0,
        pontoon_height=7.0,
        pontoon_volume=10000.0,
        steel_mass_t=4000.0,
    )
    res = screen_concept(
        "semi",
        base,
        sweeps=[ParameterSweep(name="column_diameter", values=[12.5])],
        topside=IEA_15MW_RNA,
        load_cases=[LoadCase(name="op", hs_m=2.5, tp_s=8.0, steady_load_kN=2400.0)],
        criteria=ScreeningCriteria(mooring_stiffness_kN_per_m=400.0, max_offset_m=30.0),
    )
    return res.variants[0]


def test_floating_wind_value_just_over_limit_shows_extra_digit(fw_variant):
    from digitalmodel.floating_wind.report import concept_data_sheet
    from digitalmodel.floating_wind.screening import CheckResult

    chk = CheckResult(name="over", value=1.004, limit=1.0, passed=False, margin=-0.004, basis="b")
    v = fw_variant.model_copy(
        update=dict(checks=[chk], passed=False, governing_check="over", governing_margin=-0.004)
    )
    text = _text("".join(concept_data_sheet(v)))
    assert "over ★ 1.004 1 -0.004 FAIL" in text


def test_floating_wind_missing_value_reads_not_evaluated(fw_variant):
    from digitalmodel.floating_wind.report import concept_data_sheet
    from digitalmodel.floating_wind.screening import CheckResult

    nan = float("nan")
    chk = CheckResult(name="missing", value=nan, limit=1.0, passed=False, margin=nan, basis="b")
    v = fw_variant.model_copy(
        update=dict(checks=[chk], passed=False, governing_check="missing", governing_margin=nan)
    )
    text = _text("".join(concept_data_sheet(v)))
    assert "missing ★ not evaluated 1 not evaluated FAIL" in text
    assert "(margin not evaluated)" in text


def test_floating_wind_infeasible_variant_checks_not_shown_as_pass(fw_variant):
    from digitalmodel.floating_wind.report import concept_data_sheet

    v = fw_variant.model_copy(update=dict(feasible=False, passed=False))
    blob = "".join(concept_data_sheet(v))
    verdict = blob[blob.find('id="verdict"') :]
    verdict = verdict[: verdict.find('id="', 10)]
    assert ">PASS<" not in verdict
    assert "#27ae60" not in verdict
    assert "NOT EVALUATED" in verdict


# --- floating_wind/solver_chain.py ---------------------------------------------


def test_floating_wind_chain_report_value_just_over_limit(tmp_path):
    import dataclasses
    from pathlib import Path

    import yaml

    from digitalmodel.floating_wind.screening import CheckResult
    from digitalmodel.floating_wind.solver_chain import (
        ChainInput,
        build_chain_report,
        prepare_chain,
    )
    from digitalmodel.reporting import DocumentMeta

    example = Path(__file__).parents[2] / "examples/workflows/floating-wind-chain/input.yml"
    inputs = yaml.safe_load(example.read_text(encoding="utf-8"))
    bundle = prepare_chain(ChainInput.model_validate(inputs), tmp_path)
    over = CheckResult(name="motion", value=1.004, limit=1.0, passed=False, margin=-0.004, basis="b")
    missing = CheckResult(
        name="mooring", value=math.nan, limit=1.0, passed=False, margin=math.nan, basis="b"
    )
    variant = bundle.variant.model_copy(
        update=dict(checks=[over, missing], passed=False, governing_check="mooring",
                    governing_margin=math.nan)
    )
    bundle = dataclasses.replace(bundle, variant=variant)
    doc = DocumentMeta(
        number="R0000-RPT-001-00", revision="00", title="t", project="p", client="c"
    )
    spec = build_chain_report(bundle, document=doc)
    results = next(s for s in spec.sections if s.key == "results")
    rows = {r[0]: r for r in results.blocks[-1].rows}
    assert rows["motion"][1:4] == ["1.004", "1", "-0.004"]
    assert rows["mooring"][1] == "not evaluated"
    assert rows["mooring"][3] == "not evaluated"
    summary = spec.sections[0].blocks[0].markdown
    assert "nan" not in summary
    assert "margin not evaluated" in summary


# --- asset_integrity/assessment/ffs_report.py ----------------------------------


def _ffs_html(decision):
    import pandas as pd

    from digitalmodel.asset_integrity.assessment.ffs_report import FFSReport

    grid = pd.DataFrame([[0.49996, 0.52], [0.53, 0.54]])
    return _text(FFSReport.generate_html(grid, decision, "C1", 10.75, 0.6, 0.5, "B31.8", 1000.0))


def test_ffs_rsf_just_below_rsfa_shows_extra_digit():
    text = _ffs_html(dict(verdict="REPAIR", rsf=0.89996, rsf_a=0.9,
                          level1_verdict="FAIL", level2_verdict="FAIL"))
    assert "Remaining Strength Factor (RSF) 0.89996 FAIL" in text
    assert "0.9000" not in text


def test_ffs_level1_wall_just_below_tmin_shows_extra_digit():
    text = _ffs_html(dict(verdict="REPAIR", rsf=0.8, rsf_a=0.9,
                          level1_verdict="FAIL", level2_verdict="FAIL"))
    assert "Minimum Measured Thickness (t_mm) 0.49996 —" in text
    assert "-0.0000 " not in text
    assert "-0.00004 FAIL" in text


def test_ffs_missing_verdict_and_rsf_read_not_evaluated():
    text = _ffs_html(dict(verdict=None, rsf=None, rsf_a=0.9, level2_verdict=None))
    assert "UNKNOWN" not in text and "N/A" not in text and "None" not in text
    assert "Assessment Verdict NOT EVALUATED" in text
    assert "Remaining Strength Factor (RSF) Not evaluated" in text
    assert "Level 2 Verdict Not evaluated" in text


# --- asset_integrity/assessment/screening_report.py ----------------------------


def test_screening_report_nan_metric_and_missing_verdict_read_not_evaluated():
    from digitalmodel.asset_integrity.assessment.screening_report import (
        generate_screening_html,
    )

    out = _text(generate_screening_html(
        "C1", "Dent screen", {"governing_criterion": "strain"},
        {"Metrics": {"strain (-)": math.nan, "ratio (-)": 1.004}}, ["l"],
    ))
    assert "nan" not in out
    assert "Screening verdict: not evaluated" in out
    assert "strain (-) not evaluated" in out
    assert "ratio (-) 1.004" in out


# --- asset_integrity/pipeline_defect_screen.py ---------------------------------


def _pipeline_rows(margin):
    app = {"ok": True, "flags": [], "notes": []}
    return [
        dict(method="B31G", capacity_pressure_psi=1500.0, allowable_pressure_psi=999.6,
             allowable_axial_stress_psi=None, demand_psi=1000.0, margin=margin,
             applicability=dict(app)),
        dict(method="Circumferential", capacity_pressure_psi=None, allowable_pressure_psi=None,
             allowable_axial_stress_psi=20000.0, demand_psi=10000.0, margin=2.0,
             applicability=dict(app)),
    ]


def test_pipeline_defect_ratio_just_below_one_shows_extra_digit():
    from digitalmodel.asset_integrity.applicability import Applicability
    from digitalmodel.asset_integrity.pipeline_defect_screen import _comparison, _decision

    rows = _pipeline_rows(0.9996)
    _, decision = _decision(rows, Applicability(ok=True, flags=[], notes=[]))
    assert decision["verdict"] == "DERATE"
    assert "allowable/demand=0.9996" in decision["governing_criterion"]
    assert "allowable/demand=1.000" not in decision["governing_criterion"]
    table = _text(_comparison(rows))
    assert "0.9996" in table and "1.000 " not in table


# --- data_systems/data_scraping/validators/data_validator.py -------------------


def test_data_validator_failed_validation_gauge_not_green(tmp_path):
    import pandas as pd

    from digitalmodel.data_systems.data_scraping.validators.data_validator import (
        DataValidator,
    )

    validator = DataValidator()
    df = pd.DataFrame({"vessel_name": ["a", "b"], "length_m": [100.0, 120.0]})
    results = validator.validate_dataframe(df, required_fields=["vessel_name", "beam_m"])
    assert results["valid"] is False and results["quality_score"] >= 80
    out = tmp_path / "report.html"
    validator.generate_interactive_report(results, out)
    page = out.read_text(encoding="utf-8")
    assert '"bar":{"color":"green"}' not in page
    assert '"bar":{"color":"red"}' in page
    assert "✗ FAIL" in validator.generate_report(results)


# --- installation/installation_pamphlet/render.py ------------------------------


def _pamphlet_html(pct):
    from digitalmodel.installation.installation_pamphlet import calculations as pamphlet
    from digitalmodel.installation.installation_pamphlet import render

    info = {"name": "synthetic", "type": "synthetic", "dp_class": "2",
            "crane_radii_m": [10.0, 40.0], "crane_caps_te": [100.0, 50.0],
            "max_hook_te": 100.0, "deck_area_m2": 100.0, "deck_strength_t_per_m2": 5.0}
    result = pamphlet.assemble_result(
        info, [], 40.0, 1.3, "barge", pamphlet.DEFAULT_OPERATIONS,
        pamphlet.DEFAULT_TP_GRID_S, [0.5, 1.0, 1.5], [])
    lift = {"item": "A", "mass_air_te": 10.0, "daf": 1.3, "hook_load_te": 13.0,
            "swl_at_radius_te": 100.0, "utilization_pct": pct, "daf_basis": "given"}
    return _text(render.render_pamphlet_html(dict(result, lifts=[lift]), "LBL"))


def test_pamphlet_crane_use_just_over_swl_shows_extra_digit():
    text = _pamphlet_html(100.04)
    assert "100.04% FAIL" in text
    assert "100.0% FAIL" not in text
    assert "at 100.04% of SWL" in text and "at 100% of SWL" not in text


def test_pamphlet_missing_crane_use_reads_not_evaluated():
    text = _pamphlet_html(None)
    assert "not evaluated NOT EVALUATED" in text
    assert "Lift capacity is not evaluated" in text


def test_pamphlet_self_check_console_missing_reads_not_evaluated(capsys):
    from digitalmodel.installation.installation_pamphlet.workflow import _print_self_check

    summary = {"vessel": "V", "rao_basis": "barge", "rao_provenance": "p", "pamphlet_html": "x"}
    result = {
        "lifts": [{"item": "A", "mass_air_te": 10.0, "hook_load_te": 13.0,
                   "utilization_pct": None, "defensible": None}],
        "envelopes": {"transit": {"alpha": 1.0, "hs_by_tp": {}}},
    }
    _print_self_check(summary, result)
    out = capsys.readouterr().out
    assert "None" not in out
    assert "util=not evaluated" in out and "ok=not evaluated" in out
    assert "Hs@Tp6=not evaluated" in out


def test_pamphlet_missing_swl_reads_not_evaluated():
    from digitalmodel.installation.installation_pamphlet import calculations as pamphlet
    from digitalmodel.installation.installation_pamphlet import render

    info = {"name": "synthetic", "type": "synthetic", "dp_class": "2",
            "crane_radii_m": [10.0, 40.0], "crane_caps_te": [100.0, 50.0],
            "max_hook_te": 100.0, "deck_area_m2": 100.0, "deck_strength_t_per_m2": 5.0}
    result = pamphlet.assemble_result(
        info, [], 40.0, 1.3, "barge", pamphlet.DEFAULT_OPERATIONS,
        pamphlet.DEFAULT_TP_GRID_S, [0.5, 1.0, 1.5], [])
    lift = {"item": "A", "mass_air_te": 10.0, "daf": 1.3, "hook_load_te": 13.0,
            "swl_at_radius_te": None, "utilization_pct": None, "daf_basis": "given"}
    text = _text(render.render_pamphlet_html(dict(result, lifts=[lift]), "LBL"))
    assert "13.0 not evaluated" in text


# --- marine_ops/artificial_lift/dynacard/report_sections.py --------------------


def test_dynacard_unknown_classification_not_reported_as_pass():
    from digitalmodel.marine_ops.artificial_lift.dynacard.report_sections import (
        _classification_verdict,
    )

    for classification in ("NOT_A_CLASS", None):
        verdict = _classification_verdict(classification)
        assert verdict["screening_status"] == "not evaluated"


def test_dynacard_missing_kpi_reads_not_evaluated():
    from digitalmodel.marine_ops.artificial_lift.dynacard.models import AnalysisResults
    from digitalmodel.marine_ops.artificial_lift.dynacard.report_sections import (
        build_diagnostic_report_html,
    )

    html = build_diagnostic_report_html(
        cfg={},
        results=AnalysisResults(diagnostic_message="m", pump_fillage=math.nan,
                                inferred_production=math.nan),
        svg="",
        verdict={"classification": "NORMAL", "severity": "normal", "screening_status": "pass"},
        alarm_block={"note": "n", "setpoints": {"high_load_shutdown_lbs": None}, "alarms": []},
    )
    assert "<dt>Pump fillage</dt><dd>not evaluated</dd>" in html
    assert "<dt>Production</dt><dd>not evaluated bbl/day</dd>" in html
    assert "<td>high_load_shutdown_lbs</td><td>not evaluated</td>" in html


# --- marine_ops/fowt_quasi_static/report.py ------------------------------------


def test_fowt_governing_utilisation_just_over_limit_shows_extra_digit():
    from digitalmodel.marine_ops.fowt_quasi_static.report import _findings

    solution = {"length_change": 1.0, "governing": {"tension": 1e6, "utilisation": 0.9}}
    case = {"heading": 0.0, "sea": "extreme", "state": "intact", "design": [10.0, 0.0],
            "governing": {"line": 1, "utilisation": 1.00004}, "solution": solution}
    damaged = dict(case, state="damaged", removed_line=2, design=[30.0, 0.0],
                   governing={"line": 3, "utilisation": 1.00003})
    results = {"symmetry_ratio": 0.01, "cases": [case, damaged]}
    text = _text(_findings(results, case, damaged))
    assert "0° extreme intact 1.00004 1 1 0.9" in text
    assert "governs at utilisation 1.00004 against the limit 1.0" in text
    assert "governs at utilisation 1.00003 against the limit 1.0" in text


# --- marine_ops/marine_analysis/profiling/optimization_report.py ---------------


@pytest.mark.slow
def test_profiling_ratio_just_over_target_shows_extra_digit(tmp_path):
    import json

    from digitalmodel.marine_ops.marine_analysis.profiling.optimization_report import (
        OptimizationReportGenerator,
    )

    metrics = tmp_path / "m.json"
    metrics.write_text(json.dumps({
        "metrics": [{"module_name": "catenary", "test_name": "t", "target_time_ms": 10.0,
                     "execution_time_ms": 10.04, "meets_target": False,
                     "memory_usage_mb": 1.0}],
        "summary": {}, "timestamp": "2026-01-01",
    }), encoding="utf-8")
    table = OptimizationReportGenerator(str(metrics), str(tmp_path / "r.md"))._performance_overview()
    assert "| [FAIL] FAIL | 1.004x |" in table


# --- marine_ops/marine_analysis/rao_quality_report.py --------------------------


def test_rao_quality_no_checks_pass_rate_not_zero(tmp_path):
    from digitalmodel.marine_ops.marine_analysis.rao_quality_report import (
        RAOQualityReportGenerator,
    )
    from digitalmodel.marine_ops.marine_analysis.rao_validators import (
        DisplacementRAOQualityReport,
    )

    gen = RAOQualityReportGenerator(str(tmp_path))
    report = DisplacementRAOQualityReport()
    text = _text(gen._generate_html_content(report))
    assert "Pass Rate 0.0%" not in text and "UNKNOWN" not in text
    assert "Overall Status NOT EVALUATED" in text
    assert "Pass Rate not evaluated" in text
    csv_text = gen.export_csv_summary(report, "r").read_text(encoding="utf-8")
    assert "Pass Rate,not evaluated" in csv_text


def test_rao_quality_peak_just_outside_range_and_nan_values(tmp_path):
    from digitalmodel.marine_ops.marine_analysis.rao_quality_report import (
        RAOQualityReportGenerator,
    )
    from digitalmodel.marine_ops.marine_analysis.rao_validators import (
        DisplacementRAOQualityReport,
        PeakDetectionResult,
        PhaseCheckResult,
    )

    peak = PeakDetectionResult(dof="heave", heading=0.0, peak_period=12.004, peak_amplitude=1.2,
                               peak_frequency=0.5, is_within_expected_range=False,
                               expected_range=(5.0, 12.0), amplification_factor=2.0,
                               status="WARNING", message="m")
    phase = PhaseCheckResult(dof="surge", heading=0.0, period=30.0, actual_amplitude=math.nan,
                             actual_phase=math.nan, expected_amplitude=1.0, expected_phase=-90.0,
                             amplitude_error=math.nan, phase_error=math.nan, status="FAIL",
                             message="m")
    report = DisplacementRAOQualityReport(peak_checks=[peak], phase_checks=[phase],
                                          total_checks=2, warning_checks=1, failed_checks=1)
    gen = RAOQualityReportGenerator(str(tmp_path))
    raw = gen._generate_html_content(report)
    text = _text(raw)
    assert "12.004 1.2000 (5.0, 12.0) No" in text
    assert re.search(r">\s*nan", raw) is None
    assert "not evaluated not evaluated" in text
    csv_text = gen.export_csv_summary(report, "r").read_text(encoding="utf-8")
    assert "12.004" in csv_text and ",nan," not in csv_text


# --- marine_ops/marine_analysis/validation/validate_phase2.py ------------------


def test_phase2_dashboard_missing_statistics_not_shown_as_zero_or_pass(tmp_path):
    from digitalmodel.marine_ops.marine_analysis.validation.validate_phase2 import (
        Phase2Validator,
    )

    validator = Phase2Validator(output_dir=str(tmp_path))
    validator.ocimf_results = {"passed": True, "statistics": {"max_error": math.nan}}
    validator.hydro_results = {}
    page = validator.generate_html_dashboard(None).read_text(encoding="utf-8")
    text = _text(page)
    assert "0.0000%" not in text and "0.000%" not in text
    assert "✅ Pass" not in text and "PASSED" not in text
    assert "Mean Error not evaluated ±1% not evaluated" in text
    assert "Added Mass not evaluated not evaluated not evaluated not evaluated" in text


def test_phase2_dashboard_max_error_just_over_tolerance(tmp_path):
    from digitalmodel.marine_ops.marine_analysis.validation.validate_phase2 import (
        Phase2Validator,
    )

    validator = Phase2Validator(output_dir=str(tmp_path))
    stats = {"mean_error": 0.5, "max_error": 1.00004, "rmse": 0.6, "std_error": 0.1}
    validator.ocimf_results = {"passed": False, "statistics": stats}
    validator.hydro_results = {"passed": True, "statistics": {
        "added_mass": {"mean_error": 1.0, "max_error": 5.0, "rmse": 1.0},
        "damping": {"mean_error": 1.0, "max_error": 4.0, "rmse": 1.0}}}
    text = _text(validator.generate_html_dashboard(None).read_text(encoding="utf-8"))
    assert "Max Error 1.00004% ±1% ❌ Fail" in text
    # 5.0 % equals the 5 % tolerance, which the calculation passes (max > tol fails).
    assert "Added Mass 1.0000% 5.0000% 1.0000% ✅ Pass" in text


# --- mooring_analysis_workflow.py ----------------------------------------------


def test_mooring_report_utilisation_just_over_limit_and_missing():
    from pathlib import Path

    from digitalmodel.mooring_analysis_workflow import (
        assess_case,
        build_case_table,
        render_report,
    )

    root = Path(__file__).resolve().parents[2]
    cases = build_case_table(root)[:2]
    case = cases[0]
    tensions = {name: 10.0 for name in case["active_lines"]}
    tensions[case["active_lines"][0]] = 50.02  # 50.02/100/0.5 = 1.0004
    result = {"basis_sha256": case["basis_sha256"], "tensions_kn": tensions,
              "offset_xy_m": [3, 4], "solver_version": "v1", "source": "synthetic"}
    out = assess_case(case, result, capacities_kn={n: 100.0 for n in case["active_lines"]},
                      limit={"ratio": 0.5, "source": "test-only"})
    assert out["status"] == "FAIL"
    page = render_report(cases, {case["case_id"]: out}, revision="00", date="2026-10-20")
    text = _text(page)
    assert f"{case['case_id']} FAIL 0.5002 0.500 1.0004 5.0" in text
    missing_row = text[text.index(cases[1]["case_id"] + " NOT_EVALUATED"):]
    assert missing_row.split(" stored results absent")[0].endswith("not evaluated")
    assert "Not established Not established" not in text
    assert f"assessments.{case['case_id']}.utilisation</td><td>1.0004</td>" in page


# --- subsea/catenary_riser/report.py -------------------------------------------


def test_catenary_riser_report_values_just_over_limit_and_missing_life():
    from digitalmodel.subsea.catenary_riser.report import (
        CodeCheck,
        FatigueResult,
        RiserReportData,
        StrengthResult,
        render_html,
        render_markdown,
    )

    strength = StrengthResult("Top", 0.0, 1.0, 1.0, 1.0, 1.004)
    check = CodeCheck("combined", "std", "Top", 1.004)
    fatigue = FatigueResult("TDP", 10.0, 1 / 49.96, 25.0, design_fatigue_factor=2.0,
                            design_fatigue_factor_basis="test input")
    assert strength.status == check.status == fatigue.status == "FAIL"
    data = RiserReportData("p", "r", "SCR", 1000, strength_results=[strength],
                           fatigue_results=[fatigue], code_checks=[check])
    html_text = _text(render_html(data))
    md = render_markdown(data)
    for out in (html_text, re.sub(r"\s*\|\s*", " ", md)):
        assert "1.0 1.004 FAIL" in out  # strength row: von Mises, utilisation, status
        assert "Top 1.004 FAIL" in out  # code check row
        assert "49.96 25 2.00" in out  # fatigue life beside design life and DFF
    assert "Min fatigue life 49.96 yr" in html_text
    empty = RiserReportData("p", "r", "SCR", 1000, strength_results=[strength])
    assert "Min fatigue life not evaluated" in _text(render_html(empty))
    assert "**Min fatigue life:** not evaluated" in render_markdown(empty)


# --- subsea/mooring_analysis/designer.py (generate_design_summary) -------------


def _mooring_result(line, case, sf, required, util, passes):
    from digitalmodel.subsea.mooring_analysis.models import MooringDesignResult

    return MooringDesignResult(line_id=line, load_case=case, max_tension=1.0,
                               min_mbl_required=1.0, actual_mbl=1.0, safety_factor=sf,
                               utilization=util, passes=passes,
                               details={"strength_factor": required})


def test_mooring_design_summary_governing_line_is_the_failing_one():
    from digitalmodel.subsea.mooring_analysis.designer import MooringDesigner

    results = [
        # Damaged line: highest T/MBL but passes its lower requirement 1.25.
        _mooring_result("L1", "damaged", 1.30, 1.25, 1 / 1.30, True),
        # Intact line: lower T/MBL, just below its requirement 1.67.
        _mooring_result("L2", "intact", 1.6699, 1.67, 1 / 1.6699, False),
    ]
    summary = MooringDesigner.generate_design_summary(object.__new__(MooringDesigner), results)
    assert summary["overall_status"] == "FAIL"
    assert summary["critical_line"]["line_id"] == "L2"
    assert summary["critical_line"]["safety_factor"] == 1.6699
    assert summary["by_load_case"]["intact"]["min_sf"] == 1.6699


def test_mooring_design_summary_not_evaluated_line_is_not_hidden():
    from digitalmodel.subsea.mooring_analysis.designer import MooringDesigner

    results = [_mooring_result("L1", "intact", 0.0, 1.67, 1.0, False)]
    summary = MooringDesigner.generate_design_summary(object.__new__(MooringDesigner), results)
    assert summary["critical_line"]["safety_factor"] == "not evaluated"
    assert summary["critical_line"]["utilization"] == "not evaluated"
    assert summary["max_utilization"] == "not evaluated"
    assert summary["min_safety_factor"] == "not evaluated"


# --- workflows/automation/workflow_executor.py ---------------------------------


def test_workflow_executor_unrun_quality_gates_not_reported_as_passed(tmp_path, capsys):
    import yaml

    from digitalmodel.workflows.automation.workflow_executor import WorkflowExecutor

    config = {
        "version": "1.0.0",
        "global_config": {"checkpoint_dir": str(tmp_path / "c"),
                          "default_quality_gates": {"code_coverage": {"threshold": 80}}},
        "templates": {"t": {"name": "T", "description": "d", "phases": [
            {"id": "p1", "name": "P1", "dependencies": [], "parallel": False,
             "agents": [{"type": "coder", "role": "dev", "task": "x"}]}]}},
    }
    path = tmp_path / "w.yaml"
    path.write_text(yaml.safe_dump(config), encoding="utf-8")
    executor = WorkflowExecutor(str(path))
    execution = executor.create_workflow_execution("t", "q")
    executor._check_quality_gates(execution.phases[0], executor.templates["templates"]["t"])
    out = capsys.readouterr().out
    assert "passed" not in out and "✓" not in out
    assert "not evaluated" in out


# --- workflows/installation_forecast_report.py ---------------------------------


def test_forecast_metrics_missing_rmse_reads_not_evaluated():
    from digitalmodel.workflows.installation_forecast_report import _metrics_table

    def m(rmse):
        return {"rmse": rmse, "bias": 0.0, "correlation": None, "sample_count": 3}

    results = {"wave_elevation": {
        "metrics": {"5": {"autoregression": m(math.nan), "persistence": m(0.2),
                          "history_mean": m(0.3)}},
        "origin_metrics": {}}}
    table = _text(_metrics_table(results, {"channels": {"wave_elevation": {"units": "m"}}}))
    assert "nan" not in table and "undefined" not in table
    assert "autoregression m not evaluated 0 not evaluated 3 not evaluated" in table


# --- workflows/installation_full_report.py -------------------------------------


def test_installation_full_report_findings_just_over_limit():
    from digitalmodel.workflows.installation_full_report import _findings

    case = {"index": 1, "hs_m": 2.0, "tp_s": 8.0, "status": "EXCEEDS_ASSUMPTIONS", "checks": [
        {"status": "FAIL", "limit_kN": 100.0, "utilization": 1.000004, "demand_kN": 100.0004,
         "governing_channel": "Sling"},
        {"status": "FAIL", "minimum_static_ratio": 0.19996, "required_ratio": 0.2,
         "governing_channel": "Hoist"},
    ]}
    text = " ".join(_findings({"cases": [case]}))
    assert "utilisation is 100.0004%" in text
    assert "Sling: 100.0004 kN compared with 100.000 kN" in text
    assert "ratio is 0.19996, which is below the assumed minimum 0.2000" in text


# --- workflows/vessel_capability_layout.py -------------------------------------


def test_vessel_capability_failing_utilization_never_reads_unity():
    from digitalmodel.workflows.vessel_capability_layout import (
        _screening_envelope,
        _verdict_appendix,
    )

    case = {"index": 7, "hs_m": 2.0, "tp_s": 8.0, "status": "EXCEEDS_ASSUMPTIONS",
            "checks": [{"id": "ml", "status": "FAIL", "utilization": 1.0004,
                        "governing_channel": "Master link"}]}
    screening = {"criteria": [{"id": "ml", "label": "master link", "limit": 100, "units": "kN"}]}
    appendix = _text(_verdict_appendix([case], screening))
    assert "Exceeds provisional master link (1.0004)" in appendix
    envelope = _text(_screening_envelope([case], screening))
    assert "007 2 8 ml 1.0004 Master link" in envelope


# --- workflows/subsea_lowering.py ----------------------------------------------


def test_subsea_lowering_failing_value_never_reads_as_limit():
    from digitalmodel.workflows.subsea_lowering import assess_sweep, build_cases, build_report

    def quantity(value, unit):
        return {"value": value, "unit": unit, "source": "synthetic"}

    basis = {
        "basis_id": "b", "purpose": "illustrative", "model_sha256": "a" * 64,
        "hs": [quantity(1, "m")], "tp": [quantity(6, "s")],
        "wave_direction_deg": [{**quantity(0, "deg"),
                                "convention": "orcaflex_global_propagation"}],
        "criteria": [{"name": "hook_tension", "phase": p, "bound": "maximum",
                      "limit": quantity(100, "kN")} for p in ["splash", "submerged", "landing"]],
    }
    records = [{
        "case_id": case["case_id"], "basis_id": "b", "model_sha256": "a" * 64,
        "solver_version": "not-run", "kind": "illustrative",
        "sea_state": {k: case[k] for k in ("hs_m", "tp_s", "wave_direction_deg")},
        "metrics": [{"name": "hook_tension", "phase": p, "unit": "kN", "value": 100.0004}
                    for p in ["splash", "submerged", "landing"]],
    } for case in build_cases(basis)]
    result = assess_sweep(basis, records)
    assert result["screening_status"] == "FAIL"
    html = build_report(basis, result, date="2026-10-20")
    comparisons = html.split('id="comparisons"', 1)[1].split("</section>", 1)[0]
    assert ">100.0004</td>" in comparisons
    assert ">100</td><td>maximum" not in comparisons.replace("\n", "")


# --- workflows/installation_full_report_pdf.py ---------------------------------


def _story_text(story):
    from reportlab.platypus import Paragraph

    parts = []
    for flowable in story:
        if isinstance(flowable, Paragraph):
            parts.append(flowable.text)
        for row in getattr(flowable, "_cellvalues", []):
            parts.append(" | ".join(getattr(c, "text", str(c)) for c in row))
    return "\n".join(parts)


def test_installation_pdf_governing_and_register_utilization_just_over_unity():
    from digitalmodel.workflows.installation_full_report_pdf import _appendix, _intro_summary

    case = {"index": 4, "hs_m": 2.0, "tp_s": 8.0, "status": "EXCEEDS_ASSUMPTIONS",
            "checks": [{"id": "sling", "status": "FAIL", "utilization": 1.0004}]}
    cases = [({"peak_tension_kN": 10.0}, case)]
    story = []
    _intro_summary(story, {}, {}, cases)
    _appendix(story, cases)
    text = _story_text(story)
    assert "largest recorded screening utilization is 1.0004" in text
    assert "CASE-004 | 2 | 8 | 10.000 | 1.0004 | sling | E" in text


# --- subsea/riser/riser_case_screening.py (build_calc_note) --------------------


def test_riser_calc_note_utilisation_just_over_unity_and_empty_case():
    from digitalmodel.structural.analysis.wall_thickness import (
        DesignCode,
        PipeGeometry,
        PipeMaterial,
    )
    from digitalmodel.subsea.riser.riser_case_screening import CaseScreenResult, build_calc_note

    checks = {"burst": 1.0004, "collapse": 0.5, "propagation": 0.2}
    over = CaseScreenResult("op", "operating", checks=checks, governing_check="burst",
                            max_utilisation=1.0004, status="FAIL")
    empty = CaseScreenResult("none", "survival")  # defaults: no checks, 0.0, PASS
    note = build_calc_note(PipeGeometry(outer_diameter=0.27305, wall_thickness=0.02144),
                           PipeMaterial(grade="X65", smys=448e6, smts=531e6),
                           DesignCode.API_RP_1111, [over, empty], "probe")
    assert "check `burst`, utilisation 1.0004" in note
    assert "| 1 | op | operating | 1.0004 | 0.500 | 0.200 | burst | 1.0004 | FAIL |" in note
    assert "| 2 | none | survival | not evaluated | not evaluated | not evaluated | " \
           "not evaluated | not evaluated | NOT EVALUATED |" in note


# --- marine_ops/installation/go_no_go.py ---------------------------------------


def test_go_no_go_summary_uc_just_over_unity_and_missing_hs():
    from dataclasses import replace

    from digitalmodel.marine_ops.installation import go_no_go as gng
    from digitalmodel.marine_ops.installation import jumper_lift as jl

    results = jl.run_jumper_analysis(replace(jl.KNOWN_JUMPER_CONFIGS["gom_tieback_mf_plet"], ddf=1.4))
    first = gng.evaluate_go_no_go("j", results, conditions={"hs_m": 0.5}, sz_crane_swl_te=1000.0)
    dyn = next(c for c in first.criteria if c.name == "Crane dynamic capacity utilisation (SZ)")
    swl = dyn.value * 1000.0 / 1.0004
    decision = gng.evaluate_go_no_go("j", results, conditions={}, sz_crane_swl_te=swl)
    dyn = next(c for c in decision.criteria if c.name == "Crane dynamic capacity utilisation (SZ)")
    assert dyn.state == gng.CriterionState.FAIL
    assert dyn.description.endswith("= 1.0004")
    assert "dynamic (limits:" in decision.summary
    assert "1.0004 dynamic" in decision.summary
    assert "nan" not in decision.summary
    assert "Splash-zone Hs: not evaluated (limit: 1.0 m)" in decision.summary


# --- workflows/installation_pdf_appendices.py ----------------------------------


def test_installation_pdf_appendix_c_utilization_just_over_unity():
    from digitalmodel.workflows.installation_pdf_appendices import _criterion_rows

    case = {"index": 3, "hs_m": 2.0, "tp_s": 8.0,
            "checks": [{"id": "ml", "status": "FAIL", "utilization": 1.0004}]}
    rows = _criterion_rows([case], [{"id": "ml", "label": "master link"}])
    assert rows[0][3] == "Exceeds provisional master link (1.0004)"


# --- cathodic_protection/b401_family_route.py ----------------------------------


def test_b401_family_reason_ratio_just_over_unity(monkeypatch):
    from digitalmodel.cathodic_protection import b401_family_route as route

    real = route.overall_family_status

    def over(results):
        status = real(results)
        status.update(result="FAIL", governing_ratio=1.0004)
        return status

    from tests.cathodic_protection.test_family_zone_demand_audit_4276 import _audit_case

    monkeypatch.setattr(route, "overall_family_status", over)
    results = route.b401_family_results(_audit_case("steel")["inputs"])
    reason = results["status"]["reason"]
    assert reason.endswith("adequacy ratio 1.0004"), reason


# --- cathodic_protection/report_adapters.py, report_elevation.py ---------------


def test_cp_checks_table_without_checks_has_no_empty_cell():
    from digitalmodel.cathodic_protection.report_adapters import _checks_table

    table = _checks_table({})
    assert all(cell != "" for row in table.rows for cell in row)
    assert table.rows[0][1] == "not evaluated"


def test_cp_measured_potential_just_positive_of_criterion_shows_extra_digit():
    from digitalmodel.cathodic_protection.report_elevation import _depth_blocks

    raw = {
        "type": "depth_true", "basis": "published_source", "datum": "still-water level",
        "waterline_m": 0, "mudline_m": -80, "citation": "c", "attribution": "a",
        "criterion_V": -0.8, "criterion_source": "s",
        "zones": [{"name": "deep", "calculation_zone": "submerged", "lower_m": -80, "upper_m": 0}],
        "monitoring": [{"elevation_m": -20, "elapsed_days": 52, "potential_V": -0.7996,
                        "approximate": False}],
    }
    table = _depth_blocks(raw)[1]
    assert table.rows[0][2:] == ["-0.7996", "FAIL"]


# --- installation/pipelay/lay_report.py ----------------------------------------


def test_pipelay_lay_report_utilisation_just_over_unity():
    from digitalmodel.installation.pipelay.ils.criteria import Check
    from digitalmodel.installation.pipelay.lay_report import SAGBEND, _check_cells
    from digitalmodel.installation.pipelay.lay_table import LayRow

    row = LayRow(position_m=10.0, checks=(
        Check("Overbend strain", 0.0020008, 0.002, "strain"),
        Check("Top tension", 500.0, 1000.0, "kN"),
        Check(SAGBEND, 300.12, 300.0, "MPa"),
    ), values={"top_tension_kn": 500.0})
    cells = _check_cells(row)
    assert cells[3] == "1.0004"  # sagbend UC
    assert cells[4] == "1.0004"  # overbend UC
    assert cells[5] == "0.500"


# --- field_development/screening.py --------------------------------------------


def test_field_screening_cable_drop_just_over_limit_and_no_flowline_size():
    from digitalmodel.field_development.screening import _cable_section, _flowline_section

    cable = {"id": "C1", "load_kw": 100.0, "line_voltage_v": 400.0, "current_a": 150.0,
             "length_m": 100.0, "voltage_drop_limit_pct": 3.0, "passes": False,
             "selected": None, "conductor_size_mm2": 50.0,
             "candidates": [{"size_mm2": 50.0, "ampacity_a": 200.0, "voltage_drop_pct": 3.0004,
                             "ampacity_ok": True, "voltage_drop_ok": False}]}
    text = "\n".join(_cable_section([cable]))
    assert "3.0004 / 3.000" in text
    flow = "\n".join(_flowline_section([{"id": "F1", "rate_m3_per_day": 10.0, "length_m": 5.0,
                                          "selected": None, "passes": False}]))
    assert "| - |" not in flow
    assert "none pass | not evaluated | not evaluated" in flow


def test_ffs_missing_governing_criterion_reads_not_evaluated():
    # PRO-122 left open: a decision with no governing criterion showed an
    # empty "Governing Criterion" cell (#5438).
    for missing in ({}, {"governing_criterion": None}, {"governing_criterion": "  "}):
        text = _ffs_html(dict(verdict="REPAIR", rsf=0.8, rsf_a=0.9,
                              level1_verdict="FAIL", level2_verdict="FAIL", **missing))
        assert "Governing Criterion Not evaluated" in text


def test_ffs_supplied_governing_criterion_is_shown():
    text = _ffs_html(dict(verdict="REPAIR", rsf=0.8, rsf_a=0.9, level1_verdict="FAIL",
                          level2_verdict="FAIL", governing_criterion="RSF < RSFa"))
    assert "Governing Criterion RSF &lt; RSFa" in text


def _alert_screening(exceedance):
    channel = {"id": "load", "label": "Hook load", "exceedance": exceedance}
    return {"demo": {"scenarios": [{"case_index": 3, "frames": [
        {"now_s": 360.0, "channels": [channel]}]}]}}


def test_vessel_capability_uncalibrated_alert_reads_not_evaluated():
    # Left open by PRO-122: an uncalibrated alert showed "-" in the Alert
    # column and an unscored window showed "no" for observed exceedance (#5438).
    from digitalmodel.workflows.vessel_capability_layout import _alerts

    alert = {"status": "insufficient_calibration", "limit": 173.637, "window_probability": None,
             "alert": None, "observed_exceedance": None, "outcome": "not_scored"}
    text = _text(_alerts(_alert_screening(alert)))
    assert ("003 360 Hook load 173.637 not calibrated not evaluated not evaluated not scored"
            in text)
    assert "hits 0, misses 0, false alarms 0, correct negatives 0" in text


def test_vessel_capability_calibrated_alert_keeps_yes_no():
    from digitalmodel.workflows.vessel_capability_layout import _alerts

    alert = {"status": "calibrated", "limit": 173.637, "window_probability": 0.12,
             "alert": False, "observed_exceedance": True, "outcome": "miss"}
    text = _text(_alerts(_alert_screening(alert)))
    assert "003 360 Hook load 173.637 0.120 no yes miss" in text
