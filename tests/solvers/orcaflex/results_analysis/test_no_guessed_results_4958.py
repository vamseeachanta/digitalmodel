"""The results-analysis and mooring report code says "not evaluated" instead of
guessing (#4958, second part). Expected values are hand calculations."""

import subprocess
import sys

import numpy as np
import pandas as pd
import pytest

from digitalmodel.solvers.orcaflex.analysis.comparative import MooringComparativeAnalysis
from digitalmodel.solvers.orcaflex.analysis.report_generator import (
    ReportGenerator,
    configuration_label,
)
from digitalmodel.solvers.orcaflex.results_analysis.comparative_analysis import (
    ComparativeAnalysisService,
    percent_difference,
)
from digitalmodel.solvers.orcaflex.results_analysis.loading_decoder import (
    EnvironmentalConditions,
    LoadingConditions,
    LoadingDecoder,
    LoadingPhase,
    SideConfiguration,
    VolumeCondition,
    WaterLevel,
)
from digitalmodel.solvers.orcaflex.results_analysis.sensitivity_analysis import (
    ParameterRange,
    SensitivityAnalysisService,
)


def _ranges(**nominal):
    return {name: ParameterRange(name, 0.0, 10.0, value) for name, value in nominal.items()}


# --- one-at-a-time sensitivity -------------------------------------------


def _oat(rows, **nominal):
    service = SensitivityAnalysisService()
    results = service._one_at_a_time_sensitivity(
        pd.DataFrame(rows), list(nominal), "tension", _ranges(**nominal))
    return {r.parameter: r for r in results}


def test_oat_uses_only_the_cases_where_one_input_changes():
    rows = [{"hs": h, "tp": 8.0, "tension": t} for h, t in ((1, 100), (2, 200), (3, 300))]
    rows += [{"hs": 2, "tp": p, "tension": t} for p, t in ((9.0, 220), (10.0, 240))]
    out = _oat(rows, hs=2.0, tp=8.0)
    # hs: (300-100)/200 over (3-1)/2 = 1.0; tp: (240-200)/220 over (10-8)/8
    assert out["hs"].sensitivity_index == pytest.approx(1.0)
    assert out["tp"].sensitivity_index == pytest.approx((40 / 220) / 0.25)
    assert (out["hs"].ranking, out["tp"].ranking) == (1, 2)
    assert out["hs"].additional_metrics["held_constant"] == {"tp": 8.0}


def test_oat_single_parameter_hand_value():
    out = _oat({"hs": [1, 2, 4], "tension": [-10, -20, -40]}, hs=2.0)
    assert out["hs"].sensitivity_index == pytest.approx((30 / 20) / (3 / 2))


@pytest.mark.parametrize("nominal, tension, reason", [
    (0.0, [10, 20, 30], "zero_base_parameter"),
    (2.0, [-1, 0, 1], "zero_base_response"),
])
def test_oat_zero_base_is_undefined(nominal, tension, reason):
    result = _oat({"hs": [1, 2, 3], "tension": tension}, hs=nominal)["hs"]
    assert (result.status, result.undefined_reason) == ("undefined", reason)
    assert result.sensitivity_index is None and result.ranking is None


def test_oat_results_without_an_index_stay_out_of_the_summary():
    service = SensitivityAnalysisService()
    env = {f"c{i}": {"hs": i, "tp": 6 + i} for i in range(1, 5)}
    responses = {f"c{i}": pd.DataFrame({"tension": [100.0 * i]}) for i in range(1, 5)}
    out = service.perform_parameter_sensitivity_analysis(
        env, responses, _ranges(hs=2.0, tp=8.0), ["tension"], method="one_at_a_time")
    assert [r.status for r in out["sensitivity_results"]["tension"]] == ["not_evaluated"] * 2
    assert out["summary"]["most_sensitive_parameters"] == {}
    assert out["recommendations"] == []


# --- percentages and effect size -----------------------------------------


def test_percent_difference_sign_and_zero_reference():
    assert percent_difference(5.0, 20.0) == pytest.approx(25.0)
    assert percent_difference(5.0, -20.0) == pytest.approx(25.0)
    assert percent_difference(5.0, 0.0) is None


def test_zero_benchmark_mean_is_not_a_zero_difference():
    current = pd.DataFrame({"m": [9.0, 10.0, 11.0, 10.0]})
    benchmark = pd.DataFrame({"m": [-1.0, 1.0, -1.0, 1.0]})
    out = ComparativeAnalysisService().benchmark_performance(
        current, benchmark, ["m"], preference={"m": "higher"})
    result = out["benchmark_results"]["m"]
    assert result["percent_difference"] is None
    assert result["performance_category"] == "not_evaluated"
    assert "reference mean is zero" in result["interpretation"]
    assert out["overall_assessment"]["overall_assessment"] == "not evaluated"
    assert out["overall_assessment"]["differing_metrics_without_percentage"] == ["m"]


def test_negative_benchmark_mean_keeps_the_direction():
    current = pd.DataFrame({"m": [-9.0, -10.0, -11.0, -10.0]})
    benchmark = pd.DataFrame({"m": [-19.0, -20.0, -21.0, -20.0]})
    out = ComparativeAnalysisService().benchmark_performance(
        current, benchmark, ["m"], preference={"m": "higher"})
    result = out["benchmark_results"]["m"]
    assert result["percent_difference"] == pytest.approx(50.0)
    assert result["performance_category"] == "significantly_better"


def test_eta_squared_with_unequal_groups():
    data = {"a": np.array([1.0, 3.0]), "b": np.array([5.0, 7.0, 9.0, 7.0]), "c": np.array([2.0, 2.0])}
    result = ComparativeAnalysisService()._perform_group_comparison(data, "m", 0.95, "parametric")
    # mean 4.5; SS_total = 12.25+2.25+0.25+6.25+20.25+6.25+6.25+6.25 = 60
    # SS_within = 2 + 8 + 0 = 10
    assert result.effect_size == pytest.approx(1 - 10 / 60)


# --- headings and environmental columns ----------------------------------


@pytest.mark.parametrize("text, wave, wind, current, unassigned", [
    ("wind_270deg_wave_180deg", 180.0, 270.0, None, []),
    ("current dir 90deg", None, None, 90.0, []),
    ("swell_hdg_045_run", 45.0, None, None, []),
    ("hs2.5m_tp8s_135deg", None, None, None, [135.0]),
    ("wave_2.5m", None, None, None, []),
    ("wave 10deg wave 20deg", 10.0, None, None, [20.0]),
])
def test_heading_belongs_to_the_name_in_front(text, wave, wind, current, unassigned):
    env = LoadingDecoder()._extract_environmental_conditions(text)
    assert (env.wave_direction, env.wind_direction, env.current_direction) == (wave, wind, current)
    assert env.unassigned_directions == unassigned


@pytest.mark.parametrize("column", [
    "output", "Wind direction (deg)", "wind_force_x", "overflow rate", "Current heading", "winding"])
def test_columns_that_are_not_wave_wind_or_current_values(column):
    env = LoadingDecoder().decode_from_data(pd.DataFrame({column: [4.0, 4.0]})).environmental
    assert (env.wave_height, env.wave_period, env.wind_speed, env.current_speed) == (None,) * 4


def test_named_environmental_columns_are_read():
    df = pd.DataFrame({"Hs (m)": [2.0, 3.0], "Tp (s)": [8.0, 9.0],
                       "Wind speed (m/s)": [10.0, 14.0], "current_speed": [1.0, 1.5]})
    env = LoadingDecoder().decode_from_data(df).environmental
    assert (env.wave_height, env.wave_period, env.wind_speed, env.current_speed) == (2.5, 8.5, 12.0, 1.25)


def test_zero_in_the_file_name_is_kept():
    def conditions(env):
        return LoadingConditions(WaterLevel.UNKNOWN, VolumeCondition.UNKNOWN,
                                 SideConfiguration.UNKNOWN, LoadingPhase.UNKNOWN, environmental=env)

    combined = LoadingDecoder()._combine_conditions(
        conditions(EnvironmentalConditions(current_speed=0.0)),
        conditions(EnvironmentalConditions(current_speed=1.2, wave_height=2.0)))
    assert combined.environmental.current_speed == 0.0
    assert combined.environmental.wave_height == 2.0


# --- mooring comparison report -------------------------------------------


def _stiffness(**changes):
    row = {"configuration": "case_pb", "K_xx_total": 100.0, "K_yy_total": 200.0, "K_zz_total": 300.0,
           "K_xy_coupling": 10.0, "K_xz_coupling": -50.0, "K_yz_coupling": 5.0,
           "T_surge": 60.0, "T_sway": 50.0, "T_heave": 40.0}
    return {**row, **changes}


def _report(tmp_path, **results):
    frames = {key: pd.DataFrame(rows) for key, rows in results.items()}
    return ReportGenerator(frames, tmp_path).generate(tmp_path / "report.md")


def test_nothing_analysed_is_not_acceptable(tmp_path):
    text = _report(tmp_path)
    assert "acceptable" not in text
    assert "Not evaluated, no data: natural periods, tension distribution" in text


def test_missing_coupling_is_not_within_limits(tmp_path):
    text = _report(tmp_path, stiffness=[_stiffness(K_xz_coupling=None)])
    assert "within acceptable limits" not in text
    assert "Cross-coupling:** not evaluated" in text
    assert "| PB | 10.0 | not evaluated | 5.0 |" in text


def test_stiffness_report_hand_values(tmp_path):
    text = _report(tmp_path, stiffness=[
        _stiffness(), _stiffness(configuration="case_sb", K_xx_total=80.0)])
    assert "Surge Stiffness Difference:** PB is +25.0% compared to SB" in text
    # largest coupling 50 over the mean main stiffness (90 + 200 + 300) / 3
    assert f"{50 / (590 / 3):.1%} of the mean main stiffness" in text
    assert "No recommendation from the checks made: natural periods" in text


def test_configurations_without_a_side_keep_their_name(tmp_path):
    assert [configuration_label(n) for n in ("x_pb_1", "SB", "riser", "upbound", "pb_sb")] == [
        "PB", "SB", "riser", "upbound", "pb_sb"]
    text = _report(tmp_path, stiffness=[_stiffness(configuration="a"), _stiffness(configuration="b")])
    assert "PB to SB comparison not evaluated" in text
    assert "| SB |" not in text


def test_pretension_without_results_is_not_zero_convergence(tmp_path):
    csv = tmp_path / "csv"
    csv.mkdir()
    pd.DataFrame({"target_tension": [100.0, 100.0]}).to_csv(csv / "a_pretension_analysis.csv")
    analysis = MooringComparativeAnalysis(csv)
    analysis.analyze_pretension()
    text = analysis.generate_report(tmp_path / "r.md")
    assert "Poor convergence" not in text and "0.0%" not in text
    assert "convergence not evaluated" in text
    assert "Force balance not evaluated" in text


def test_empty_force_column_does_not_sum_to_zero(tmp_path):
    csv = tmp_path / "csv"
    csv.mkdir()
    pd.DataFrame({"current_fender_force": [None, None]}).to_csv(csv / "pb_fender_force_analysis.csv")
    analysis = MooringComparativeAnalysis(csv)
    assert pd.isna(analysis.analyze_fender_forces()["total_compression_force"].iloc[0])


def test_import_leaves_the_warning_filters_alone():
    code = ("import warnings, pandas, matplotlib.pyplot; before = list(warnings.filters); "
            "import digitalmodel.solvers.orcaflex.analysis; "
            "added = [f for f in warnings.filters if f not in before]; "
            "assert ('ignore', None, Warning, None, 0) not in added, added")
    done = subprocess.run([sys.executable, "-c", code], capture_output=True, text=True)
    assert done.returncode == 0, done.stderr
