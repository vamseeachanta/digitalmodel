"""Synthetic mooring demand, stiffness and context checks."""

import numpy as np
import pytest

from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis import (
    FenderForcesAnalyzer, PretensionAnalyzer, StiffnessAnalyzer,
)
from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis.context_extractor import (
    ContextExtractor,
)
from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis.exceptions import (
    DataParsingError,
)


def test_surge_yaw_minor():
    k = np.diag([100, 200, 300, 5000, 6000, 10000])
    analyzer = StiffnessAnalyzer()
    assert analyzer.analyze_characteristics(k).stiffness_matrix.is_positive_definite
    k[0, 5] = k[5, 0] = 1100
    # Sylvester criterion, principal minor 100 * 10000 - 1100**2 = -210000.
    assert np.linalg.eigvalsh(k)[0] == pytest.approx(-20.7495, abs=0.0001)
    assert not analyzer.analyze_characteristics(k).stiffness_matrix.is_positive_definite


@pytest.mark.parametrize("column,loads", [
    ("Force", [40, 120]), ("current_fender_force", [-120]), ("Max_Force", [40, 120]),
])
def test_peak_utilization(tmp_path, column, loads):
    path = tmp_path / "loads.csv"
    path.write_text(f"ObjectName,{column}\n" + "".join(f"F1,{x}\n" for x in loads))
    analyzer = FenderForcesAnalyzer()
    result = analyzer.calculate_utilization(analyzer.parse_fender_csv(path), {"F1": 100})
    # 120 kN demand / 100 kN rating.
    assert result.utilization_rates["F1"] == 120
    assert result.design_margin["F1"] == -20
    assert result.overloaded_fenders == ["F1"]


@pytest.mark.parametrize("column,value", [("Max_Force", -120), ("Force", ""), ("Location_X", 2)])
def test_invalid_force(tmp_path, column, value):
    path = tmp_path / "loads.csv"
    path.write_text(f"FenderID,{column}\nF1,{value}\n")
    with pytest.raises(DataParsingError):
        FenderForcesAnalyzer().parse_fender_csv(path)


def test_contact_seconds(tmp_path):
    path = tmp_path / "loads.csv"
    path.write_text("FenderID,Max_Force,Contact_Duration\nF1,120,300\n")
    analyzer = FenderForcesAnalyzer()
    data = analyzer.parse_fender_csv(path)
    assert data.fenders[0].contact_duration == 300
    assert "F1" not in analyzer.calculate_utilization(data).contact_percentages


@pytest.fixture
def line(tmp_path, sample_pretension_dataframe):
    def parse(name, target, current, supplied=0):
        df = sample_pretension_dataframe.iloc[:1].copy()
        df["ObjectName"] = name
        df["target_tension"] = target
        df["current_tension"] = current
        df["tension_diff_percent"] = supplied
        path = tmp_path / "line.csv"
        df.to_csv(path, index=False)
        return PretensionAnalyzer().parse_pretension_csv(path)

    return parse


@pytest.mark.parametrize("name,target,current", [("A", 0, 120), ("A", 100, None), ("", 100, 120)])
def test_invalid_tensions(line, name, target, current):
    with pytest.raises(DataParsingError):
        line(name, target, current)


@pytest.mark.parametrize("name,current,supplied", [("A", 120, 0), ("1", 130, 30)])
def test_tension_error(line, name, current, supplied):
    analyzer = PretensionAnalyzer()
    data = line(name, 100, current, supplied)
    metrics = analyzer.calculate_metrics(data)
    # At a 100 kN target the error in kN equals the percent error.
    assert data.lines[0].tension_diff_percent == current - 100
    assert metrics.problem_lines == [name]
    assert not analyzer.assess_convergence(metrics).overall_converged


def test_filename_units():
    context = ContextExtractor().extract_from_filename("fpso_2km_100yr_loaded_dynamic.csv")
    assert (context.water_depth, context.return_period) == (2000, 100)


@pytest.mark.parametrize("name, years", [
    ("fpso_100.0yr_loaded_dynamic.csv", 100),
    ("fpso_100.5yr_loaded_dynamic.csv", None),
    ("fpso_0yr_loaded_dynamic.csv", None),
    ("fpso_.5yr_loaded_dynamic.csv", None),
])
def test_decimal_return_period(name, years):
    assert ContextExtractor().extract_from_filename(name).return_period == years
