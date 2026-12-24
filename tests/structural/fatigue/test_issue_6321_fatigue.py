# ABOUTME: Issue #6321 items 1-3: API X_prime selection, NaN histogram rows refused,
# ABOUTME: and design-code report recommendations judged on D x DFF.

import math

import numpy as np
import pytest

from digitalmodel.structural.fatigue.design_code_report import DesignCodeReport
from digitalmodel.structural.fatigue.skill import FatigueAssessmentInput, fatigue_assessment
from digitalmodel.structural.fatigue.sn_curves import get_api_curve


def _api_input(name):
    return FatigueAssessmentInput(
        stress_ranges=[100.0], cycle_counts=[1000.0], sn_curve_name=name,
        design_code="API", output_formats=["summary"],
    )


# 1. The API class X_prime is listed as valid and must be selectable.
@pytest.mark.parametrize("name", ["X_prime", "x_prime", "X_PRIME"])
def test_api_x_prime_is_selectable(name):
    result = fatigue_assessment(_api_input(name))
    expected = 1000.0 / get_api_curve("X_prime").get_allowable_cycles(100.0)
    assert result.summary["total_damage"] == pytest.approx(expected, rel=1e-12)


def test_lower_case_dnv_class_still_selects():
    inp = FatigueAssessmentInput(stress_ranges=[100.0], cycle_counts=[1000.0],
                                 sn_curve_name="d", design_code="dnv",
                                 output_formats=["summary"])
    assert fatigue_assessment(inp).summary["total_damage"] > 0


def test_unknown_api_class_still_refused():
    with pytest.raises(ValueError, match="Unknown sn_curve_name"):
        fatigue_assessment(_api_input("Z"))


# 2. The design-code report refuses a NaN histogram row instead of dropping it.
#    The S-N curve classes themselves are left to #6564.
def _payload(**overrides):
    payload = {"total_damage": 0.3, "dff": 1.0, "design_life_years": 20.0,
               "A": 1e12, "m": 3.0,
               "histogram": [{"range": 100.0, "count": 1000.0}]}
    payload.update(overrides)
    return payload


@pytest.mark.parametrize("column", ["range", "count"])
def test_report_refuses_nan_histogram_row(column):
    row = {"range": 100.0, "count": 1000.0}
    row[column] = float("nan")
    with pytest.raises(ValueError, match="NaN"):
        DesignCodeReport(standard="DNV-RP-C203",
                         result=_payload(histogram=[{"range": 50.0, "count": 10.0}, row]))


def test_report_histogram_missing_count_column_gives_no_rows():
    report = DesignCodeReport(standard="DNV-RP-C203",
                              result=_payload(histogram=[{"range": 100.0}]))
    assert report.payload["damage_contributions"] == []


def test_report_histogram_int32_values():
    report = DesignCodeReport(standard="DNV-RP-C203", result=_payload(
        histogram=[{"range": np.int32(100), "count": np.int32(1000)}]))
    assert report.payload["damage_contributions"][0]["damage_increment"] == pytest.approx(1e-3)


# 3. Recommendations follow the same D x DFF as the PASS/FAIL status.
def test_recommendations_use_damage_times_dff():
    html = DesignCodeReport(standard="DNV-RP-C203",
                            result=_payload(total_damage=0.3, dff=10.0)).generate()
    assert "FAIL" in html
    assert "Immediate inspection is required." in html
    assert "Increase inspection frequency." not in html


def test_recommendations_for_nan_damage_are_not_evaluated():
    html = DesignCodeReport(standard="DNV-RP-C203",
                            result=_payload(total_damage=math.nan)).generate()
    assert "NOT EVALUATED" in html
    assert "Immediate inspection is required." not in html
