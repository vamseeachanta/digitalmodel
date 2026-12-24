# ABOUTME: Issue #6321 items 1-3: API X_prime selection, NaN histogram rows refused,
# ABOUTME: and design-code report recommendations judged on D x DFF.

import math

import numpy as np
import pytest

from digitalmodel.structural.fatigue.design_code_report import DesignCodeReport
from digitalmodel.structural.fatigue.skill import FatigueAssessmentInput, fatigue_assessment


def _api_input(name):
    return FatigueAssessmentInput(
        stress_ranges=[100.0], cycle_counts=[1000.0], sn_curve_name=name,
        design_code="API", output_formats=["summary"],
    )


# 1. The API class X_prime is listed as valid and must be selectable. It is the
# API RP 2A-WSD 21st-edition X' curve, N = 2.50e13 S^-3.74 with no cut-off
# (sn_library row API-RP-2A:X'-21st:air, #6021); 1000 cycles at 100 MPa give
# D = 1000 x 100^3.74 / 2.50e13 = 1.2080e-3. The unsourced sn_curves row
# (A 1.52e11, m 3) gave 6.579e-3 (follow-up to #6585).
_X_PRIME_A, _X_PRIME_M = 2.50e13, 3.74
_X_A, _X_M = 1.15e15, 4.38


@pytest.mark.parametrize("name", ["X_prime", "x_prime", "X_PRIME"])
def test_api_x_prime_is_the_21st_edition_curve(name):
    result = fatigue_assessment(_api_input(name))
    assert result.summary["total_damage"] == pytest.approx(1.2080e-3, rel=1e-4)
    assert result.summary["total_damage"] == pytest.approx(
        1000.0 * 100.0**_X_PRIME_M / _X_PRIME_A, rel=1e-12)
    assert result.sn_curve_used == "API-X_prime"


def _api_damage(name, stresses, counts):
    return fatigue_assessment(FatigueAssessmentInput(
        stress_ranges=stresses, cycle_counts=counts, sn_curve_name=name,
        design_code="API", output_formats=["summary"],
    ))


# Below the unsourced 32.7 MPa cut-off the old row gave D = 0, so a failing
# spectrum passed. 1e8 cycles: 30 MPa -> 1e8 x 30^3.74 / 2.50e13 = 1.3381;
# 32.7 MPa -> 1.8470; 20 MPa (below the 23 MPa endurance stress, which the
# record does not apply) -> 0.29371.
@pytest.mark.parametrize(("stress", "expected"), [
    (30.0, 1.3381), (32.7, 1.8470), (20.0, 0.29371),
])
def test_api_x_prime_low_stress_is_not_zero(stress, expected):
    d = _api_damage("X_prime", [stress], [1e8]).utilisation_ratio
    assert d == pytest.approx(expected, rel=1e-4)


def test_api_x_prime_has_no_cliff_at_32_7():
    below = _api_damage("X_prime", [32.7], [1e6]).utilisation_ratio
    above = _api_damage("X_prime", [32.700001], [1e6]).utilisation_ratio
    assert below > 0
    assert above == pytest.approx(below, rel=1e-6)


def test_api_x_prime_reference_points():
    # 79 MPa at 2e6 cycles and 23.06 MPa at 2e8 cycles each give D = 1.
    for stress, cycles in ((79.0, 2e6), (23.057, 2e8)):
        d = _api_damage("X_prime", [stress], [cycles]).utilisation_ratio
        assert d == pytest.approx(1.0, rel=1e-3)


# API X is the 21st-edition X curve, N = 1.15e15 S^-4.38: 1000 cycles at
# 100 MPa give 5.0038e-4 (the old row: 9.901e-4); 1e8 cycles at 40 MPa give
# 0.90433, where the old 48 MPa cut-off gave 0.
@pytest.mark.parametrize(("stress", "cycles", "expected"), [
    (100.0, 1e3, 5.0038e-4), (40.0, 1e8, 0.90433),
])
def test_api_x_is_the_21st_edition_curve(stress, cycles, expected):
    d = _api_damage("X", [stress], [cycles]).utilisation_ratio
    assert d == pytest.approx(expected, rel=1e-4)
    assert d == pytest.approx(cycles * stress**_X_M / _X_A, rel=1e-12)


def test_api_x_prime_numpy_scalars_and_block_order():
    result = _api_damage("X_prime", [np.int64(100), np.float32(30.0), np.int64(20)],
                         [np.int64(1000), np.int64(10**8), np.float64(1e8)])
    expected = [1000 * 100.0**_X_PRIME_M / _X_PRIME_A,
                1e8 * 30.0**_X_PRIME_M / _X_PRIME_A,
                1e8 * 20.0**_X_PRIME_M / _X_PRIME_A]
    assert result.damage_per_block == pytest.approx(expected, rel=1e-6)
    assert result.utilisation_ratio == pytest.approx(sum(expected), rel=1e-6)


@pytest.mark.parametrize("bad", [math.nan, math.inf, -1.0])
def test_api_x_prime_refuses_non_finite_input(bad):
    with pytest.raises(ValueError, match="finite"):
        _api_damage("X_prime", [bad], [1e6])
    with pytest.raises(ValueError, match="finite"):
        _api_damage("X_prime", [50.0], [bad])


def test_api_x_prime_zero_cycles_and_zero_stress_give_no_damage():
    assert _api_damage("X_prime", [50.0, 0.0], [0.0, 1e8]).utilisation_ratio == 0.0


def test_design_code_report_cites_21st_edition_for_api():
    html = DesignCodeReport(standard="API RP 2A", result={"total_damage": 0.1}).generate()
    assert "21st Edition" in html
    assert "22nd" not in html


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
