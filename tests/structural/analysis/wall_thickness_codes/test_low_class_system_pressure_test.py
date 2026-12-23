"""Pressure containment in safety class low includes the system pressure test.

DNV-OS-F101 (October 2013) Table 5-3 note 2. Hand calculation, OD 500 mm,
wall 20 mm, no allowances, SMYS 448 MPa, SMTS 531 MPa:

    f_cb = min(0.96 x 448, 0.96 x 531 / 1.15) = min(430.08, 443.27) = 430.08 MPa
    p_b  = 2 x 20 / (500 - 20) x 430.08 x 2 / sqrt(3)               = 41.3845 MPa
    low:    41.3845 / (1.15 x 1.046 x 1.03) = 33.4019 MPa (34.4039 without 1.03)
    medium: 41.3845 / (1.15 x 1.138)        = 31.6226 MPa
    high:   41.3845 / (1.15 x 1.308)        = 27.5126 MPa
"""

import pytest

from digitalmodel.structural.analysis.wall_thickness import (
    DesignFactors, DesignLoads, PipeGeometry, PipeMaterial, SafetyClass, WallThicknessAnalyzer,
)
from digitalmodel.subsea.pipeline import pipeline_pressure as public

GEOMETRY = PipeGeometry(0.5, 0.02, fabrication_tolerance=0.0)
MATERIAL = PipeMaterial("X65", 448e6, 531e6)


def _analyzer(safety_class, **loads):
    return WallThicknessAnalyzer(
        GEOMETRY, MATERIAL, DesignLoads(**loads), DesignFactors(safety_class))


@pytest.mark.parametrize("safety_class, public_name, limit_mpa", [
    (SafetyClass.LOW, "low", 33.4019),
    (SafetyClass.MEDIUM, "normal", 31.6226),
    (SafetyClass.HIGH, "high", 27.5126),
])
def test_both_routes_match_the_hand_calculation_and_the_public_function(
    safety_class, public_name, limit_mpa,
):
    analyzer = _analyzer(safety_class, internal_pressure=30e6)
    reference = public.dnv_pressure_containment_check(
        30.0, 0.5, 0.02, public.PipeMaterial("X65", 448.0, 531.0), public_name)
    _, direct = analyzer.check_pressure_containment()
    strategy = analyzer.perform_analysis().details["pressure_containment"]
    for details in (direct, strategy):
        assert details["p_b_design"] / 1e6 == pytest.approx(limit_mpa, abs=1e-4)
        assert details["p_b_design"] / 1e6 == pytest.approx(reference["p_b_allowable"], rel=1e-12)
        assert details["utilisation"] == pytest.approx(reference["utilization"], rel=1e-12)


def test_low_class_pressure_between_the_old_and_new_limit_now_fails():
    """34.0 MPa: 34.0 / 34.4039 = 0.988 before, 34.0 / 33.4019 = 1.018 now."""
    result = _analyzer(SafetyClass.LOW, internal_pressure=34e6).perform_analysis()
    assert result.checks["pressure_containment"] == pytest.approx(1.0179, abs=1e-4)
    assert not result.is_safe


def test_combined_loading_keeps_the_factor_without_the_test():
    """Moment only: U = 1.15 x 1.04 x M / (SMYS (D - t)^2 t) = 1.196 / 2.064384 (MN m).

    Local buckling takes gamma_SC from the row for the other limit states
    (1.04, #5984), and the system pressure test factor 1.03 never applies.
    """
    utilisation, _ = _analyzer(SafetyClass.LOW, bending_moment=1e6).check_combined_loading()
    assert utilisation == pytest.approx(1.15 * 1.04 / 2.064384, rel=1e-12)
    assert utilisation == pytest.approx(0.579350, abs=1e-6)
