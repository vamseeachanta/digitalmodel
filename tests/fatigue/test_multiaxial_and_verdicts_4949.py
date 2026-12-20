"""Out-of-plane stress and report verdicts (#4949)."""

import pytest

from digitalmodel.fatigue.fatigue_reporting import (
    FatigueCheckLocation,
    damage_barchart_data,
    generate_report,
    inspection_recommendations,
    report_to_markdown,
)
from digitalmodel.fatigue.multiaxial_fatigue import (
    StressState,
    findley_critical_plane,
    principal_stress_range,
    von_mises_equivalent,
)


@pytest.mark.parametrize("axis", ["sigma_x", "sigma_y", "sigma_z"])
def test_uniaxial_range_is_the_same_on_every_axis(axis):
    result = principal_stress_range(StressState(**{axis: 100.0}))
    assert result.equivalent_stress_range == pytest.approx(100.0)


@pytest.mark.parametrize("plane", ["tau_xy", "tau_xz", "tau_yz"])
def test_pure_shear_gives_plus_and_minus_tau_on_every_plane(plane):
    for method in (principal_stress_range, von_mises_equivalent):
        result = method(StressState(**{plane: 80.0}))
        assert (result.principal_1, result.principal_2) == pytest.approx((80.0, -80.0))


def test_combined_out_of_plane_shear_by_hand():
    # sigma_z = 60 with tau_xz = 40: 30 +/- sqrt(30^2 + 40^2) = 80 and -20.
    result = principal_stress_range(StressState(sigma_z=60.0, tau_xz=40.0))
    assert result.equivalent_stress_range == pytest.approx(80.0)
    assert result.principal_2 == pytest.approx(-20.0)
    assert result.critical_plane_angle is None


def test_findley_refuses_stress_it_does_not_search():
    with pytest.raises(ValueError, match="in-plane"):
        findley_critical_plane(StressState(sigma_z=100.0))


@pytest.mark.parametrize(
    "utilisation, verdict",
    [(0.0, "PASS"), (1.0, "PASS"), (1.7, "FAIL"), (float("inf"), "FAIL"),
     (float("nan"), "NOT_EVALUATED"), (None, "NOT_EVALUATED")],
)
def test_verdict_follows_the_utilisation(utilisation, verdict):
    assert FatigueCheckLocation(location_id="A", utilisation=utilisation).pass_fail == verdict


@pytest.mark.parametrize(
    "fields",
    [{"utilisation": 1.7, "pass_fail": "PASS"}, {"utilisation": -0.1}, {"pass_fail": "OK"}],
)
def test_contradicting_or_unknown_values_are_refused(fields):
    with pytest.raises(ValueError):
        FatigueCheckLocation(location_id="A", **fields)


def test_an_unevaluated_location_keeps_the_report_from_passing():
    good = FatigueCheckLocation(location_id="good", utilisation=0.3)
    blank = FatigueCheckLocation(location_id="blank")
    bad = FatigueCheckLocation(location_id="bad", utilisation=1.7)

    report = generate_report([good, blank])
    assert report.summary["overall_status"] == "NOT_EVALUATED"
    assert report.summary["not_evaluated_count"] == 1
    assert report.summary["fail_count"] == 0
    assert "| not evaluated |" in report_to_markdown(report)
    assert damage_barchart_data(report)["colors"] == ["green", "grey"]
    assert generate_report([good]).summary["overall_status"] == "PASS"
    assert generate_report([good, blank, bad]).summary["overall_status"] == "FAIL"
    assert generate_report([blank]).summary["max_utilisation"] is None

    first = inspection_recommendations([good, blank])[0]
    assert (first["location_id"], first["interval_years"]) == ("blank", None)
