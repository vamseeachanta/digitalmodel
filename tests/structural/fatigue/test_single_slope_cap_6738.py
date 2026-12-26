"""Issue #6738: the single-slope cycle cap and its inverse agree.

``cutoff_cycles`` is a cycle cap: N(S) = min(A S^-m, cutoff_cycles) above the
fatigue limit and infinite at or below it. ``get_stress_range(N)`` returns the
largest stress range whose allowable life is at least N. Curve under test:
A = 1e12, m = 3, cap 1e7, so the cap stress is (1e12 / 1e7)^(1/3) = 46.416 MPa
(the issue text gives 464.159 MPa, which is (1e12 / 1e4)^(1/3)).
"""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.structural.fatigue.sn_curves import PowerLawSNCurve

CAP_STRESS = 46.4158883361278  # (1e12 / 1e7) ** (1/3), by hand


@pytest.fixture
def capped():
    return PowerLawSNCurve(name="t", A=1e12, m=3)


def test_cap_stress_by_hand():
    assert (1e12 / 1e7) ** (1 / 3) == pytest.approx(CAP_STRESS, rel=1e-12)


def test_forward_cap_unchanged(capped):
    assert capped.get_allowable_cycles(10.0) == 1e7
    assert capped.get_allowable_cycles(100.0) == pytest.approx(1e6, rel=1e-12)


def test_inverse_above_cap_returns_fatigue_limit(capped):
    # Life 1e9 exceeds the 1e7 cap; only ranges at or below the fatigue
    # limit (0 MPa) reach it.
    assert capped.get_stress_range(1e9) == 0.0
    assert capped.get_allowable_cycles(capped.get_stress_range(1e9)) >= 1e9


def test_inverse_at_and_below_cap(capped):
    assert capped.get_stress_range(1e7) == pytest.approx(CAP_STRESS, rel=1e-12)
    assert capped.get_stress_range(1e6) == pytest.approx(100.0, rel=1e-12)


@pytest.mark.parametrize("n", np.logspace(3, 10, 29))
def test_inverse_is_largest_range_with_that_life(capped, n):
    s = capped.get_stress_range(n)
    assert capped.get_allowable_cycles(s) >= n * (1 - 1e-12)
    if s > 0:
        assert capped.get_allowable_cycles(s * (1 + 1e-9)) < n


def test_fatigue_limit_below_cap_stress():
    curve = PowerLawSNCurve(name="t", A=1e12, m=3, fatigue_limit=20.0)
    np.testing.assert_array_equal(curve.get_stress_range(np.array([2e7, np.inf])), [20.0, 20.0])
    assert curve.get_allowable_cycles(30.0) == 1e7


def test_uncapped_curve_unchanged():
    curve = PowerLawSNCurve(name="t", A=1e12, m=3, cutoff_cycles=math.inf)
    assert curve.get_stress_range(1e9) == pytest.approx(10.0, rel=1e-12)


def test_integer_and_array_inputs(capped):
    out = capped.get_stress_range(np.array([1_000_000, 1_000_000_000], dtype=np.int64))
    np.testing.assert_allclose(out, [100.0, 0.0], rtol=1e-12)
    assert capped.get_stress_range(np.int32(1_000_000)) == pytest.approx(100.0, rel=1e-12)
    assert capped.get_stress_range([1e6, np.inf]) == pytest.approx([100.0, 0.0])


def test_missing_count_gives_nan(capped):
    # NaN marks a missing count and stays NaN, as for the two-slope branch.
    assert math.isnan(capped.get_stress_range(math.nan))
    out = capped.get_stress_range(np.array([1e6, np.nan, 1e9]))
    np.testing.assert_allclose(out, [100.0, np.nan, 0.0], rtol=1e-12)


def test_plot_points_drop_zero_ranges(capped):
    from digitalmodel.structural.fatigue.sn_curves import plot_sn_curve

    cycles, stress = plot_sn_curve(capped, cycles_range=(1e3, 1e9), n_points=7)
    np.testing.assert_allclose(cycles, [1e3, 1e4, 1e5, 1e6, 1e7])
    assert np.all(stress > 0)


@pytest.mark.parametrize(
    "bad",
    [
        -math.inf, 0.0, -1e6, np.array([1e6, 0]),
        True, np.bool_(True), np.array([True, False]), [1e6, False], None, [1e6, None],
        1e6 + 0j, np.array([1e6 + 1j]), np.timedelta64(5, "s"),
        datetime.timedelta(seconds=5), np.datetime64("2026-01-01"),
        np.ma.masked_array([1e6, 2e6], mask=[False, True]), "1e6", "abc",
    ],
)
def test_refuses_inputs_outside_domain(capped, bad):
    with pytest.raises((TypeError, ValueError)):
        capped.get_stress_range(bad)


def test_equivalent_range_past_cap_is_cap_stress(capped):
    from digitalmodel.structural.fatigue.frequency_domain import _equivalent_range

    # Damage one part in 1e12 below rate / cap: life rounds just past the cap.
    stress, _ = _equivalent_range(capped, 1.0, (1 / 1e7) * (1 - 1e-12))
    assert stress == pytest.approx(CAP_STRESS, rel=1e-9)


def test_design_code_chart_drops_zero_ranges():
    import json

    from digitalmodel.structural.fatigue.design_code_report import DesignCodeReport

    payload = {
        "total_damage": 0.24, "dff": 3.0, "design_life_years": 20.0,
        "curve_class": "D", "A": 1e12, "m": 3.0, "fatigue_limit": 0.0,
        "histogram": [{"range": 45.0, "count": 2.0e6}],
    }
    report = DesignCodeReport(standard="DNV-RP-C203", result=payload)
    line = json.loads(report._sn_chart_json())["data"][0]
    assert max(line["x"]) <= 1e7 and min(line["y"]) > 0


def test_comparison_points_drop_zero_ranges(capped):
    from digitalmodel.structural.fatigue.sn_comparison_report import _curve_points

    n, s = _curve_points(capped, 1e3, 1e9, 7)
    np.testing.assert_allclose(n, [1e3, 1e4, 1e5, 1e6, 1e7])
    assert np.all(s > 0)


def test_equivalent_range_on_threshold_with_fatigue_limit_below_cap():
    """Second read, point 2: damage == rate / cap with a fatigue limit of 20.

    rate / (rate / 1e7) rounds to 10000000.000000002, one ulp past the cap.
    In exact arithmetic the life is the cap, so the inverse is the cap stress
    (1e12 / 1e7) ** (1/3) = 46.416 MPa and the life is attained, not the
    20 MPa fatigue limit.
    """
    from digitalmodel.structural.fatigue.frequency_domain import _equivalent_range

    curve = PowerLawSNCurve("f", 1e12, 3, fatigue_limit=20.0)
    rate, damage = 0.0782820705176294, 7.82820705176294e-09
    assert damage == rate / 1e7
    assert rate / damage > 1e7  # the rounding this test pins
    stress, attained = _equivalent_range(curve, rate, damage)
    assert stress == pytest.approx(CAP_STRESS, rel=1e-12)
    assert attained is True
    # Clearly below rate / cap the life is past the cap: the limit, unattained.
    stress, attained = _equivalent_range(curve, rate, damage * 0.5)
    assert (stress, attained) == (20.0, False)
