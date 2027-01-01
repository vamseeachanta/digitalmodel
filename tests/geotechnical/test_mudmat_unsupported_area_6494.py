"""Unsupported bottom-area fraction for a bottom-founded barge (issue #6494, group D).

The 20 % unsupported share and its attribution to ABS 2/22 are assumed.
Pending verification of the clause, these synthetic cases follow the
calculator's assumption that the share applies to the effective area
after the eccentricity correction.
"""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.geotechnical.mudmat import (
    ABS_DATA_CENTER_BARGE_UNSUPPORTED_FRACTION,
    mudmat_bearing_capacity,
)


def calculate(**overrides):
    inputs = dict(
        width_b_m=3.0,
        length_l_m=4.0,
        embedment_depth_m=0.0,
        condition="undrained",
        submerged_unit_weight_kn_m3=8.0,
        vertical_load_kn=800.0,
        undrained_shear_strength_kpa=25.0,
    )
    return mudmat_bearing_capacity(**(inputs | overrides))


def test_assumed_unsupported_fraction():
    assert ABS_DATA_CENTER_BARGE_UNSUPPORTED_FRACTION == 0.20
    doc = " ".join(mudmat_bearing_capacity.__doc__.split())
    assert "ABS 2/22 is assumed" in doc
    assert "calculator assumes the share applies to the effective area" in doc


def test_undrained_capacity_on_supported_area_by_hand():
    # Hand check: B = 3, L = 4, A' = 12 m2, supported 0.8 * 12 = 9.6 m2.
    # phi = 0: Nc = 2 + pi, sc = 1 + 0.2 * 3/4 = 1.15, dc = 1 (D = 0), ic = 1.
    # q_ult = 25 * 5.14159 * 1.15 = 147.8208 kPa; Q = 147.8208 * 9.6 = 1419.08 kN.
    # Sliding = su * A_supported = 25 * 9.6 = 240 kN.
    r = calculate(unsupported_area_fraction=0.20)
    q_ult = 25.0 * (2.0 + math.pi) * 1.15
    assert r.q_ult_kpa == pytest.approx(q_ult)
    assert r.effective_area_m2 == pytest.approx(12.0)
    assert r.supported_area_m2 == pytest.approx(9.6)
    assert r.unsupported_area_fraction == 0.20
    assert r.vertical_capacity_kn == pytest.approx(q_ult * 9.6)
    assert r.vertical_capacity_kn == pytest.approx(1419.08, abs=0.01)
    assert r.sliding_capacity_kn == pytest.approx(240.0)
    assert any("2/22" in note and "assumed" in note for note in r.notes)


def test_default_fraction_leaves_results_unchanged():
    base = calculate()
    assert base.supported_area_m2 == base.effective_area_m2 == pytest.approx(12.0)
    assert base.unsupported_area_fraction == 0.0
    assert base.vertical_capacity_kn == pytest.approx(25.0 * (2.0 + math.pi) * 1.15 * 12.0)


def test_undrained_inclination_uses_supported_area():
    # H / (A_s * su) = 120 / (9.6 * 25) = 0.5; ic = 0.5 + 0.5 * sqrt(0.5).
    r = calculate(unsupported_area_fraction=0.20, horizontal_load_kn=120.0)
    assert r.inclination_factors["ic"] == pytest.approx(0.5 + 0.5 * math.sqrt(0.5))


def test_drained_sliding_and_inclination_use_supported_area():
    # delta = phi = 30 deg, c' = 5 kPa, A_s = 9.6 m2:
    # sliding = 800 tan30 + 5 * 9.6 = 461.88 + 48 = 509.88 kN.
    # iq = (1 - 0.5 * 100 / (800 + 9.6 * 5 / tan30)) ** 5.
    r = calculate(
        condition="drained",
        friction_angle_deg=30.0,
        effective_cohesion_kpa=5.0,
        horizontal_load_kn=100.0,
        unsupported_area_fraction=0.20,
    )
    tan30 = math.tan(math.radians(30.0))
    assert r.sliding_capacity_kn == pytest.approx(800.0 * tan30 + 48.0)
    iq = (1.0 - 0.5 * 100.0 / (800.0 + 9.6 * 5.0 / tan30)) ** 5
    assert r.inclination_factors["iq"] == pytest.approx(iq)
    assert r.vertical_capacity_kn == pytest.approx(r.q_ult_kpa * 9.6)


def test_drained_zero_cohesion_pressure_unchanged_by_fraction():
    # Second reader round 3, point 2. c' = 0: the inclination denominator is
    # V + A_s c' cot(phi') = V, so iq = (1 - 0.5 H / V) ** 5 whatever A_s is.
    # q_ult 72.694634 kPa at share 0 and 0.20; capacity 72.694634 * 12 =
    # 872.335603 kN and 72.694634 * 9.6 = 697.868482 kN.
    rows = [calculate(condition="drained", friction_angle_deg=30.0,
                      horizontal_load_kn=120.0, unsupported_area_fraction=u)
            for u in (0.0, 0.20)]
    assert rows[0].q_ult_kpa == pytest.approx(72.694634, abs=1e-6)
    assert rows[1].q_ult_kpa == rows[0].q_ult_kpa
    assert rows[0].vertical_capacity_kn == pytest.approx(872.335603, abs=1e-6)
    assert rows[1].vertical_capacity_kn == pytest.approx(697.868482, abs=1e-6)
    # The docstring says q_ult *can* fall, not that it always falls.
    doc = mudmat_bearing_capacity.__doc__
    assert "q_ult can fall" in doc and "q_ult falls under" not in doc
    assert "c' = 0" in doc


def test_fraction_applies_after_eccentricity():
    # e = 300 / 800 = 0.375 m, B' = 3 - 0.75 = 2.25, A' = 9.0, A_s = 7.2 m2.
    r = calculate(moment_knm=300.0, unsupported_area_fraction=0.20)
    assert r.effective_area_m2 == pytest.approx(9.0)
    assert r.supported_area_m2 == pytest.approx(7.2)


def test_fraction_applies_after_two_way_eccentricity():
    # Main's moment_other_axis_knm (#7365) and the fraction work together.
    # e_B = 300 / 800 = 0.375 m, B' = 3 - 0.75 = 2.25 m;
    # e_L = 200 / 800 = 0.25 m, L' = 4 - 0.5 = 3.5 m;
    # A' = 2.25 * 3.5 = 7.875 m2, A_s = 0.8 * 7.875 = 6.3 m2.
    # sc = 1 + 0.2 * 2.25 / 3.5 = 1.128571; q_ult = 25 * 5.141593 * 1.128571
    # = 145.0664 kPa; Q = 145.0664 * 6.3 = 913.918 kN; sliding = 25 * 6.3 = 157.5 kN.
    r = calculate(
        moment_knm=300.0, moment_other_axis_knm=200.0, unsupported_area_fraction=0.20
    )
    assert r.effective_width_m == pytest.approx(2.25)
    assert r.effective_length_m == pytest.approx(3.5)
    assert r.effective_area_m2 == pytest.approx(7.875)
    assert r.supported_area_m2 == pytest.approx(6.3)
    assert r.q_ult_kpa == pytest.approx(145.0664, abs=1e-4)
    assert r.vertical_capacity_kn == pytest.approx(913.918, abs=1e-3)
    assert r.sliding_capacity_kn == pytest.approx(157.5)


@pytest.mark.parametrize("value", [0, np.int32(0), np.float64(0.2), np.int64(0)])
def test_numpy_and_integer_fractions_are_accepted(value):
    r = calculate(unsupported_area_fraction=value)
    assert r.supported_area_m2 == pytest.approx(12.0 * (1.0 - float(value)))


@pytest.mark.parametrize("value", [1.0, 1.2, -0.1, math.nan, math.inf, -math.inf])
def test_fraction_outside_zero_to_one_is_refused(value):
    with pytest.raises(ValueError, match="unsupported_area_fraction must be"):
        calculate(unsupported_area_fraction=value)


@pytest.mark.parametrize(
    "value",
    [
        True,
        np.True_,
        None,
        0.2 + 0j,
        "0.2",
        datetime.timedelta(0),
        datetime.datetime(2026, 1, 1),
    ],
)
def test_non_real_fraction_is_refused(value):
    with pytest.raises(TypeError, match="unsupported_area_fraction must be a real scalar"):
        calculate(unsupported_area_fraction=value)


def test_masked_fraction_is_refused():
    with pytest.raises(TypeError, match="unsupported_area_fraction must be a real scalar"):
        calculate(unsupported_area_fraction=np.ma.masked)


@pytest.mark.parametrize("value", [np.True_, np.False_])
def test_numpy_boolean_numeric_inputs_are_refused(value):
    # math.isfinite accepts NumPy booleans; the existing finite-input check missed them.
    with pytest.raises(ValueError, match="width_b_m"):
        calculate(width_b_m=value)
