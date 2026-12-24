"""SNCurve Basquin uses the alternating stress, half the range (#6143).

Basquin (1910): S_a = sigma_f * (2N)^b, with S_a = range / 2 (Dowling,
Mechanical Behavior of Materials, 4th ed., 2013, Sec. 9.7). So
N = 0.5 * (S / (2 sigma_f))^(1/b) and the inverse range is
S = 2 sigma_f (2N)^b. Hand value for range 500 MPa, sigma_f 1000 MPa,
b -0.1: S_a = 250, 2N = 0.25^-10 = 1,048,576, N = 524,288.
"""

import numpy as np
import pytest

from digitalmodel.signal_processing.signal_analysis.fatigue.curves import SNCurve
from digitalmodel.signal_processing.signal_analysis.fatigue.damage import (
    FatigueDamageCalculator,
)

PARAMS = {"sigma_f": 1000.0, "b": -0.1}


def _curve():
    return SNCurve("basquin", **PARAMS)


def test_allowable_cycles_use_half_the_range():
    assert float(_curve().get_allowable_cycles(500.0)) == pytest.approx(
        524288.0, rel=1e-12, abs=0
    )


def test_stress_range_is_twice_the_amplitude():
    assert float(_curve().get_stress_range(524288.0)) == pytest.approx(
        500.0, rel=1e-12, abs=0
    )


def test_range_equal_to_two_sigma_f_is_one_reversal():
    # S_a = sigma_f means 2N = 1, so N = 0.5; old code gave 0.5 * 2^10 = 512.
    assert float(_curve().get_allowable_cycles(2000.0)) == pytest.approx(
        0.5, rel=1e-12, abs=0
    )


@pytest.mark.parametrize("n_cycles", [1.0e3, 1.0e6, 1.0e8])
def test_round_trip_range_to_cycles(n_cycles):
    curve = _curve()
    stress_range = curve.get_stress_range(n_cycles)
    assert float(curve.get_allowable_cycles(stress_range)) == pytest.approx(
        n_cycles, rel=1e-12, abs=0
    )


def test_agrees_with_damage_calculator_basquin():
    # FatigueDamageCalculator already takes S_a = range / 2 (#6072).
    ranges = np.array([100.0, 250.0, 500.0, 1000.0])
    from_curve = _curve().get_allowable_cycles(ranges)
    calc = FatigueDamageCalculator()
    from_damage = [
        calc._calculate_allowable_cycles(s, {"type": "basquin", **PARAMS})
        for s in ranges
    ]
    np.testing.assert_allclose(from_curve, from_damage, rtol=1e-12, atol=0)


@pytest.mark.parametrize("dtype", [np.int32, np.int64, np.float32])
def test_numpy_numeric_types_give_hand_values(dtype):
    curve = _curve()
    n = curve.get_allowable_cycles(np.array([500, 250], dtype=dtype))
    np.testing.assert_allclose(n, [524288.0, 536870912.0], rtol=1e-6, atol=0)
    s = curve.get_stress_range(np.array([524288], dtype=dtype))
    np.testing.assert_allclose(s, [500.0], rtol=1e-12, atol=0)


def test_nan_stays_nan_and_does_not_poison_other_entries():
    curve = _curve()
    n = curve.get_allowable_cycles(np.array([np.nan, 500.0]))
    assert np.isnan(n[0])
    assert n[1] == pytest.approx(524288.0, rel=1e-12, abs=0)
    s = curve.get_stress_range(np.array([np.nan, 524288.0]))
    assert np.isnan(s[0])
    assert s[1] == pytest.approx(500.0, rel=1e-12, abs=0)


def test_empty_input_gives_empty_output():
    curve = _curve()
    assert curve.get_allowable_cycles(np.array([])).shape == (0,)
    assert curve.get_stress_range(np.array([])).shape == (0,)


def test_plot_curve_reports_ranges_not_amplitudes():
    n, s = _curve().plot_curve(n_min=1.0e3, n_max=1.0e8)
    np.testing.assert_allclose(s, 2.0 * 1000.0 * (2.0 * n) ** -0.1, rtol=1e-12)
