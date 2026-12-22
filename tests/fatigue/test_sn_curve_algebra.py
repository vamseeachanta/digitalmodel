"""Checks of the S-N curve algebra against DNV-RP-C203 (2011) Table 2-1 values."""
import math

import pytest

from digitalmodel.fatigue import sn_curve_algebra as SN


def test_knee_of_curve_d_in_air():
    # curve D in air: log a1 12.164, m1 3, log a2 15.606, m2 5
    n0, s0 = SN.two_slope_knee(12.164, 3.0, 15.606, 5.0)
    assert math.log10(s0) == pytest.approx((15.606 - 12.164) / 2)
    assert math.log10(n0) == pytest.approx((5 * 12.164 - 3 * 15.606) / 2)
    assert n0 == pytest.approx(1.0023e7, rel=1e-4)
    assert s0 == pytest.approx(52.60, rel=1e-3)


def test_segments_and_two_slope_stress():
    assert SN.segment_cycles(12.164, 3.0, 100.0) == pytest.approx(10 ** (12.164 - 6))
    assert SN.segment_stress(12.164, 3.0, 10 ** 6.164) == pytest.approx(100.0)
    n0, s0 = SN.two_slope_knee(12.164, 3.0, 15.606, 5.0)
    assert SN.two_slope_stress(1e6, 12.164, 3.0, 15.606, 5.0) == pytest.approx(SN.segment_stress(12.164, 3.0, 1e6))
    assert SN.two_slope_stress(1e8, 12.164, 3.0, 15.606, 5.0) == pytest.approx(SN.segment_stress(15.606, 5.0, 1e8))
    assert SN.two_slope_stress(1e8, 12.164, 3.0) == pytest.approx(SN.segment_stress(12.164, 3.0, 1e8))


def test_intercept_shifts():
    assert SN.design_log_a(12.6, 0.2) == pytest.approx(12.2)
    # BS 7608 class D: m + 2 beyond 1e7 cycles (docstring example)
    assert SN.continuation_log_a(12.18, 3.0, 5.0, 1e7) == pytest.approx(12.18 + 2 * (5.18 / 3))
    # the knee stress itself: 10^((12.18 - 7)/3) = 53.29257 MPa (not 53.33), and the
    # continued segment meets the first there
    log_a2 = SN.continuation_log_a(12.18, 3.0, 5.0, 1e7)
    assert log_a2 == pytest.approx(15.63333, abs=1e-5)
    s0 = SN.segment_stress(12.18, 3.0, 1e7)
    assert s0 == pytest.approx(53.29257, abs=1e-5)
    assert SN.segment_cycles(log_a2, 5.0, s0) == pytest.approx(1e7, rel=1e-12)
    n0, s_knee = SN.two_slope_knee(12.18, 3.0, log_a2, 5.0)
    assert (n0, s_knee) == pytest.approx((1e7, s0), rel=1e-12)
    assert SN.shifted_log_a(12.0, 3.0, 2.0, 10.0) == pytest.approx(12.0 - 3 * math.log10(2) - 1)


def test_thickness_and_bending_factors():
    assert SN.thickness_factor(20.0) == 1.0
    assert SN.thickness_factor(50.0) == pytest.approx(2 ** 0.25)
    assert SN.thickness_factor(64.0, 16.0, 0.5) == pytest.approx(2.0)
    assert SN.dnv_t_curve_thickness_exponent(5.0) == 0.25
    assert SN.dnv_t_curve_thickness_exponent(12.0) == 0.30
    assert SN.bending_stress_factor(450.0, 500.0) == pytest.approx(0.9)
