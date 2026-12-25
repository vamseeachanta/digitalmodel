"""Peak ground velocity and displacement of an accelerogram (#1182).

Expected values are closed-form integrals of synthetic records, not taken
from the implementation.
"""

from __future__ import annotations

import datetime
import math

import numpy as np
import pytest

from digitalmodel.seismic.peak_motion import peak_ground_motion


def test_constant_acceleration_gives_exact_kinematics():
    # a = 2 m/s² for 1 s from rest: v = a*t = 2 m/s, d = a*t²/2 = 1 m. The
    # trapezoidal rule is exact for constant and linear integrands.
    t = np.linspace(0.0, 1.0, 11)
    result = peak_ground_motion(t, np.full(t.size, 2.0))
    assert result.pga_m_s2 == 2.0
    assert result.pgv_m_s == pytest.approx(2.0, rel=1e-12)
    assert result.pgd_m == pytest.approx(1.0, rel=1e-12)


def test_one_sine_cycle_matches_closed_form():
    # a = A sin(w t) over one period T from rest: v = (A/w)(1 - cos w t) peaks
    # at t = T/2 with 2A/w; d = (A/w)(t - sin(w t)/w) peaks at t = T with
    # A*T/w. For A = 1 m/s², T = 1 s: PGV = 1/pi, PGD = 1/(2*pi).
    t = np.linspace(0.0, 1.0, 1001)
    omega = 2.0 * math.pi
    result = peak_ground_motion(t, np.sin(omega * t))
    assert result.pga_m_s2 == pytest.approx(1.0, rel=1e-6)
    assert result.pgv_m_s == pytest.approx(1.0 / math.pi, rel=1e-5)
    assert result.pgd_m == pytest.approx(1.0 / (2.0 * math.pi), rel=1e-5)


def test_peaks_are_absolute_values():
    t = np.linspace(0.0, 1.0, 11)
    result = peak_ground_motion(t, np.full(t.size, -2.0))
    assert (result.pga_m_s2, result.pgv_m_s) == (2.0, pytest.approx(2.0))
    assert result.pgd_m == pytest.approx(1.0)


def test_two_samples_and_peak_on_the_last_sample():
    # Linear ramp 0 -> 4 m/s² over 0.5 s: v = 4/0.5 * t²/2, v(0.5) = 1 m/s;
    # with two samples the trapezoid gives the same 1 m/s and d = 0.25 m.
    result = peak_ground_motion([0.0, 0.5], [0.0, 4.0])
    assert result.pga_m_s2 == 4.0
    assert result.pgv_m_s == pytest.approx(1.0)
    assert result.pgd_m == pytest.approx(0.25)


def test_peak_on_the_first_sample():
    # A single first-sample spike: v(0.1) = 0.5*3*0.1 = 0.15 m/s, constant after.
    t = np.linspace(0.0, 0.3, 4)
    result = peak_ground_motion(t, [3.0, 0.0, 0.0, 0.0])
    assert result.pga_m_s2 == 3.0
    assert result.pgv_m_s == pytest.approx(0.15)


def test_time_built_from_decimal_steps_and_nonuniform_spacing():
    # 0.1 s steps summed as callers build them, and an uneven step: constant
    # a = 1 m/s² still gives v = t_end, d = t_end²/2.
    t = np.concatenate([[0.0], np.cumsum([0.1] * 10)])
    result = peak_ground_motion(t, np.ones(t.size))
    assert result.pgv_m_s == pytest.approx(1.0, rel=1e-12)
    assert result.pgd_m == pytest.approx(0.5, rel=1e-12)
    uneven = peak_ground_motion([0.0, 0.1, 0.4, 1.0], [1.0, 1.0, 1.0, 1.0])
    assert uneven.pgd_m == pytest.approx(0.5, rel=1e-12)


def test_zero_record_and_int32_samples():
    zero = peak_ground_motion([0, 1, 2], np.zeros(3, dtype=np.int32))
    assert (zero.pga_m_s2, zero.pgv_m_s, zero.pgd_m) == (0.0, 0.0, 0.0)
    result = peak_ground_motion(
        np.arange(11, dtype=np.int32), np.full(11, 2, dtype=np.int32)
    )
    assert result.pgv_m_s == pytest.approx(20.0)
    assert result.pgd_m == pytest.approx(100.0)
    assert isinstance(result.pgd_m, float)


@pytest.mark.parametrize(
    "time, acc",
    [
        ([0.0, 1.0], [0.0, math.nan]),
        ([0.0, math.inf], [0.0, 1.0]),
        ([0.0, 1.0], [0.0]),
        ([0.0], [1.0]),
        ([], []),
        ([0.0, 0.0], [1.0, 1.0]),
        ([1.0, 0.0], [1.0, 1.0]),
        ([[0.0, 1.0]], [[0.0, 1.0]]),
        (None, [0.0, 1.0]),
        ([0.0, 1.0], None),
        ("0 1", [0.0, 1.0]),
        ([0.0, 1.0], ["a", "b"]),
    ],
)
def test_refuses_malformed_records(time, acc):
    with pytest.raises((TypeError, ValueError)):
        peak_ground_motion(time, acc)


@pytest.mark.parametrize(
    "bad",
    [
        [True, False],
        np.array([True, False]),
        [0.0, np.bool_(True)],
        [0.0, 1.0 + 1.0j],
        np.ma.masked_array([0.0, 1.0], mask=[False, True]),
        np.array([0, 1], dtype="timedelta64[s]"),
        [0.0, np.timedelta64(1, "s")],
        np.array(["2020-01-01", "2020-01-02"], dtype="datetime64[D]"),
        [0.0, datetime.timedelta(seconds=1)],
        [0.0, datetime.datetime(2020, 1, 1)],
    ],
)
@pytest.mark.parametrize("which", ["time", "acc"])
def test_refuses_non_real_entries_in_either_input(bad, which):
    good = [0.0, 1.0]
    args = (bad, good) if which == "time" else (good, bad)
    with pytest.raises((TypeError, ValueError)):
        peak_ground_motion(*args)
