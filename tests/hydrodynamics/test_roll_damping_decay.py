"""Full-cycle roll decay against a published trace and independent oscillators."""

import math

import numpy as np
import pytest
from scipy.integrate import solve_ivp

from digitalmodel.hydrodynamics.roll_damping_components import equivalent_linear_damping
from digitalmodel.hydrodynamics.roll_damping_decay import (
    fit_decay_peaks,
    fit_roll_decay,
)


def test_kim_box_model_k11001():
    """Kim, Kim & Ha (2015), Fig. 7(b) p. 465, Tables 4 and 8 pp. 466, 469.

    First eight positive crests after release, read from the figure above
    2.8 deg (roughly 0.18 deg/pixel). Use the reported period and unit
    effective inertia to compare normalized coefficients. The authors
    averaged three peak conventions over the record. Allow 10% for the
    plot reading and the shorter, single-side fit.
    """
    peaks = np.radians([8.35, 6.97, 5.87, 5.05, 4.31, 3.76, 3.30, 2.94])
    period = 1.21
    fit = fit_decay_peaks(np.arange(len(peaks)) * period, peaks, effective_inertia=1)
    assert len(fit.cycles) == 7
    assert fit.cycles[0].log_decrement == pytest.approx(math.log(8.35 / 6.97))
    assert fit.cycles[0].amplitude_rad == pytest.approx(math.radians(7.66))
    # Table 4, r and s (/degree), converted by eqs. 16a,b on p. 468.
    assert fit.b1 == pytest.approx(4 * math.pi * 0.01435 / period, rel=0.10)
    assert fit.b2 == pytest.approx(3 * math.pi / 4 * 0.00210 * 180 / math.pi, rel=0.10)
    omega = math.tau / period
    for deg, expected_pct in [(5, 2.483), (10, 3.530)]:
        beq = fit.equivalent_linear_damping(omega, math.radians(deg))
        assert 100 * beq / (2 * omega) == pytest.approx(expected_pct, rel=0.10)


def test_quadratic_equivalence_against_kim_table_9():
    """K21001, Tables 5 and 9, pp. 467, 469, at unit effective inertia."""
    omega = math.tau / 1.24
    b1 = 2 * omega * 0.01641
    b2 = 3 * math.pi / 4 * math.degrees(0.00459)
    for angle, percent in [(5, 3.937), (10, 6.233), (15, 8.528)]:
        damping = equivalent_linear_damping(b1, b2, 0.0, omega, math.radians(angle))
        # r and s were rounded to five decimal places.
        assert 100 * damping / (2 * omega) == pytest.approx(percent, abs=0.008)


@pytest.mark.parametrize("dt", [0.015, 0.36])
def test_sampled_free_decay_recovers_both_coefficients(dt):
    """Numerically integrate the nonlinear moment itself without linearising."""
    inertia, b1, b2 = 30.0, 1.2, 8.0

    def oscillator(_, y):
        angle, rate = y
        return rate, -angle - (b1 + b2 * abs(rate)) * rate / inertia

    t = np.arange(0, 90, dt)
    phi = solve_ivp(
        oscillator, (0, t[-1]), (0.2, 0.0), t_eval=t, rtol=1e-10, atol=1e-12
    ).y[0]
    fit = fit_roll_decay(t, phi + 0.03, inertia, equilibrium_rad=0.03)
    assert fit.b1 == pytest.approx(b1, rel=0.01)
    assert fit.b2 == pytest.approx(b2, rel=0.02)
    assert len(fit.cycles) >= 10
    for cycle in fit.cycles:
        assert cycle.period_s == pytest.approx(math.tau, rel=0.005)
        assert cycle.log_decrement > 0


def test_full_cycles_with_uneven_sampling_and_linear_decay():
    # One crest per positive excursion even when a crest is flat.
    time = [0, 1, 1.01, 2, 3, 5, 6, 7, 9, 10, 11]
    roll = [0, 0.16, 0.16, 0, -0.11, 0.08, 0, -0.06, 0.04, 0, -0.03]
    fit = fit_roll_decay(time, roll, effective_inertia=10)
    assert len(fit.cycles) == 2
    assert fit.b1 == pytest.approx(5 * math.log(2), rel=0.005)
    assert fit.b2 == pytest.approx(0.0, abs=0.1)


@pytest.mark.parametrize(
    "times, angles, inertia",
    [
        ([0, 1], [0.2, 0.1], 1),
        ([0, 1, 2], [0.2, 0.1], 1),
        ([0, 1, 1], [0.2, 0.1, 0.05], 1),
        ([0, 1, 2], [0.2, 0.1, 0.05], 0),
        ([0, 1, 2], [0.2, 0.1, 0.11], 1),
        ([0, 1, 2], [0.2, 0.1, 0], 1),
        ([0, 1, 2], [0.2, 0.1, float("nan")], 1),
        ([0, 1, 2], [0.2, 0.2, 0.2], 1),
        ([0, 2, 3], [0.2, 0.1, 0.05], 1),  # identical mean angular speeds
    ],
)
def test_invalid_or_unidentifiable_peaks(times, angles, inertia):
    with pytest.raises(ValueError):
        fit_decay_peaks(times, angles, inertia)


def test_no_complete_cycles_in_sampled_record():
    with pytest.raises(ValueError, match="peak"):
        fit_roll_decay([0, 1, 2, 3, 4, 5], [0.1, 0.2, 0.1, 0.15, 0.1, 0], 50)


@pytest.mark.parametrize("noise_rad", [0.00005, 0.0002, 0.0005])
def test_fine_sampled_noisy_decay_recovers_coefficients(noise_rad):
    inertia, b1, b2 = 30.0, 1.2, 8.0

    def oscillator(_, y):
        angle, rate = y
        return rate, -angle - (b1 + b2 * abs(rate)) * rate / inertia

    time = np.arange(0, 90, 0.01)
    roll = solve_ivp(
        oscillator, (0, time[-1]), (0.2, 0.0), t_eval=time,
        rtol=1e-10, atol=1e-12,
    ).y[0]
    for seed in range(20):
        noisy = roll + np.random.default_rng(seed).normal(0, noise_rad, len(time))
        fit = fit_roll_decay(time, noisy, inertia)
        assert fit.b1 == pytest.approx(b1, rel=0.25), seed
        assert fit.b2 == pytest.approx(b2, rel=0.25), seed
        assert len(fit.cycles) == 13
        assert all(abs(c.period_s / math.tau - 1) < 0.05 for c in fit.cycles)


@pytest.mark.parametrize("fraction_before_crest", [0.05, 0.10])
def test_truncated_noisy_decay_discards_unfinished_last_excursion(fraction_before_crest):
    inertia, b1, b2 = 30.0, 1.2, 8.0

    def oscillator(_, y):
        angle, rate = y
        return rate, -angle - (b1 + b2 * abs(rate)) * rate / inertia

    # Stop before the sixth crest, counting the release, while roll is rising.
    time = np.arange(0, (5 - fraction_before_crest) * math.tau, 0.01)
    roll = solve_ivp(
        oscillator, (0, time[-1]), (0.2, 0.0), t_eval=time,
        rtol=1e-10, atol=1e-12,
    ).y[0]
    for seed in range(20):
        noisy = roll + np.random.default_rng(seed).normal(0, 0.0005, len(time))
        fit = fit_roll_decay(time, noisy, inertia)
        assert fit.b1 == pytest.approx(b1, rel=0.25), seed
        assert fit.b2 == pytest.approx(b2, rel=0.25), seed
        assert len(fit.cycles) == 3, seed
        assert all(abs(c.period_s / math.tau - 1) < 0.05 for c in fit.cycles), seed


def test_sampled_record_rejects_a_missing_excursion():
    time = np.arange(0, 48, 0.01)
    roll = 0.2 * np.exp(-time / 40) * np.cos(math.tau * time / 8)
    roll[(time > 14) & (time < 18)] = -0.001
    with pytest.raises(ValueError, match="cycle periods"):
        fit_roll_decay(time, roll, 30)


@pytest.mark.parametrize("band", [-0.001, 0, float("nan"), float("inf")])
def test_invalid_hysteresis_band(band):
    with pytest.raises(ValueError, match="hysteresis_rad"):
        fit_roll_decay([0, 1, 2], [0.1, -0.1, 0.05], 30, hysteresis_rad=band)


def test_explicit_hysteresis_band_and_equilibrium():
    time = np.arange(13)
    roll = np.array([0, .2, 0, -.1, 0, .1, 0, -.06, 0, .05, 0, -.03, 0])
    fit = fit_roll_decay(time, roll + 0.03, 10, equilibrium_rad=0.03,
                         hysteresis_rad=0.01)
    assert len(fit.cycles) == 2
    assert fit.b1 == pytest.approx(5 * math.log(2))
    assert fit.b2 == pytest.approx(0, abs=1e-12)
    with pytest.raises(ValueError, match="peak"):
        fit_roll_decay(time, roll, 10, hysteresis_rad=1)


@pytest.mark.parametrize("times", [[0, 8, 24, 32], [0, 8, 9, 17], [0, 8, 17.7, 25.7]])
def test_peak_fit_rejects_inconsistent_cycle_periods(times):
    with pytest.raises(ValueError, match="cycle periods.*20%.*median"):
        fit_decay_peaks(times, [0.2, 0.15, 0.11, 0.08], 30)


def test_peak_fit_accepts_small_period_variation():
    fit = fit_decay_peaks([0, 8, 17.5, 25.5], [0.2, 0.15, 0.11, 0.08], 30)
    assert [c.period_s for c in fit.cycles] == [8, 9.5, 8]


def test_large_integer_inertia_linear_decay():
    fit = fit_decay_peaks([0, 10, 20], [.2, .1, .05], np.int32(1_500_000_000))
    assert fit.b1 == pytest.approx(2 * 1_500_000_000 * math.log(2) / 10)


def test_crest_window_includes_boundary_at_any_origin():
    t = np.arange(0, 40, .4)
    x = .15 * np.exp(-.01 * t) * np.sin(math.tau * t / 10)
    for origin in (0, 1000):
        fit = fit_roll_decay(t + origin, x, 100)
        assert fit.b1 == pytest.approx(2 * 100 * .01)
        assert fit.b2 == pytest.approx(0, abs=1e-9)


@pytest.mark.parametrize("peaks,inertia", [
    (np.ma.array([.2, .12, .05], mask=[0, 1, 0]), 30),
    ([10, 8, 6.6, 5.5], 100),
    ([.2, .1, .05], True),
])
def test_missing_or_impossible_decay_data(peaks, inertia):
    with pytest.raises(ValueError):
        fit_decay_peaks(np.arange(len(peaks)) * 10, peaks, inertia)
