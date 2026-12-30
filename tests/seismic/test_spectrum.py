"""Elastic response spectrum and intensity measures (#1182), closed-form checks.

All records are synthetic signals in SI units; the
expected values use analytical checks or independent numerical refinement.
"""

from __future__ import annotations

import datetime
import math

import numpy as np
import pytest

from digitalmodel.seismic.sdof import integrate_sdof
from digitalmodel.seismic.spectrum import (
    HOUSNER_PERIODS_S,
    STANDARD_GRAVITY_M_S2,
    elastic_response_spectrum,
    housner_spectrum_intensity,
    intensity_measures,
)


def _harmonic(period, amplitude, duration, dt):
    t = np.arange(0.0, duration + 0.5 * dt, dt)
    return t, amplitude * np.sin(2.0 * np.pi / period * t)


def test_resonant_steady_state_matches_dynamic_amplification():
    # Steady state at resonance: |u| = A / (w² * 2*zeta) (Chopra 2012, Section 3.2,
    # frequency ratio 1). Transient decays as exp(-zeta*w*t); 60 s gives e^-18.8.
    period, zeta, amplitude = 1.0, 0.05, 1.0
    t, ag = _harmonic(period, amplitude, 60.0, 0.002)
    spectrum = elastic_response_spectrum(t, ag, [period], damping_ratio=zeta)
    omega = 2.0 * math.pi / period
    expected = amplitude / (omega**2 * 2.0 * zeta)
    assert spectrum.sd_m[0] == pytest.approx(expected, rel=0.01)
    assert spectrum.psa_m_s2[0] == pytest.approx(amplitude / (2.0 * zeta), rel=0.01)
    assert spectrum.psv_m_s[0] == pytest.approx(omega * spectrum.sd_m[0])


def test_rigid_oscillator_psa_tends_to_pga():
    # A stiff oscillator (T much shorter than the 2 s excitation) follows the
    # ground: absolute acceleration -> ag, so SA and PSA -> PGA.
    t, ag = _harmonic(2.0, 3.0, 10.0, 0.001)
    spectrum = elastic_response_spectrum(t, ag, [0.02], damping_ratio=0.05)
    assert spectrum.sa_m_s2[0] == pytest.approx(3.0, rel=0.01)
    assert spectrum.psa_m_s2[0] == pytest.approx(3.0, rel=0.01)


def test_spectrum_equals_direct_integration_at_each_period():
    rng = np.random.default_rng(1182)
    t = np.arange(0.0, 5.0, 0.01)
    ag = rng.normal(0.0, 1.0, t.size)
    periods = [0.2, 0.5, 1.0, 3.0]
    spectrum = elastic_response_spectrum(t, ag, periods, damping_ratio=0.02)
    for i, period in enumerate(periods):
        r = integrate_sdof(t, ag, natural_period_s=period, damping_ratio=0.02)
        assert spectrum.sd_m[i] == np.max(np.abs(r.relative_displacement_m))
        assert spectrum.sa_m_s2[i] == np.max(np.abs(r.absolute_acceleration_m_s2))


@pytest.mark.parametrize("periods", [[], [0.0], [-1.0], [math.nan]])
def test_invalid_periods_are_refused(periods):
    t, ag = _harmonic(1.0, 1.0, 2.0, 0.01)
    with pytest.raises(ValueError, match="periods_s"):
        elastic_response_spectrum(t, ag, periods)


def test_time_step_coarser_than_tenth_period_is_refused():
    t, ag = _harmonic(1.0, 1.0, 2.0, 0.01)
    with pytest.raises(ValueError, match="T/10"):
        elastic_response_spectrum(t, ag, [0.05])


def test_intensity_measures_of_a_sine_match_closed_form():
    # Over whole cycles: integral(A² sin² dt) = A² t / 2 and
    # integral(|A sin| dt) = 2 A t / pi.
    amplitude, duration = 2.0, 10.0
    t, ag = _harmonic(0.5, amplitude, duration, 0.0005)
    im = intensity_measures(t, ag)
    g = STANDARD_GRAVITY_M_S2
    assert im.pga_m_s2 == pytest.approx(amplitude, rel=1e-4)
    assert im.arias_intensity_m_s == pytest.approx(
        math.pi / (2.0 * g) * amplitude**2 * duration / 2.0, rel=1e-4
    )
    assert im.cav_m_s == pytest.approx(2.0 * amplitude * duration / math.pi, rel=1e-4)
    # Uniform energy build-up: D5-95 = 0.9 * duration within half a cycle.
    assert im.significant_duration_5_95_s == pytest.approx(0.9 * duration, abs=0.25)


@pytest.mark.parametrize("scale", [1.0, 0.3, 1e-3, 7.0])
def test_significant_duration_is_scale_invariant_on_a_plateau(scale):
    # Squared trapezoid increments 4.5, 4.5, 4.5, 4.5, 0.5, 0.5, 0, 0, 0, 0.5,
    # 0.5 sum to 20. 5% = 1 is reached at 1/4.5 s; 95% = 19 is first reached
    # at 6 s and the curve stays there to 9 s. D5-95 = 6 - 2/9 = 52/9 s.
    t = np.arange(12.0)
    a = np.array([0, 3, 0, 3, 0, 1, 0, 0, 0, 0, 1, 0], dtype=float)
    im = intensity_measures(t, scale * a)
    assert im.significant_duration_5_95_s == pytest.approx(52.0 / 9.0, rel=1e-12)


def test_time_step_equal_to_tenth_period_is_accepted():
    # dt = 1.1 - 1.0 evaluates to 0.10000000000000009 > 0.1 in floating point.
    t = 1.0 + 0.1 * np.arange(21)
    ag = np.sin(t)
    spectrum = elastic_response_spectrum(t, ag, [1.0])
    assert spectrum.sd_m.shape == (1,)


def test_zero_record_has_zero_measures():
    t = np.linspace(0.0, 1.0, 101)
    im = intensity_measures(t, np.zeros_like(t))
    assert im == type(im)(0.0, 0.0, 0.0, 0.0)


def test_intensity_inputs_are_validated():
    with pytest.raises(ValueError, match="same length"):
        intensity_measures([0.0, 1.0], [1.0])
    with pytest.raises(ValueError, match="increasing"):
        intensity_measures([0.0, 0.0, 1.0], [1.0, 1.0, 1.0])
    with pytest.raises(ValueError, match="gravity"):
        intensity_measures([0.0, 1.0], [1.0, 1.0], gravity_m_s2=0.0)

# Housner spectrum intensity: an undamped oscillator at rest hit by a ground
# velocity step dv moves as u = -(dv/w)*sin(w*t), so SD = dv/w and
# PSV = w*SD = dv at every period; SI over 0.1-2.5 s is 2.4 s * dv (m).


def _pulse(dv_m_s, dt=0.002, duration=3.0, at=0.1):
    # One nonzero sample of height dv/dt: its trapezoid area is dv.
    t = np.arange(0.0, duration + 0.5 * dt, dt)
    ag = np.zeros_like(t)
    ag[int(round(at / dt))] = dv_m_s / dt
    return t, ag


def test_period_grid_spans_point_one_to_two_point_five_seconds():
    assert HOUSNER_PERIODS_S[0] == pytest.approx(0.1)
    assert HOUSNER_PERIODS_S[-1] == pytest.approx(2.5)
    assert HOUSNER_PERIODS_S.size == 241
    assert np.allclose(np.diff(HOUSNER_PERIODS_S), 0.01)


def test_housner_resonance_between_initial_periods():
    # Housner integral of PSV, independently refined to a 0.000125 s period grid.
    t = np.arange(4001) * 0.001
    ag = np.sin(2 * np.pi * t / 0.105)
    si = housner_spectrum_intensity(t, ag, damping_ratio=0.01)
    assert si == pytest.approx(0.05343262, rel=0.001)


def test_housner_resonance_missed_by_first_midpoint():
    # At 7.76 Hz the 0.125 s midpoint misses the peak near 0.128 s.
    # Independent uniform PSV integrals at 0.000125 and 0.0000625 s
    # spacing give 0.074896362 and 0.074896130 m respectively.
    t = np.arange(1201) * 0.005
    ag = np.sin(2 * np.pi * 7.76 * t)
    si = housner_spectrum_intensity(t, ag, damping_ratio=0.005)
    assert si == pytest.approx(0.074896130, rel=0.001)


def test_housner_resonance_missed_by_quarter_points():
    # The 0.105–0.110 s panel looks linear at its midpoint despite a peak
    # at 0.10916 s. Uniform PSV integration at 0.0000625 and 0.00003125 s
    # gives 0.059781863 and 0.059781668 m for the same Newmark step.
    t = np.arange(2401) * 0.005
    ag = np.sin(2 * np.pi * 9.098 * t)
    si = housner_spectrum_intensity(t, ag, damping_ratio=0.005)
    assert si == pytest.approx(0.059781668, rel=0.001)


@pytest.mark.timeout(240)  # Full 40 s records take over a minute per damping ratio.
@pytest.mark.parametrize("damping, expected_m", [(0.0, 0.669098), (0.002, 0.619291)])
def test_housner_lightly_damped_noise(damping, expected_m):
    # Independent Newmark displacement recurrence, trapezoids every 0.000125 s.
    t = np.arange(8001) * 0.005
    ag = np.random.default_rng(2).standard_normal(t.size) * np.exp(
        -((t - 40 / 3) / 10) ** 2
    )
    si = housner_spectrum_intensity(t, ag, damping_ratio=damping)
    assert si == pytest.approx(expected_m, rel=0.001)


def test_undamped_velocity_pulse_gives_two_point_four_times_dv():
    t, ag = _pulse(0.5)
    si = housner_spectrum_intensity(t, ag, damping_ratio=0.0)
    assert si == pytest.approx(2.4 * 0.5, rel=0.002)


def test_damping_lowers_spectrum_intensity():
    t, ag = _pulse(0.5)
    undamped = housner_spectrum_intensity(t, ag, damping_ratio=0.0)
    damped = housner_spectrum_intensity(t, ag)  # 5 % default
    assert 0.0 < damped < undamped


def test_scales_linearly_and_accepts_numpy_integers():
    t = np.arange(0, 3001, dtype=np.int32)  # integer milliseconds
    ag = np.zeros(t.size, dtype=np.int32)
    ag[100] = 500  # m/s² for one 0.001 s sample: dv = 0.5 m/s
    base = housner_spectrum_intensity(t / 1000.0, ag, damping_ratio=np.int32(0))
    double = housner_spectrum_intensity(t / 1000.0, 2 * ag, damping_ratio=0)
    assert double == pytest.approx(2.0 * base, rel=1e-12)
    assert base == pytest.approx(2.4 * 0.5, rel=0.002)


def test_zero_record_has_zero_intensity():
    t = np.arange(0.0, 1.0, 0.01)
    assert housner_spectrum_intensity(t, np.zeros_like(t)) == 0.0


def test_time_step_above_a_tenth_of_shortest_period_is_refused():
    t = np.arange(0.0, 2.0, 0.02)
    with pytest.raises(ValueError, match="T/10"):
        housner_spectrum_intensity(t, np.sin(t))


_T = np.arange(0.0, 1.0, 0.01)
_A = np.sin(_T)


@pytest.mark.parametrize(
    "time_s, acc",
    [
        (_T, np.where(_T > 0.5, np.nan, _A)),
        (_T, np.where(_T > 0.5, np.inf, _A)),
        (_T, _A > 0.0),
        (_T, _A.astype(complex)),
        (_T, np.ma.masked_array(_A, mask=_T > 0.5)),
        (_T, (_A * 1e6).astype("timedelta64[us]")),
        (_T, [datetime.timedelta(seconds=1)] * _T.size),
        (_T, None),
        (_T, "abc"),
        (np.where(_T > 0.5, np.nan, _T), _A),
        (_T > 0.5, _A),
        (_T.astype(complex), _A),
    ],
)
def test_bad_samples_are_refused(time_s, acc):
    with pytest.raises((TypeError, ValueError)):
        housner_spectrum_intensity(time_s, acc)


@pytest.mark.parametrize(
    "damping",
    [-0.01, np.nan, np.inf, None, True, np.bool_(False), 0.05 + 0j, "0.05",
     datetime.timedelta(0)],
)
def test_bad_damping_is_refused(damping):
    with pytest.raises((TypeError, ValueError)):
        housner_spectrum_intensity(_T, _A, damping_ratio=damping)


def test_missing_column_is_refused():
    with pytest.raises((TypeError, ValueError)):
        housner_spectrum_intensity(_T, np.array([]))
