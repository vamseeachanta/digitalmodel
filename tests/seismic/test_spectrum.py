"""Elastic response spectrum and intensity measures (#1182), closed-form checks.

All records are synthetic harmonic or impulse signals in SI units; the
expected values are analytical, not taken from the implementation.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.seismic.sdof import integrate_sdof
from digitalmodel.seismic.spectrum import (
    STANDARD_GRAVITY_M_S2,
    elastic_response_spectrum,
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
