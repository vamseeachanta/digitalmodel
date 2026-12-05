"""Regression tests for issue 4275 items 14 and 20 (seakeeping response spectrum)."""

import numpy as np
import pytest

from digitalmodel.hydrodynamics.seakeeping import (
    compute_response_spectrum,
    operability_analysis,
    spectral_moments,
)
from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra

_trapezoid = getattr(np, "trapezoid", None) or np.trapz


def test_complex_rao_gives_real_nonnegative_power():
    # S_r = |H|^2 S_w; H = i must give +1, not i**2 = -1.
    response = compute_response_spectrum(np.array([1j, 2j]), np.array([1.0, 1.0]))
    np.testing.assert_allclose(response, [1.0, 4.0])
    assert np.isrealobj(response)


def _single_state_m0(rao_freqs, rao_amplitudes):
    result = operability_analysis(
        rao_freqs,
        rao_amplitudes,
        [{"hs": 4.0, "tp": 10.0, "probability": 1.0}],
        {"heave": 1.0e9},
        spectrum_type="pm",
    )
    return result["sea_state_results"][0]["m0"]


def test_nonuniform_rao_is_evaluated_at_its_own_frequencies():
    # A linear RAO H(w) = w/2 is reproduced exactly by linear interpolation,
    # so the same physical RAO on a nonuniform grid over the same band and
    # with the same node count must give the same response variance.
    uniform = np.linspace(0.2, 2.0, 4)
    nonuniform = np.array([0.2, 0.6, 1.2, 2.0])

    m0_uniform = _single_state_m0(uniform, uniform / 2.0)
    m0_nonuniform = _single_state_m0(nonuniform, nonuniform / 2.0)

    # Independent evaluation on the spectrum grid the function builds.
    omega, s_wave = WaveSpectra().pierson_moskowitz(
        hs=4.0, tp=10.0, freq_min=0.2, freq_max=2.0, n_points=4
    )
    expected = float(_trapezoid((omega / 2.0) ** 2 * s_wave, omega))

    assert m0_uniform == pytest.approx(expected, rel=1e-12)
    assert m0_nonuniform == pytest.approx(expected, rel=1e-12)


def test_audit_reproduction_moves_no_rao_peak_by_index():
    # Audit case: RAO [0, 1, 0, 0] at [0.2, 0.6, 1.2, 2.0] rad/s. The spectrum
    # grid is [0.2, 0.8, 1.4, 2.0]; by frequency the RAO there is
    # [0, 2/3, 0, 0], not the index-copied [0, 1, 0, 0].
    rao_freqs = np.array([0.2, 0.6, 1.2, 2.0])
    m0 = _single_state_m0(rao_freqs, np.array([0.0, 1.0, 0.0, 0.0]))

    omega, s_wave = WaveSpectra().pierson_moskowitz(
        hs=4.0, tp=10.0, freq_min=0.2, freq_max=2.0, n_points=4
    )
    rao_on_grid = np.array([0.0, 2.0 / 3.0, 0.0, 0.0])
    expected = spectral_moments(omega, rao_on_grid**2 * s_wave, orders=[0])[0]
    assert m0 == pytest.approx(expected, rel=1e-12)


@pytest.mark.parametrize(
    "freqs, amps",
    [
        (np.array([0.2, 1.2, 0.6, 2.0]), np.ones(4)),  # not increasing
        (np.array([0.2, 0.6, 1.2]), np.ones(4)),  # length mismatch
    ],
)
def test_invalid_rao_grid_is_rejected(freqs, amps):
    with pytest.raises(ValueError, match="RAO frequencies"):
        _single_state_m0(freqs, amps)
