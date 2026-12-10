"""Regression tests for issue 4275 items 14 and 20 (seakeeping response spectrum)."""

import numpy as np
import pytest

from digitalmodel.hydrodynamics.seakeeping import (
    compute_response_spectrum,
    operability_analysis,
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


def _pm_on_four_point_grid():
    # Spectrum grid built for a 4-node RAO over 0.2-2.0 rad/s: [0.2, 0.8, 1.4, 2.0].
    return WaveSpectra().pierson_moskowitz(
        hs=4.0, tp=10.0, freq_min=0.2, freq_max=2.0, n_points=4
    )


def test_nonuniform_rao_is_evaluated_at_its_own_frequencies():
    # A linear RAO H(w) = w/2 is reproduced exactly by linear interpolation.
    # A uniform RAO grid coincides with the spectrum grid; a nonuniform one
    # adds its nodes 0.6 and 1.2 rad/s to the integration grid.
    uniform = np.linspace(0.2, 2.0, 4)
    nonuniform = np.array([0.2, 0.6, 1.2, 2.0])

    m0_uniform = _single_state_m0(uniform, uniform / 2.0)
    m0_nonuniform = _single_state_m0(nonuniform, nonuniform / 2.0)

    omega, s = _pm_on_four_point_grid()
    expected_uniform = float(_trapezoid((omega / 2.0) ** 2 * s, omega))

    # Union grid [0.2, 0.6, 0.8, 1.2, 1.4, 2.0]; S at 0.6 and 1.2 rad/s lies
    # 2/3 of the way along the spectrum intervals [0.2, 0.8] and [0.8, 1.4].
    grid = np.array([0.2, 0.6, 0.8, 1.2, 1.4, 2.0])
    s_grid = np.array(
        [s[0], s[0] + (s[1] - s[0]) * 2 / 3, s[1], s[1] + (s[2] - s[1]) * 2 / 3, s[2], s[3]]
    )
    expected_nonuniform = float(_trapezoid((grid / 2.0) ** 2 * s_grid, grid))

    assert m0_uniform == pytest.approx(expected_uniform, rel=1e-12)
    assert m0_nonuniform == pytest.approx(expected_nonuniform, rel=1e-12)


def test_audit_reproduction_keeps_rao_peak_at_its_frequency():
    # Audit case: RAO [0, 1, 0, 0] at [0.2, 0.6, 1.2, 2.0] rad/s. The spectrum
    # grid is [0.2, 0.8, 1.4, 2.0]. On the union grid
    # [0.2, 0.6, 0.8, 1.2, 1.4, 2.0] the RAO is [0, 1, 2/3, 0, 0, 0]: the unit
    # peak stays at 0.6 rad/s and is neither index-copied nor cut to 2/3.
    rao_freqs = np.array([0.2, 0.6, 1.2, 2.0])
    m0 = _single_state_m0(rao_freqs, np.array([0.0, 1.0, 0.0, 0.0]))

    omega, s = _pm_on_four_point_grid()
    s_06 = s[0] + (s[1] - s[0]) * 2 / 3
    # Trapezoid over [0.2, 0.6], [0.6, 0.8], [0.8, 1.2]; zero elsewhere.
    expected = 0.5 * 0.4 * s_06 + 0.5 * 0.2 * (s_06 + (4 / 9) * s[1]) + 0.5 * 0.4 * (4 / 9) * s[1]
    assert m0 == pytest.approx(expected, rel=1e-12)


def test_narrow_resonance_between_spectrum_nodes_is_kept():
    # Review case at fa68f9d: unit RAO peak at 0.60 rad/s with zero gain at
    # 0.59 and 0.61 rad/s. The spectrum grid [0.2, 0.65, 1.1, 1.55, 2.0] has
    # no node inside 0.59-0.61 rad/s, so interpolating only onto it gives
    # m0 = 0 and passes a 0.1 m limit.
    rao_freqs = np.array([0.2, 0.59, 0.60, 0.61, 2.0])
    result = operability_analysis(
        rao_freqs,
        np.array([0.0, 0.0, 1.0, 0.0, 0.0]),
        [{"hs": 4.0, "tp": 10.0, "probability": 1.0}],
        {"heave": 0.1},
        spectrum_type="pm",
    )["sea_state_results"][0]

    omega, s = WaveSpectra().pierson_moskowitz(
        hs=4.0, tp=10.0, freq_min=0.2, freq_max=2.0, n_points=5
    )
    s_060 = s[0] + (s[1] - s[0]) * (0.60 - 0.2) / (0.65 - 0.2)
    # Two trapezoids of width 0.01 rad/s, each with end values 0 and s_060.
    expected_m0 = 0.01 * s_060
    assert result["m0"] == pytest.approx(expected_m0, rel=1e-9)
    assert result["significant_amplitude"] > 0.1
    assert result["operable"] is False


@pytest.mark.parametrize("masked", ["freqs", "amps"])
def test_masked_rao_samples_are_rejected(masked):
    mask = [False, False, True, False]
    freqs = np.linspace(0.2, 2.0, 4)
    amps = np.ones(4)
    if masked == "freqs":
        freqs = np.ma.array(freqs, mask=mask)
    else:
        amps = np.ma.array(amps, mask=mask)
    with pytest.raises(ValueError, match="masked"):
        _single_state_m0(freqs, amps)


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
