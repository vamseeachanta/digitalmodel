"""Regression tests for issue 4275 items 14 and 20 (seakeeping response spectrum)."""

import numpy as np
import pytest
from scipy.integrate import quad

from digitalmodel.hydrodynamics.seakeeping import (
    compute_response_spectrum,
    operability_analysis,
)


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


def _quadrature_m0(rao_freqs, rao_amplitudes, hs=4.0, tp=10.0):
    """Adaptive quadrature of (linear RAO)**2 times w**-5 exp(-1.25 (wp/w)**4).

    The shape is scaled to Hs**2 / 16 over the RAO band, the stated convention.
    """
    wp = 2.0 * np.pi / tp

    def shape(w):
        return w**-5 * np.exp(-1.25 * (wp / w) ** 4)

    def integral(fn):
        nodes = np.unique(np.r_[rao_freqs, np.clip([0.7 * wp, wp, 1.5 * wp, 3 * wp],
                                                  rao_freqs[0], rao_freqs[-1])])
        return sum(quad(fn, a, b, epsabs=0, epsrel=1e-10)[0] for a, b in zip(nodes, nodes[1:]))

    response = integral(lambda w: np.interp(w, rao_freqs, rao_amplitudes) ** 2 * shape(w))
    return hs**2 / 16.0 * response / integral(shape)


def test_linear_rao_gives_the_same_response_on_any_grid():
    # H(w) = w/2 is reproduced exactly by linear interpolation between any nodes.
    uniform = np.linspace(0.2, 2.0, 4)
    nonuniform = np.array([0.2, 0.6, 1.2, 2.0])
    expected = _quadrature_m0(uniform, uniform / 2.0)
    for freqs in (uniform, nonuniform, np.linspace(0.2, 2.0, 400)):
        assert _single_state_m0(freqs, freqs / 2.0) == pytest.approx(expected, rel=1e-3)


def test_audit_reproduction_keeps_rao_peak_at_its_frequency():
    # RAO [0, 1, 0, 0] at [0.2, 0.6, 1.2, 2.0] rad/s: the unit peak stays at 0.6 rad/s.
    rao_freqs = np.array([0.2, 0.6, 1.2, 2.0])
    amplitudes = np.array([0.0, 1.0, 0.0, 0.0])
    assert _single_state_m0(rao_freqs, amplitudes) == pytest.approx(
        _quadrature_m0(rao_freqs, amplitudes), rel=1e-3)


@pytest.mark.parametrize("upper", [2.0, 6.0])
def test_narrow_resonance_is_kept_for_any_band(upper):
    # Unit RAO peak at 0.60 rad/s with zero gain at 0.59 and 0.61 rad/s. With five
    # RAO samples over a 6 rad/s band, a spectrum grid of five points misses the
    # wave peak and passed a 0.1 m limit; quadrature gives 0.244 m.
    rao_freqs = np.array([0.2, 0.59, 0.60, 0.61, upper])
    amplitudes = np.array([0.0, 0.0, 1.0, 0.0, 0.0])
    result = operability_analysis(
        rao_freqs, amplitudes,
        [{"hs": 4.0, "tp": 10.0, "probability": 1.0}],
        {"heave": 0.1}, spectrum_type="pm",
    )["sea_state_results"][0]
    expected = 2.0 * np.sqrt(_quadrature_m0(rao_freqs, amplitudes))
    assert result["significant_amplitude"] == pytest.approx(expected, rel=5e-3)
    if upper == 6.0:
        assert expected == pytest.approx(0.2438, abs=5e-4)
    assert result["operable"] is False


@pytest.mark.parametrize("bad", [np.nan, np.inf])
@pytest.mark.parametrize("field", ["freqs", "amps"])
def test_nonfinite_rao_samples_are_rejected(field, bad):
    values = {"freqs": np.linspace(0.2, 2.0, 4), "amps": np.ones(4)}
    values[field][2] = bad
    with pytest.raises(ValueError, match="finite"):
        _single_state_m0(values["freqs"], values["amps"])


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
