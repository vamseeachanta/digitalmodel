"""Regression tests for issue 4275 item 20 (structural response PSD power gain)."""

import numpy as np
import pytest

from digitalmodel.structural.fatigue.frequency_domain import ResponsePSDCalculator


def test_complex_gain_array_is_rejected():
    # A complex H passed as an array was multiplied in directly and gave a
    # complex "PSD"; the array path takes the power gain |H|^2 only.
    calc = ResponsePSDCalculator()
    freq = np.array([1.0, 2.0, 3.0])
    with pytest.raises(ValueError, match=r"\|H\(f\)\|\^2"):
        calc.calculate_response_psd(freq, np.ones(3), np.array([1j, 1j, 1j]))


def test_negative_gain_array_is_rejected():
    calc = ResponsePSDCalculator()
    freq = np.array([1.0, 2.0, 3.0])
    with pytest.raises(ValueError, match="nonnegative"):
        calc.calculate_response_psd(freq, np.ones(3), np.array([1.0, -1.0, 1.0]))


def test_sdof_power_gain_at_resonance_is_real_and_positive():
    # The module example: unit input PSD, 20 Hz resonance, damping 0.05.
    # |H(fn)|^2 = 1 / (2 zeta wn^2)^2 = 4.01015e-7.
    calc = ResponsePSDCalculator()
    freq = np.array([20.0])
    H = calc.sdof_transfer_function(freq, 20.0, 0.05)
    _, psd = calc.calculate_response_psd(freq, np.ones(1), np.abs(H) ** 2)
    wn = 2 * np.pi * 20.0
    assert np.isrealobj(psd)
    assert psd[0] == pytest.approx(1.0 / (2 * 0.05 * wn**2) ** 2, rel=1e-12)
    assert psd[0] == pytest.approx(4.01015e-7, rel=1e-5)


@pytest.mark.parametrize("gain", [
    np.array([1.0, np.nan, 1.0]), np.array([1.0, np.inf, 1.0]), np.ones((3, 1)),
    np.ma.array([1.0, 1.0, 1.0], mask=[False, True, False]),
], ids=["nan", "inf", "column", "masked"])
def test_unusable_gain_array_is_rejected(gain):
    freq = np.array([1.0, 2.0, 3.0])
    with pytest.raises(ValueError, match="finite, unmasked and one-dimensional"):
        ResponsePSDCalculator().calculate_response_psd(freq, np.ones(3), gain)
