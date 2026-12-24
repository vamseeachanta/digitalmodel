"""Issue 4275 item U3: an array power gain belongs to the input frequency grid."""

import datetime

import numpy as np
import pytest

from digitalmodel.structural.fatigue.frequency_domain import ResponsePSDCalculator

FREQ = np.array([0.0, 1.0, 2.0])


def _response(*args, **kwargs):
    return ResponsePSDCalculator().calculate_response_psd(*args, **kwargs)


def test_same_length_gain_on_another_output_grid_is_interpolated():
    # Gains [1, 2, 3] at input 0, 1, 2 Hz; output at 0.5, 1, 1.5 Hz. Linear
    # interpolation of the input-grid gain gives 1.5, 2, 2.5 times a unit PSD.
    # The old code copied [1, 2, 3] because the lengths happened to match.
    freq_out, psd = _response(FREQ, np.ones(3), np.array([1.0, 2.0, 3.0]),
                              response_frequency=np.array([0.5, 1.0, 1.5]))
    np.testing.assert_allclose(freq_out, [0.5, 1.0, 1.5])
    np.testing.assert_allclose(psd, [1.5, 2.0, 2.5], rtol=1e-12)


def test_same_length_and_different_length_output_grids_agree():
    gain = np.array([1.0, 2.0, 3.0])
    _, three = _response(FREQ, np.ones(3), gain, response_frequency=np.array([0.5, 1.0, 1.5]))
    _, four = _response(FREQ, np.ones(3), gain,
                        response_frequency=np.array([0.5, 1.0, 1.5, 1.75]))
    np.testing.assert_allclose(four[:3], three, rtol=1e-12)
    assert four[3] == pytest.approx(2.75, rel=1e-12)


def test_gain_on_input_grid_without_output_grid_is_used_as_given():
    _, psd = _response(FREQ, np.array([2.0, 2.0, 2.0]), np.array([1.0, 2.0, 3.0]))
    np.testing.assert_array_equal(psd, [2.0, 4.0, 6.0])


def test_integer_grids_give_the_float_result():
    _, psd = _response(FREQ.astype(np.int32), np.ones(3, dtype=np.int32),
                       np.array([1, 2, 3], dtype=np.int32),
                       response_frequency=np.array([0.5, 1.0, 1.5]))
    np.testing.assert_allclose(psd, [1.5, 2.0, 2.5], rtol=1e-12)


def test_gain_not_on_the_input_grid_is_rejected():
    # Two gains for three input frequencies, output grid of two points: the
    # old code read them as output-grid gains.
    with pytest.raises(ValueError, match="one gain per input frequency"):
        _response(FREQ, np.ones(3), np.array([1.0, 2.0]),
                  response_frequency=np.array([0.5, 1.5]))


@pytest.mark.parametrize("bad", [
    np.array([0.0, np.nan, 2.0]), np.array([True, False, True]),
    np.array([0.0, 1.0j, 2.0]), np.ma.array(FREQ, mask=[False, True, False]),
    np.array([0, 1, 2], dtype="timedelta64[s]"),
    np.array([datetime.datetime(2026, 1, 1)] * 3, dtype=object),
    np.array([0.0, None, 2.0], dtype=object), np.array(["0", "1", "2"]),
], ids=["nan", "bool", "complex", "masked", "timedelta", "datetime", "none", "text"])
@pytest.mark.parametrize("which", ["input_frequency", "input_psd", "response_frequency"])
def test_unusable_frequency_or_psd_is_rejected(bad, which):
    args = {"input_frequency": FREQ, "input_psd": np.ones(3), "transfer_function": np.ones(3),
            "response_frequency": FREQ}
    args[which] = bad
    with pytest.raises(ValueError, match=which):
        _response(**args)


@pytest.mark.parametrize("bad", [
    np.array([True, True, True]), np.array([0, 1, 2], dtype="timedelta64[s]"),
    np.array([1.0, None, 1.0], dtype=object), np.array(["1", "1", "1"]),
], ids=["bool", "timedelta", "none", "text"])
def test_unusable_gain_is_rejected(bad):
    with pytest.raises(ValueError, match=r"\|H\(f\)\|\^2"):
        _response(FREQ, np.ones(3), bad)


def test_negative_psd_and_mismatched_psd_length_are_rejected():
    with pytest.raises(ValueError, match="input_psd"):
        _response(FREQ, np.array([1.0, -1.0, 1.0]), np.ones(3))
    with pytest.raises(ValueError, match="input_psd"):
        _response(FREQ, np.ones(2), np.ones(3))
