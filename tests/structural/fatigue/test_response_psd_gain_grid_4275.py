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


@pytest.mark.parametrize("grid", [None, [0, 0, 1]])
def test_duplicate_input_frequencies_have_no_unique_gain(grid):
    with pytest.raises(ValueError, match="input_frequency"):
        _response([0, 0, 1], [2, 4, 6], [1, 2, 3], grid)


def test_empty_input_grid_names_the_argument():
    with pytest.raises(ValueError, match="input_frequency"):
        _response([], [], [])


def test_response_product_must_fit_in_a_float():
    with pytest.raises(ValueError, match="response PSD"):
        _response([0], [2], [1e308])


@pytest.mark.parametrize("bad", [
    np.nan, np.inf, None, True, "2", [], [1, False, 2], [1j, True, 2j], [1, 2], np.ones((3, 1)),
    np.ma.array([1j, 2j, 3j], mask=[False, True, False]), [1j, complex(1, np.nan), 2j],
    1e308, [complex(1.7e308, 1.7e308)] * 3,
])
def test_invalid_callable_response_is_rejected(bad):
    with pytest.raises(ValueError, match="transfer_function"):
        _response(FREQ, np.ones(3), lambda f: bad)


def test_integer_callable_is_squared_without_wrapping():
    # Unit input PSD times |2**40| squared gives 2**80 at each frequency.
    _, psd = _response(FREQ, np.ones(3), lambda f: np.full(f.shape, 2**40))
    np.testing.assert_array_equal(psd, [float(2**80)] * 3)


def test_gain_and_psd_interpolate_separately_and_include_band_edges():
    # At 0.5 Hz, linear interpolation gives PSD 1.5 and gain 1.5.
    # The callable returns H on the response grid, including a phase shift.
    grid = [-1, 0, 0.5, 1, 2]
    for transfer in ([1, 2], lambda f: 1j * np.sqrt(1 + f)):
        _, psd = _response([0, 1], [1, 2], transfer, grid)
        np.testing.assert_allclose(psd, [0, 1, 2.25, 4, 0], rtol=1e-12)
