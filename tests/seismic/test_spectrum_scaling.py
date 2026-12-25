"""Amplitude scaling of a record spectrum to a target spectrum (#1184).

Expected values are worked by hand from ln f = sum(w ln(t/r)) / sum(w) and
MSE = sum(w (ln t - ln(f r))²) / sum(w), not taken from the implementation.
"""

from __future__ import annotations

import datetime
import math

import numpy as np
import pytest

from digitalmodel.seismic.scaling import scale_to_target_spectrum


def test_ratios_that_cancel_give_unit_factor():
    # ln ratios ln2, 0, -ln2 average to 0; MSE = 2*(ln 2)²/3 = 0.320302.
    fit = scale_to_target_spectrum([0.5, 1.0, 2.0], [1.0, 1.0, 1.0])
    assert fit.scale_factor == pytest.approx(1.0, rel=1e-12)
    assert fit.mse_ln == pytest.approx(0.320302, rel=1e-5)
    np.testing.assert_allclose(fit.scaled_sa, [0.5, 1.0, 2.0])


def test_proportional_spectra_give_exact_factor():
    fit = scale_to_target_spectrum([0.1, 0.2], [0.3, 0.6])
    assert fit.scale_factor == pytest.approx(3.0, rel=1e-12)
    assert fit.mse_ln == pytest.approx(0.0, abs=1e-24)


def test_equal_weights_give_geometric_mean_ratio():
    # Ratios 2 and 1: f = sqrt(2) = 1.414214, MSE = (ln sqrt 2)² = 0.120113.
    fit = scale_to_target_spectrum([1.0, 2.0], [2.0, 2.0], weights=[1.0, 1.0])
    assert fit.scale_factor == pytest.approx(1.414214, rel=1e-6)
    assert fit.mse_ln == pytest.approx(0.120113, rel=1e-5)


def test_zero_weight_drops_a_period():
    fit = scale_to_target_spectrum([1.0, 2.0], [2.0, 2.0], weights=[1.0, 0.0])
    assert fit.scale_factor == pytest.approx(2.0, rel=1e-12)
    assert fit.mse_ln == pytest.approx(0.0, abs=1e-24)


def test_unequal_weights_are_normalised():
    # ln f = (3 ln 2 + 1*0)/4 = 0.519860, f = 2**0.75 = 1.681793.
    fit = scale_to_target_spectrum([1.0, 2.0], [2.0, 2.0], weights=[3, 1])
    assert fit.scale_factor == pytest.approx(1.681793, rel=1e-6)


def test_decimal_built_ordinates_scale_on_the_step():
    record = np.array([0.1 * k for k in range(1, 11)])
    target = np.array([0.3 * k for k in range(1, 11)])
    fit = scale_to_target_spectrum(record, target)
    assert math.isclose(fit.scale_factor, 3.0, rel_tol=1e-9)


def test_single_ordinate_and_numpy_integers():
    assert scale_to_target_spectrum([2.0], [5.0]).scale_factor == pytest.approx(2.5)
    fit = scale_to_target_spectrum(
        np.array([1, 2], dtype=np.int32), np.array([2, 4], dtype=np.int32),
        weights=np.array([1, 1], dtype=np.int64),
    )
    assert fit.scale_factor == pytest.approx(2.0)
    assert isinstance(fit.scale_factor, float)


BAD_ARRAYS = [
    ([1.0, float("nan")], ValueError),
    ([float("nan"), float("nan")], ValueError),
    ([1.0, float("inf")], ValueError),
    ([1.0, 0.0], ValueError),
    ([1.0, -1.0], ValueError),
    ([], ValueError),
    ([[1.0, 2.0]], ValueError),
    ([1.0, True], ValueError),
    ([1.0 + 0j, 2.0], ValueError),
    (np.ma.masked_array([1.0, 2.0], mask=[False, True]), ValueError),
    (np.array([1, 2], dtype="timedelta64[s]"), ValueError),
    ([datetime.timedelta(seconds=1), 2.0], ValueError),
    (None, ValueError),
    (["a", "b"], ValueError),
]


@pytest.mark.parametrize("bad, error", BAD_ARRAYS)
def test_record_refuses_bad_ordinates(bad, error):
    with pytest.raises(error):
        scale_to_target_spectrum(bad, [1.0, 1.0])


@pytest.mark.parametrize("bad, error", BAD_ARRAYS)
def test_target_refuses_bad_ordinates(bad, error):
    with pytest.raises(error):
        scale_to_target_spectrum([1.0, 1.0], bad)


@pytest.mark.parametrize(
    "bad, error",
    [
        ([1.0, float("nan")], ValueError),
        ([1.0, -0.5], ValueError),
        ([0.0, 0.0], ValueError),
        ([1.0], ValueError),
        ([True, False], ValueError),
        (np.ma.masked_array([1.0, 2.0], mask=[True, False]), ValueError),
        ([1.0 + 0j, 1.0], ValueError),
        (np.array([1, 2], dtype="timedelta64[s]"), ValueError),
        ("ab", ValueError),
    ],
)
def test_weights_refuse_bad_values(bad, error):
    with pytest.raises(error):
        scale_to_target_spectrum([1.0, 2.0], [2.0, 2.0], weights=bad)


def test_mismatched_lengths_refused():
    with pytest.raises(ValueError, match="same length"):
        scale_to_target_spectrum([1.0, 2.0], [1.0, 2.0, 3.0])


def test_record_spectrum_doubled_target_gives_factor_two():
    # The oscillator is linear, so the target spectrum of the record times
    # 2 is exactly twice the record's spectrum and the fit returns f = 2.
    from digitalmodel.seismic.spectrum import elastic_response_spectrum

    time = np.arange(0.0, 4.0, 0.01)
    acc = np.sin(2.0 * np.pi * time) * np.exp(-0.5 * time)
    periods = np.array([0.2, 0.5, 1.0])
    record = elastic_response_spectrum(time, acc, periods).psa_m_s2
    target = elastic_response_spectrum(time, 2.0 * acc, periods).psa_m_s2
    fit = scale_to_target_spectrum(record, target)
    assert math.isclose(fit.scale_factor, 2.0, rel_tol=1e-9)
    np.testing.assert_allclose(fit.scaled_sa, target, rtol=1e-9)
