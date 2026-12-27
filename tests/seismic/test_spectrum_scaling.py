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


# --- Suite selection (select_suite) ---------------------------------------
# Target [1, 1]. Record A = [0.5, 2.0]: f = 1, MSE = (ln 2)² = 0.480453.
# Record B = [0.2, 0.2]: f = 5, MSE = 0. Record C = [1.0, 2.0]:
# f = 1/sqrt(2) = 0.707107, MSE = (ln sqrt 2)² = 0.120113.

from digitalmodel.seismic.scaling import _within, select_suite  # noqa: E402

SUITE = [[0.5, 2.0], [0.2, 0.2], [1.0, 2.0]]


def test_suite_ranks_records_by_scaled_misfit():
    suite = select_suite(SUITE, [1.0, 1.0], 2)
    np.testing.assert_array_equal(suite.indices, [1, 2])
    np.testing.assert_allclose(suite.scale_factors, [5.0, 0.707107], rtol=1e-6)
    np.testing.assert_allclose(suite.mse_ln, [0.0, 0.120113], rtol=1e-5, atol=1e-24)
    np.testing.assert_allclose(suite.scaled_sa, [[1.0, 1.0], [0.707107, 1.414214]], rtol=1e-6)
    # Geometric mean of [1, 1] and [1/sqrt2, sqrt2] is [2**-0.25, 2**0.25].
    np.testing.assert_allclose(suite.mean_sa, [0.840896, 1.189207], rtol=1e-6)
    # ln mean = [-ln2/4, ln2/4]: suite MSE = (ln 2 / 4)² = 0.030028.
    assert suite.suite_mse_ln == pytest.approx(0.030028, rel=1e-4)


def test_suite_of_all_records_keeps_every_index():
    suite = select_suite(SUITE, [1.0, 1.0], 3)
    np.testing.assert_array_equal(suite.indices, [1, 2, 0])


def test_equal_misfits_keep_input_order():
    suite = select_suite([[2.0, 2.0], [3.0, 3.0]], [1.0, 1.0], 2)
    np.testing.assert_array_equal(suite.indices, [0, 1])


def test_factor_limits_exclude_out_of_range_records():
    # B needs f = 5 > 4, so A (f = 1) and C (f = 0.707) are chosen.
    suite = select_suite(SUITE, [1.0, 1.0], 2, factor_limits=(0.25, 4.0))
    np.testing.assert_array_equal(suite.indices, [2, 0])


def test_factor_on_a_limit_counts_as_inside():
    # Built as callers build it: target = 4 * 0.3 and target = 0.3 / 4 give
    # factors on the limits 4 and 0.25, or a float step past them (the last
    # bit of exp/log varies by platform); either way they are kept.
    suite = select_suite([[0.3, 0.3]], [4 * 0.3, 4 * 0.3], 1, factor_limits=(0.25, 4.0))
    assert suite.scale_factors[0] == pytest.approx(4.0, rel=1e-12)
    np.testing.assert_array_equal(suite.indices, [0])
    suite = select_suite([[4 * 0.3, 4 * 0.3]], [0.3, 0.3], 1, factor_limits=(0.25, 4.0))
    assert suite.scale_factors[0] == pytest.approx(0.25, rel=1e-12)
    np.testing.assert_array_equal(suite.indices, [0])


def test_factor_one_float_step_past_a_limit_is_inside():
    # Platform-independent: a factor exactly one float step outside a limit.
    assert _within(np.nextafter(4.0, np.inf), 0.25, 4.0)
    assert _within(np.nextafter(0.25, 0.0), 0.25, 4.0)


def test_factor_just_past_a_limit_is_dropped():
    with pytest.raises(ValueError, match="eligible"):
        select_suite([[1.0, 1.0]], [4.001, 4.001], 1, factor_limits=(0.25, 4.0))


def test_masked_row_and_masked_suite_refused():
    with pytest.raises(ValueError):
        select_suite(np.ma.masked_array(SUITE, mask=[[0, 0], [0, 1], [0, 0]]), [1.0, 1.0], 1)
    with pytest.raises(ValueError):
        select_suite((SUITE[0], np.ma.masked_array([1.0, 2.0], mask=[0, 1])), [1.0, 1.0], 1)


def test_too_few_eligible_records_refused():
    with pytest.raises(ValueError, match="eligible"):
        select_suite(SUITE, [1.0, 1.0], 3, factor_limits=(0.25, 4.0))
    with pytest.raises(ValueError, match="eligible"):
        select_suite(SUITE, [1.0, 1.0], 4)


def test_suite_weights_and_numpy_integers():
    # Weight only the first period: A f = 2, B f = 5, C f = 1, all MSE 0.
    suite = select_suite(
        np.array([[1, 2], [2, 4]], dtype=np.int32), np.array([2, 2], dtype=np.int32),
        np.int64(1), weights=np.array([1, 0], dtype=np.int32),
    )
    np.testing.assert_array_equal(suite.indices, [0])
    assert suite.scale_factors[0] == pytest.approx(2.0)
    assert suite.suite_mse_ln == pytest.approx(0.0, abs=1e-24)


def test_single_period_suite():
    suite = select_suite([[2.0], [4.0]], [1.0], 1)
    np.testing.assert_array_equal(suite.indices, [0])
    assert suite.scale_factors[0] == pytest.approx(0.5)


@pytest.mark.parametrize("bad, error", BAD_ARRAYS)
def test_suite_refuses_bad_record_ordinates(bad, error):
    records = bad if bad is None else [[1.0, 1.0], bad]
    with pytest.raises(error):
        select_suite(records, [1.0, 1.0], 1)


@pytest.mark.parametrize("bad, error", BAD_ARRAYS)
def test_suite_refuses_bad_target(bad, error):
    with pytest.raises(error):
        select_suite(SUITE, bad, 1)


@pytest.mark.parametrize(
    "records",
    [[], [1.0, 2.0], [[[1.0, 2.0]]], [[1.0, 2.0], [1.0]], [[1.0, 2.0, 3.0]], "ab"],
)
def test_suite_refuses_bad_record_shapes(records):
    with pytest.raises(ValueError):
        select_suite(records, [1.0, 1.0], 1)


@pytest.mark.parametrize(
    "count",
    [0, -1, 1.0, 1.5, True, np.bool_(True), float("nan"), None, "1", 1 + 0j,
     datetime.timedelta(seconds=1)],
)
def test_suite_refuses_bad_count(count):
    with pytest.raises(ValueError):
        select_suite(SUITE, [1.0, 1.0], count)


@pytest.mark.parametrize(
    "limits",
    [(0.0, 4.0), (-1.0, 4.0), (4.0, 0.25), (0.25, float("inf")),
     (float("nan"), 4.0), (True, 4.0), (0.25,), (0.25, 4.0, 5.0), "ab",
     (0.25, None), (0.25, 4.0 + 0j), (datetime.timedelta(seconds=1), 4.0), 4.0],
)
def test_suite_refuses_bad_factor_limits(limits):
    with pytest.raises((TypeError, ValueError)):
        select_suite(SUITE, [1.0, 1.0], 1, factor_limits=limits)


def test_suite_refuses_bad_weights():
    with pytest.raises(ValueError):
        select_suite(SUITE, [1.0, 1.0], 1, weights=[0.0, 0.0])
    with pytest.raises(ValueError):
        select_suite(SUITE, [1.0, 1.0], 1, weights=[1.0, float("nan")])


def test_permuted_scale_ratios_keep_input_order():
    selected = select_suite([[.25, .25], [.5, .125]], [.5, .25], 1)
    assert selected.indices.tolist() == [0]
    assert selected.mse_ln[0] == pytest.approx(np.log(2)**2 / 4)
