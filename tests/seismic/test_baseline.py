import numpy as np
import pytest

from digitalmodel.seismic.baseline import polynomial_detrend, pre_event_mean
from digitalmodel.seismic.sdof import integrate_sdof
from digitalmodel.seismic.spectrum import elastic_response_spectrum


def test_pre_event_mean_removes_mean_of_initial_samples():
    corrected, offset_m_s2 = pre_event_mean(
        [1.0, 3.0, 4.0, 6.0],
        samples=2,
    )

    assert offset_m_s2 == pytest.approx(2.0)
    np.testing.assert_allclose(corrected, [-1.0, 1.0, 2.0, 4.0])


def test_pre_event_mean_rejects_empty_window():
    with pytest.raises(ValueError, match="samples"):
        pre_event_mean([1.0, 2.0], samples=0)


def test_polynomial_detrend_removes_linear_trend():
    time_s = np.array([0.0, 1.0, 2.0, 3.0])
    acceleration_m_s2 = 2.0 + 0.5 * time_s

    corrected, coefficients = polynomial_detrend(
        time_s,
        acceleration_m_s2,
        order=1,
    )

    assert coefficients.tolist() == pytest.approx([0.5, 2.0])
    np.testing.assert_allclose(corrected, np.zeros_like(time_s), atol=1.0e-12)


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), -float("inf")])
def test_pre_event_mean_refuses_non_finite_acceleration(bad):
    with pytest.raises(ValueError, match="finite"):
        pre_event_mean([1.0, bad, 3.0, 4.0], samples=2)


def test_pre_event_mean_refuses_nan_outside_window():
    with pytest.raises(ValueError, match="finite"):
        pre_event_mean([1.0, 3.0, float("nan"), 4.0], samples=2)


def test_pre_event_mean_accepts_int32_acceleration():
    corrected, offset_m_s2 = pre_event_mean(
        np.array([1, 3, 3, 4], dtype=np.int32), samples=np.int32(2)
    )

    assert offset_m_s2 == pytest.approx(2.0)
    np.testing.assert_allclose(corrected, [-1.0, 1.0, 1.0, 2.0])


@pytest.mark.parametrize("bad", [float("nan"), float("inf")])
def test_polynomial_detrend_refuses_non_finite_acceleration(bad):
    with pytest.raises(ValueError, match="finite"):
        polynomial_detrend([0.0, 1.0, 2.0, 3.0], [1.0, bad, 5.0, 7.0], order=1)


@pytest.mark.parametrize("bad", [float("nan"), float("inf")])
def test_polynomial_detrend_refuses_non_finite_time(bad):
    with pytest.raises(ValueError, match="finite"):
        polynomial_detrend([0.0, bad, 2.0, 3.0], [1.0, 3.0, 5.0, 7.0], order=1)


def test_polynomial_detrend_accepts_int32_inputs():
    time_s = np.arange(4, dtype=np.int32)
    corrected, coefficients = polynomial_detrend(
        time_s, (1 + 2 * time_s).astype(np.int32), order=1
    )

    assert coefficients.tolist() == pytest.approx([2.0, 1.0])
    np.testing.assert_allclose(corrected, np.zeros(4), atol=1.0e-12)


@pytest.mark.parametrize("samples", [True, False, 1.0, 2.5, float("nan"), "2", None])
def test_pre_event_mean_rejects_non_integer_samples(samples):
    with pytest.raises(ValueError, match="samples must be an integer"):
        pre_event_mean([1.0, 3.0, 3.0, 4.0], samples=samples)


@pytest.mark.parametrize("samples", [np.int32(3), np.int64(3), 3])
def test_pre_event_mean_accepts_integer_types(samples):
    corrected, offset_m_s2 = pre_event_mean([1.0, 3.0, 3.0, 4.0], samples=samples)

    assert offset_m_s2 == pytest.approx(7.0 / 3.0)
    np.testing.assert_allclose(corrected, [-4.0 / 3.0, 2.0 / 3.0, 2.0 / 3.0, 5.0 / 3.0])


@pytest.mark.parametrize("order", [1.5, 2.5, 1.0, True, np.bool_(True), float("nan"), "1", None])
def test_polynomial_detrend_rejects_non_integer_order(order):
    time_s = np.array([0.0, 1.0, 2.0, 3.0])
    with pytest.raises(ValueError, match="order must be an integer"):
        polynomial_detrend(time_s, 1.0 + 2.0 * time_s, order=order)


def test_polynomial_detrend_rejects_negative_order():
    time_s = np.array([0.0, 1.0, 2.0, 3.0])
    with pytest.raises(ValueError, match="non-negative"):
        polynomial_detrend(time_s, 1.0 + 2.0 * time_s, order=-1)


@pytest.mark.parametrize("order", [np.int32(1), np.int64(1)])
def test_polynomial_detrend_accepts_numpy_integer_order(order):
    time_s = np.array([0.0, 1.0, 2.0, 3.0])
    corrected, coefficients = polynomial_detrend(time_s, 1.0 + 2.0 * time_s, order=order)

    assert coefficients.tolist() == pytest.approx([2.0, 1.0])
    np.testing.assert_allclose(corrected, np.zeros_like(time_s), atol=1.0e-12)


# NumPy derives timedelta64 from signedinteger, so it passes numbers.Integral.
# A duration has a unit and cannot stand for a sample count or a degree.
DURATIONS = [
    np.timedelta64(2, "ns"),
    np.timedelta64(2, "s"),
    np.timedelta64("NaT"),
]


@pytest.mark.parametrize("samples", DURATIONS)
def test_pre_event_mean_rejects_duration_samples(samples):
    with pytest.raises(ValueError, match="samples must be an integer"):
        pre_event_mean([1.0, 3.0, 3.0, 4.0], samples=samples)


@pytest.mark.parametrize("order", [np.timedelta64(1, "ns"), np.timedelta64(1, "s"), np.timedelta64("NaT")])
def test_polynomial_detrend_rejects_duration_order(order):
    time_s = np.array([0.0, 1.0, 2.0, 3.0])
    with pytest.raises(ValueError, match="order must be an integer"):
        polynomial_detrend(time_s, 1.0 + 2.0 * time_s, order=order)


@pytest.mark.parametrize("samples", [np.uint8(3), np.int16(3)])
def test_pre_event_mean_accepts_other_numpy_integer_widths(samples):
    # Mean of the first three values: (1 + 3 + 3) / 3 = 7/3 m/s^2.
    corrected, offset_m_s2 = pre_event_mean([1.0, 3.0, 3.0, 4.0], samples=samples)

    assert offset_m_s2 == pytest.approx(7.0 / 3.0)
    np.testing.assert_allclose(corrected, [-4.0 / 3.0, 2.0 / 3.0, 2.0 / 3.0, 5.0 / 3.0])


def test_epoch_quadratic():
    t = np.arange(5)
    residual, _ = polynomial_detrend(1700000000 + t, .01 * t**2, order=2)
    np.testing.assert_allclose(residual, 0, atol=1e-14)


@pytest.mark.parametrize("bad", [[0, True, 2], [0, "1", 2],
                                 np.ma.array([0, 6, 2], mask=[0, 1, 0])])
@pytest.mark.parametrize("operation", [
    lambda a: pre_event_mean(a, samples=2),
    lambda a: polynomial_detrend([0, 1, 2], a, order=1),
    lambda a: integrate_sdof([0, .01, .02], a, natural_period_s=1),
    lambda a: elastic_response_spectrum([0, .01, .02], a, [1]),
])
def test_nonphysical_samples(bad, operation):
    with pytest.raises((TypeError, ValueError)):
        operation(bad)


def test_no_column_broadcast():
    with pytest.raises(ValueError):
        polynomial_detrend([0, .01, .02], np.arange(3)[:, None], order=1)
