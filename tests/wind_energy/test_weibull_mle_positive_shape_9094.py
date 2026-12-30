"""fit_weibull_mle keeps the shape factor k positive (#9094).

The MLE shape equation g(k) = sum(u^k ln u)/sum(u^k) - 1/k - mean(ln u) = 0
has exactly one root on k > 0 when the positive speeds are not all equal
(g rises with k there). A Newton step from the moments start could jump past
k = 0 and settle on a negative root, so the reference here is a plain
bisection on k > 0. Identical speeds give g(k) = -1/k, with no finite root,
and are refused.
"""

from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.wind_energy import resource


def _shape_equation(u, k):
    lnu = np.log(u)
    x = (u / u.max()) ** k
    return (x * lnu).sum() / x.sum() - 1.0 / k - lnu.mean()


def _bisect_k(u):
    u = np.asarray(u, dtype=float)
    lo, hi = 1e-6, 1e5
    for _ in range(400):
        mid = 0.5 * (lo + hi)
        if _shape_equation(u, mid) > 0.0:
            hi = mid
        else:
            lo = mid
    return 0.5 * (lo + hi)


def _scale(u, k):
    u = np.asarray(u, dtype=float)
    return float(np.mean(u**k) ** (1.0 / k))


def test_wide_record_from_issue_gives_positive_root():
    u = [0.01, 1.0, 10.0, 1000.0]
    fit = resource.fit_weibull_mle(u)
    assert fit.k > 0.0
    assert fit.k == pytest.approx(0.26589, abs=5e-6)
    assert fit.A == pytest.approx(25.006, abs=5e-4)
    assert fit.k == pytest.approx(_bisect_k(u), rel=1e-9)
    assert fit.A == pytest.approx(_scale(u, fit.k), rel=1e-9)


@pytest.mark.parametrize(
    "u",
    [
        np.array([1, 10, 100, 1000, 10000], dtype=np.int32),
        np.array([0.01, 1.0, 10.0, 1000.0], dtype=np.float32),
        [0.0, 0.01, 1.0, 10.0, 1000.0],  # zero speed is dropped
        [np.nan, 0.01, 1.0, 10.0, 1000.0],  # NaN is dropped by _clean
        [0.001, 1000.0],  # two records, the fewest accepted
    ],
)
def test_wide_records_of_other_types_give_positive_root(u):
    fit = resource.fit_weibull_mle(u)
    v = np.asarray(u, dtype=float)
    v = v[np.isfinite(v) & (v > 0.0)]
    assert fit.k > 0.0
    assert fit.k == pytest.approx(_bisect_k(v), rel=1e-9)
    assert fit.A == pytest.approx(_scale(v, fit.k), rel=1e-9)


def test_ordinary_record_is_unchanged():
    rng = np.random.default_rng(7)
    u = 9.0 * rng.weibull(2.1, 5_000)
    fit = resource.fit_weibull_mle(u)
    assert fit.k == pytest.approx(_bisect_k(u), rel=1e-9)
    assert fit.k == pytest.approx(2.1, rel=0.05)


@pytest.mark.parametrize(
    "u",
    [
        [5.0, 5.0],
        [0.0, 5.0, 5.0, np.nan],  # zero and NaN dropped, two equal speeds left
        np.array([7, 7, 7], dtype=np.int32),
    ],
)
def test_identical_positive_speeds_are_refused(u):
    # g(k) = ln 5 - 1/k - ln 5 = -1/k has no finite root (second reader, round 2).
    with pytest.raises(ValueError, match="identical"):
        resource.fit_weibull_mle(u)


def test_nearly_identical_speeds_match_bisection():
    u = [5.0, 5.01]
    fit = resource.fit_weibull_mle(u)
    assert fit.k == pytest.approx(_bisect_k(u), rel=1e-9)
    assert fit.k == pytest.approx(1200.8779194, rel=1e-9)
    assert fit.A == pytest.approx(5.00747136, rel=1e-8)


@pytest.mark.parametrize(
    "u",
    [
        [True, 5.0, 7.0],
        np.array([True, False, True]),
        [np.bool_(True), 5.0, 7.0],
        np.array([1, 5, 7], dtype="timedelta64[s]"),
        [np.timedelta64(1, "s"), 5.0, 7.0],
        np.array(["2020-01-01", "2020-01-02"], dtype="datetime64[D]"),
        [1.0 + 0.0j, 5.0, 7.0],
        ["1", "5", "7"],
        ["fast", 5.0],
        np.ma.array([1.0, 5.0, 7.0], mask=[0, 1, 0]),
        [np.inf, 5.0, 7.0],
        [-1.0, 5.0, 7.0],
    ],
)
def test_values_outside_the_domain_are_refused(u):
    with pytest.raises(ValueError):
        resource.fit_weibull_mle(u)


@pytest.mark.parametrize(
    "u", [[np.nan, 4.0, 6.0], [None, 4.0, 6.0], np.array([4.0, np.nan, 6.0])]
)
def test_missing_records_are_dropped(u):
    fit = resource.fit_weibull_mle(u)
    ref = resource.fit_weibull_mle([4.0, 6.0])
    assert (fit.k, fit.A) == (ref.k, ref.A)


# Round 3: object arrays keep the missing-entry filter; masked rows are refused.

_FIT_5_10 = (3.46154085, 8.39338707)  # main's fit of [5, None, 10] and of [5, 10]


@pytest.mark.parametrize("missing", [None, np.nan, float("nan")])
def test_object_array_missing_entry_is_dropped_mle(missing):
    w = resource.fit_weibull_mle(np.array([5, missing, 10], dtype=object))
    assert (w.k, w.A) == pytest.approx(_FIT_5_10, rel=1e-7)


@pytest.mark.parametrize("missing", [None, np.nan])
def test_object_array_missing_entry_is_dropped_moments(missing):
    got = resource.fit_weibull_moments(np.array([5, missing, 10], dtype=object))
    ref = resource.fit_weibull_moments([5.0, 10.0])
    assert (got.k, got.A) == pytest.approx((ref.k, ref.A), rel=1e-12)


def test_object_array_int32_cells_with_missing():
    cells = np.array([np.int32(5), None, np.int32(10)], dtype=object)
    w = resource.fit_weibull_mle(cells)
    assert (w.k, w.A) == pytest.approx(_FIT_5_10, rel=1e-7)


@pytest.mark.parametrize(
    "cells",
    [
        [5.0, True, 10.0],
        [5.0, np.timedelta64(3, "s"), 10.0],
        [5.0, "7", 10.0],
        [5.0, 1 + 2j, 10.0],
        [5.0, np.inf, 10.0],
        [None, None, None],
        [np.nan, 5.0, None],
    ],
)
def test_object_array_bad_cells_still_refused(cells):
    with pytest.raises((TypeError, ValueError)):
        resource.fit_weibull_mle(np.array(cells, dtype=object))


@pytest.mark.parametrize("fit", [resource.fit_weibull_mle, resource.fit_weibull_moments])
def test_list_of_masked_rows_is_refused(fit):
    rows = [np.ma.array([5.0, 5.0, 5.01], mask=[0, 0, 1])]
    with pytest.raises((TypeError, ValueError)):
        fit(rows)


def test_list_with_masked_constant_is_refused():
    with pytest.raises((TypeError, ValueError)):
        resource.fit_weibull_mle([5.0, np.ma.masked, 10.0])


def test_list_of_unmasked_masked_rows_is_accepted():
    rows = [np.ma.array([5.0, 10.0], mask=[0, 0])]
    w = resource.fit_weibull_mle(rows)
    assert (w.k, w.A) == pytest.approx(_FIT_5_10, rel=1e-7)


def test_list_of_unmasked_row_drops_nan_like_a_list():
    rows = [np.ma.array([5.0, np.nan, 10.0], mask=[0, 0, 0])]
    w = resource.fit_weibull_mle(rows)
    assert (w.k, w.A) == pytest.approx(_FIT_5_10, rel=1e-7)


@pytest.mark.parametrize("fit", [resource.fit_weibull_mle, resource.fit_weibull_moments])
def test_unmasked_object_array_drops_fully_missing_column(fit):
    speeds = np.ma.array(
        [[np.int32(5), None], [np.int32(10), np.nan]], dtype=object, mask=False
    )
    assert fit(speeds) == fit([5, 10])
