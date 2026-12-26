"""Repairable k-out-of-n MTBF against Kuo and Zuo eq. (7.131) (issue #8044).

Source: W. Kuo and M. J. Zuo, Optimal Reliability Modeling: Principles and
Applications, Wiley, 2003 (ISBN 0-471-39761-X), Chapter 7, Section 7.4.2,
eq. (7.131), with n - k + 1 repair facilities (no failed unit waits):
MTBF_s = sum_{j=0}^{n-k} C(n, j) g^j / (k lambda C(n, k) g^(n-k)), g = lambda / mu.

Hand value, 2-out-of-3, MTBF = 1000 h, MTTR = 10 h (g = 0.01):
(1 + 3 * 0.01) / (2 * 0.001 * 3 * 0.01) = 1.03 / 6e-5 = 17166.666... h.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.thermal.cooling_redundancy import (
    koon_availability,
    koon_failure_frequency,
    koon_mtbf,
    unit_availability,
)


def test_2oo3_hand_value_eq_7_131():
    assert koon_mtbf(3, 2, 1000.0, 10.0) == pytest.approx(1.03 / 6e-5, rel=1e-12)


def test_1oo1_is_the_unit_mtbf():
    assert koon_mtbf(1, 1, 9000.0, 1000.0) == pytest.approx(9000.0, rel=1e-12)


def test_series_n_of_n_is_mtbf_over_n():
    # k = n: only j = 0, MTBF_s = 1 / (n lambda).
    assert koon_mtbf(4, 4, 8000.0, 50.0) == pytest.approx(2000.0, rel=1e-12)


@pytest.mark.parametrize("n,k", [(2, 1), (3, 2), (4, 3), (5, 3), (6, 4), (8, 4)])
def test_failure_frequency_matches_published_mtbf(n, k):
    # Up time per failure from the module's availability and frequency equals
    # eq. (7.131): the binomial truncation of eq. (7.130) cancels in the ratio.
    mtbf, mttr = 9000.0, 1000.0
    a_s = koon_availability(n, k, unit_availability(mtbf, mttr))
    w = koon_failure_frequency(n, k, mtbf, mttr)
    assert a_s / w == pytest.approx(koon_mtbf(n, k, mtbf, mttr), rel=1e-9)


def test_decimal_built_and_numpy_inputs():
    # MTTR built from 0.1 h steps; NumPy integer counts and float32 times.
    mttr = sum([0.1] * 100)
    assert koon_mtbf(np.int32(3), np.int64(2), np.float32(1000.0), mttr) == pytest.approx(
        1.03 / 6e-5, rel=1e-6
    )


@pytest.mark.parametrize(
    "bad",
    [math.nan, math.inf, -1.0, 0.0, None, True, np.bool_(True), 1 + 0j, "1000", np.ma.masked],
)
def test_times_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        koon_mtbf(3, 2, bad, 10.0)
    with pytest.raises((TypeError, ValueError)):
        koon_mtbf(3, 2, 1000.0, bad)


@pytest.mark.parametrize("bad", [2.5, math.nan, None, True, np.bool_(True), "2", 0, -1])
def test_counts_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        koon_mtbf(3, bad, 1000.0, 10.0)
    with pytest.raises((TypeError, ValueError)):
        koon_mtbf(bad, 1, 1000.0, 10.0)


def test_k_above_n_refused():
    with pytest.raises(ValueError):
        koon_mtbf(2, 3, 1000.0, 10.0)


def test_float_range_overflow_refused():
    with pytest.raises(ValueError):
        koon_mtbf(8, 2, 1e300, 1e-300)
