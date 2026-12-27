"""Follow-up to #8649 (after-merge read, point 1): a distributed 192-of-256 pump
bank must not lose the plant assessment to an underflowed ``q**64``.

Pump data: US Army TM 5-698-5 (2006) appendix B, centrifugal pump row H26-100,
MTBF 1507638 h and MTTR 6.75 h (the module's ``cooling_reliability_data``).
Expected frequency is exact-fraction arithmetic of
``C(n, k) A^k (1 - A)^(n - k) k / MTBF`` with ``A = MTBF / (MTBF + MTTR)``.
"""

from __future__ import annotations

import datetime
import math
from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.thermal.cooling_redundancy import (
    cooling_redundancy_screen,
    koon_failure_frequency,
)

MTBF, MTTR = 1507638, 6.75
N, K = 256, 192


def _exact_frequency(n, k, mtbf, mttr):
    m, r = Fraction(mtbf), Fraction(mttr)
    return math.comb(n, k) * (m / (m + r)) ** k * (r / (m + r)) ** (n - k) * k / m


def test_exact_reference_is_representable():
    # 1.1186358610036605e-285 per hour: far above the smallest float (about 4.9e-324).
    assert float(_exact_frequency(N, K, MTBF, MTTR)) == 1.1186358610036605e-285


def test_distributed_pump_frequency_survives_power_underflow():
    w = koon_failure_frequency(N, K, MTBF, MTTR)
    assert w == pytest.approx(1.1186358610036605e-285, rel=1e-12)


def test_distributed_pump_plant_assessment_kept():
    out = cooling_redundancy_screen(
        19200,
        [{"unit_capacity_kw": 100, "configuration": {"n": N, "k": K},
          "mtbf_h": MTBF, "mttr_h": MTTR}],
        "single", 9000, 1000,
    )
    # Header 9000 / (9000 + 1000) = 0.9 and 0.1 * 8760 = 876 h/yr dominate.
    assert out["availability"] == pytest.approx(0.9, rel=1e-12)
    assert out["downtime_h_per_yr"] == pytest.approx(876.0, rel=1e-12)
    sub = out["subsystems"][0]
    assert sub["failures_per_yr"] == pytest.approx(1.1186358610036605e-285 * 8760, rel=1e-12)
    assert sub["downtime_h_per_yr"] == pytest.approx(1.0176276230085854e-282, rel=1e-12)


def test_distributed_pump_capacity_only_when_times_missing():
    out = cooling_redundancy_screen(
        19200, [{"unit_capacity_kw": 100, "configuration": {"n": N, "k": K}}], "single"
    )
    assert out["availability"] is None and out["downtime_h_per_yr"] is None
    assert out["subsystems"][0]["units_installed"] == N


@pytest.mark.parametrize(
    "n,k,mtbf,mttr",
    # Direct branch (both powers normal), then log branch: q**110, A**110 and
    # q**120 underflow to zero while the frequency is near 1e-181, 1e-179, 1e-257.
    [(3, 2, 1000.0, 10.0), (8, 4, 9000.0, 1000.0), (1024, 512, 1.0, 1.0),
     (1024, 914, 1000.0, 1.0), (1024, 110, 1.0, 1000.0), (400, 280, 1000.0, 1.0)],
)
def test_frequency_matches_exact_fraction(n, k, mtbf, mttr):
    expected = float(_exact_frequency(n, k, mtbf, mttr))
    assert koon_failure_frequency(n, k, mtbf, mttr) == pytest.approx(expected, rel=1e-12)


def test_numpy_integer_counts():
    assert koon_failure_frequency(np.int64(N), np.uint16(K), np.float64(MTBF), np.int32(7)) \
        == pytest.approx(float(_exact_frequency(N, K, MTBF, 7)), rel=1e-12)


def test_frequency_below_float_range_refused():
    # 512-of-1024 with q about 1e-12: C(1024, 512) q**512 512 / 1e12 is about 1e-5847.
    with pytest.raises(ValueError, match="below the float range"):
        koon_failure_frequency(1024, 512, 1e12, 1.0)


_BAD = [
    math.nan, math.inf, -1.0, 0.0, None, True, np.bool_(True), 1 + 0j, "1000",
    "1e3x", np.ma.masked, np.timedelta64(5, "h"), np.datetime64("2026-01-01"),
    datetime.timedelta(hours=5), datetime.datetime(2026, 1, 1),
]


@pytest.mark.parametrize("bad", _BAD)
def test_times_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        koon_failure_frequency(N, K, bad, MTTR)
    with pytest.raises((TypeError, ValueError)):
        koon_failure_frequency(N, K, MTBF, bad)


@pytest.mark.parametrize("bad", _BAD + [2.5, 0, -1, 1025])
def test_counts_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        koon_failure_frequency(bad, 1, MTBF, MTTR)
    with pytest.raises((TypeError, ValueError)):
        koon_failure_frequency(3, bad, MTBF, MTTR)
