"""Issue 6742: drag_band_flags treats an exact decimal band edge the same for every Tn.

The plus/minus twenty-percent band is a screening assumption, based on
previous experience, not a standard value. Edges are built in Decimal so
that |T - Tn| = 0.2 Tn holds exactly before each value is rounded to float.
"""

from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.hydrodynamics.capytaine.screening import drag_band_flags


def test_six_second_band_edges_are_flagged():
    """0.8 * 6.0 rounds to 4.800000000000001 in float; 4.8 s and 7.2 s are still edges."""
    np.testing.assert_array_equal(drag_band_flags([4.8, 7.2, 6.0], [6.0]), [True, True, True])


def test_ten_second_band_still_includes_edges_and_excludes_neighbours():
    periods = [7.9, 8.0, 10.0, 12.0, 12.1]
    np.testing.assert_array_equal(drag_band_flags(periods, [10.0]), [False, True, True, True, False])


def test_every_decimal_natural_period_flags_its_exact_edges():
    """Tn from 0.01 s to 60 s in 0.01 s steps: both decimal edges flagged, nearby outside points not."""
    naturals = [Decimal(n) / 100 for n in range(1, 6001)]
    for tn in naturals:
        low, high = float(tn * Decimal("0.8")), float(tn * Decimal("1.2"))
        outside = [low * (1 - 1e-9), high * (1 + 1e-9)]
        flags = drag_band_flags([low, high, *outside], [float(tn)])
        assert flags.tolist() == [True, True, False, False], f"Tn = {tn} s"


def test_numpy_integer_and_array_inputs():
    periods = np.array([4, 5, 6, 7, 8], dtype=np.int32)
    np.testing.assert_array_equal(
        drag_band_flags(periods, np.array([5], dtype=np.int32)), [True, True, True, False, False]
    )
    np.testing.assert_array_equal(drag_band_flags(periods, [np.int64(5)]), [True, True, True, False, False])
    assert drag_band_flags(periods, []).tolist() == [False] * 5


@pytest.mark.parametrize(
    "periods",
    [
        [True, 5.0],
        np.array([True, False]),
        [5.0, None],
        [5.0, np.nan],
        [5.0, -1.0],
        [5.0, 0.0],
        [5.0 + 1j],
        np.ma.masked_array([5.0, 6.0], mask=[False, True]),
        np.array([5, 6], dtype="timedelta64[s]"),
        ["5", "6"],
    ],
)
def test_bad_wave_periods_are_refused(periods):
    with pytest.raises(ValueError, match="Wave periods"):
        drag_band_flags(periods, [10.0])


@pytest.mark.parametrize(
    "natural",
    [True, np.bool_(True), None, np.nan, np.inf, 0.0, -1.0, 5 + 0j, "10",
     np.timedelta64(10, "s"), np.datetime64("2026-01-01")],
)
def test_bad_natural_periods_are_refused(natural):
    with pytest.raises((TypeError, ValueError), match="natural period"):
        drag_band_flags([5.0, 10.0], [natural])
