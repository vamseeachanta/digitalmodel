"""Code-review fixes from the current_loads module report (#7986)."""

from datetime import datetime

import numpy as np
import pytest

from digitalmodel.current_loads import (
    SumProfile,
    linear_shear_profile,
    reference_spread,
    slab_profile,
    spread_summary,
)


def test_nested_sum_profile_keeps_inner_breakpoints():
    """F1: V = 0.5 + 0.5 (1 - s/30) above 30 m and 0.5 below, d = 100 m.

    Hand integrals: I0 = int V^2 ds = 30 (1 + 0.5 + 0.25) / 3 + 70 x 0.25 = 35.0 m^3/s^2,
    I1 = int s V^2 ds = 1343.75 m^4/s^2 (piecewise polynomial, worked in the report).
    """
    inner = SumProfile((slab_profile(0.5, 100.0), linear_shear_profile(0.5, 100.0, 0.0, 30.0)))
    nested = SumProfile((inner,))
    i0, i1 = nested.integrals(0.0, 100.0)
    assert i0 == pytest.approx(35.0, rel=1e-12)
    assert i1 == pytest.approx(1343.75, rel=1e-12)


def test_spread_summary_refuses_zero_force_with_value_error():
    """F2: at zero current every load is zero, so the max/min ratio is undefined."""
    with pytest.warns(UserWarning):
        rows = reference_spread(surface_speed=0.0)
    with pytest.raises(ValueError, match="zero"):
        spread_summary(rows)


@pytest.mark.parametrize("depth", [float("nan"), None])
def test_tabulated_depth_must_be_finite(depth):
    from digitalmodel.current_loads import TabulatedProfile

    with pytest.raises(ValueError, match="depths"):
        TabulatedProfile((0, depth, 100), (1, 0.5, 0), 100)


@pytest.mark.parametrize("value", [
    float("nan"), float("inf"), -float("inf"), None, True, np.bool_(True), np.ma.masked,
    np.timedelta64(1, "s"), np.datetime64("2026-01-01"), datetime(2026, 1, 1), 1 + 0j, "1",
])
@pytest.mark.parametrize("field", ["force", "moment_seabed"])
@pytest.mark.parametrize("position", [0, 1, 2])
def test_spread_summary_refuses_nonfinite_or_nonreal_loads(field, value, position):
    from dataclasses import replace

    with pytest.warns(UserWarning):
        row = reference_spread()[0]
    rows = [row, row, row]
    rows[position] = replace(row, load=replace(row.load, **{field: value}))
    with pytest.raises(ValueError, match="total-current"):
        spread_summary(rows)


def test_spread_summary_accepts_numpy_integer_loads():
    from dataclasses import replace

    with pytest.warns(UserWarning):
        row = reference_spread()[0]
    small = replace(row, load=replace(row.load, force=np.int32(2), moment_seabed=np.int32(4)))
    big = replace(row, load=replace(row.load, force=np.int32(6), moment_seabed=np.int32(8)))
    summary = spread_summary([small, big])
    assert (summary["force_ratio"], summary["moment_ratio"]) == (3.0, 2.0)
