"""Tensioner counts and demand in the API RP 16Q tension chain (#7102).

Synthetic inputs; hand values in each docstring.
"""
from __future__ import annotations

import math
from types import SimpleNamespace

import pytest

from digitalmodel.drilling_riser.adapter import KIPS_TO_KN
from digitalmodel.drilling_riser.assembly import (
    check_rig_capability,
    minimum_top_tension_16q,
    tensioner_system_factor,
)


def _rig():
    # Synthetic row: 6 direct-acting units of 150 kips each.
    return SimpleNamespace(rig_ref="synthetic", tensioner_type="direct-acting",
                           n_tensioners=6, n_tension_wires=None,
                           tensioner_capacity_kips=150.0,
                           tensioner_capacity_basis="per_unit")


def test_hand_value_with_one_unit_lost():
    """6 installed x 150 kips x 4.44822 = 4003.398 kN for a failure-adjusted setting."""
    out = check_rig_capability(2662.0, _rig(), n_fail=1)
    assert out.capacity_kn == pytest.approx(6 * 150.0 * KIPS_TO_KN, rel=1e-12)
    assert out.utilization == pytest.approx(2662 / 4003.398, rel=1e-8)
    assert out.verdict == "PASS"


@pytest.mark.parametrize("n_fail", [-1, 1.5, True, math.nan, "1"])
def test_rig_check_refuses_a_failure_count_that_is_not_a_whole_count(n_fail):
    """n_fail = -1 counted 7 surviving units of 6 installed (4670.631 kN) and read PASS."""
    with pytest.raises((ValueError, TypeError), match="n_fail"):
        check_rig_capability(2662.0, _rig(), n_fail=n_fail)


@pytest.mark.parametrize("demand", [-5.0, math.nan, math.inf])
def test_rig_check_refuses_a_negative_or_non_finite_demand(demand):
    """A negative demand read PASS; a NaN demand read EXCEEDS with no reason."""
    with pytest.raises(ValueError, match="min_top_tension_kn"):
        check_rig_capability(demand, _rig(), n_fail=1)


@pytest.mark.parametrize(
    "n_units,n_fail",
    [(8, 1.5), (8.9, 1), (True, 0), (8, True), (8, math.nan)],
)
def test_tensioner_factor_refuses_fractional_or_boolean_counts(n_units, n_fail):
    """n_fail = 1.5 was truncated to 1: 8 / (0.9 x 7) = 1.270, not the 1.5-unit loss asked for."""
    with pytest.raises(ValueError, match="must be a whole number"):
        tensioner_system_factor(n_units, n_fail, 0.9)


def test_whole_number_floats_are_still_accepted():
    """8.0 and 1.0 are whole counts: 8 / (0.9 x 7) = 1.2698413."""
    assert tensioner_system_factor(8.0, 1.0, 0.9) == pytest.approx(8.0 / 6.3, rel=1e-12)
    assert minimum_top_tension_16q(1000.0, n_units=8.0, n_fail=1.0, efficiency=0.9) == pytest.approx(
        1269.8412698, rel=1e-9)


@pytest.mark.parametrize("basis,rating", [("per_unit", 150), ("system", 900)])
def test_single_failure_allowance(basis, rating):
    # ABS drilling riser guidance (2017), Eq. 3.1. Five 600 kN lines at 90% deliver 2700 kN.
    rig = _rig()
    rig.tensioner_capacity_basis, rig.tensioner_capacity_kips = basis, rating
    setting = minimum_top_tension_16q(2700, n_units=6, n_fail=1, efficiency=.9)
    assert setting == pytest.approx(3600)
    result = check_rig_capability(setting, rig, n_fail=1)
    assert result.utilization == pytest.approx(3600 / (6 * 150 * KIPS_TO_KN))
    assert result.verdict == "PASS"


@pytest.mark.parametrize("rating", [0, -150, math.inf, math.nan])
def test_invalid_rating(rating):
    rig = _rig()
    rig.tensioner_capacity_kips = rating
    with pytest.raises(ValueError, match="capacity"):
        check_rig_capability(4000, rig, n_fail=1)


def test_fractional_installed_count():
    rig = _rig()
    rig.n_tensioners = 6.9
    with pytest.raises(ValueError, match="n_units"):
        check_rig_capability(3000, rig, n_fail=1)


def test_boolean_efficiency():
    with pytest.raises((ValueError, TypeError), match="efficiency"):
        minimum_top_tension_16q(2700, n_units=6, n_fail=1, efficiency=True)


def test_unadjusted_load_uses_survivors():
    result = check_rig_capability(4000, _rig(), n_fail=1, failure_adjusted=False)
    assert result.capacity_kn == pytest.approx(3336.165)
    assert result.verdict == "EXCEEDS"
