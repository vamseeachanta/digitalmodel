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
    """5 surviving x 150 kips x 4.44822 = 3336.165 kN; 2662.0 / 3336.165 = 0.797922."""
    out = check_rig_capability(2662.0, _rig(), n_fail=1)
    assert out.capacity_kn == pytest.approx(5 * 150.0 * KIPS_TO_KN, rel=1e-12)
    assert out.utilization == pytest.approx(0.797922165, rel=1e-8)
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


@pytest.mark.parametrize("rating", [-150, 0, math.nan, math.inf])
@pytest.mark.parametrize("basis", ["per_unit", "system"])
def test_invalid_capacity_cannot_pass(rating, basis):
    rig = _rig()
    rig.tensioner_capacity_kips = rating
    rig.tensioner_capacity_basis = basis
    with pytest.raises(ValueError, match="tensioner_capacity_kips"):
        check_rig_capability(2662, rig, n_fail=1)
