"""Tests for the ABS data-centre emergency power and bilge screen (#6494 B)."""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.power.datacenter.abs_emergency_bilge import (
    bilge_pumps_ok,
    emergency_duration_required_h,
    emergency_power_ok,
)


def test_required_duration_by_unit_type():
    assert emergency_duration_required_h("offshore") == 18.0  # 1/9 iii
    assert emergency_duration_required_h("barge_near_shore") == 6.0  # 2/16, 2/17
    assert emergency_duration_required_h("jetty_moored_barge") == 1.0  # 2/21.2


def test_unknown_unit_type_refused():
    with pytest.raises(ValueError):
        emergency_duration_required_h("ship")
    with pytest.raises(TypeError):
        emergency_duration_required_h(None)


def test_offshore_takeover_within_45_s_and_18_h():
    assert emergency_power_ok("offshore", duration_h=18, takeover_s=45) is True
    assert emergency_power_ok("offshore", duration_h=18, takeover_s=45.1) is False
    assert emergency_power_ok("offshore", duration_h=17.9, takeover_s=30) is False


def test_offshore_needs_takeover_time():
    with pytest.raises(ValueError):
        emergency_power_ok("offshore", duration_h=18)


def test_barge_durations():
    assert emergency_power_ok("barge_near_shore", duration_h=6) is True
    assert emergency_power_ok("barge_near_shore", duration_h=5.9) is False
    assert emergency_power_ok("jetty_moored_barge", duration_h=1) is True
    assert emergency_power_ok("jetty_moored_barge", duration_h=0.99) is False


def test_numpy_scalars_accepted():
    assert emergency_power_ok("offshore", np.int32(18), takeover_s=np.float64(45)) is True
    assert bilge_pumps_ok([np.int32(11), np.float32(12.0)], True) is True


@pytest.mark.parametrize("bad", [math.nan, math.inf, -1.0])
def test_bad_duration_refused(bad):
    with pytest.raises(ValueError):
        emergency_power_ok("barge_near_shore", duration_h=bad)


@pytest.mark.parametrize("bad", [True, None, "6", np.bool_(True)])
def test_non_numeric_duration_refused(bad):
    with pytest.raises(TypeError):
        emergency_power_ok("barge_near_shore", duration_h=bad)


def test_two_pumps_of_11_m3h_needed_when_cooling_water_below_deck():
    assert bilge_pumps_ok([11.0, 11.0], True) is True
    assert bilge_pumps_ok([11.0, 10.9], True) is False
    assert bilge_pumps_ok([20.0], True) is False
    assert bilge_pumps_ok([5.0, 11.0, 11.0], True) is True


def test_bilge_rule_not_applicable_without_cooling_water_below_deck():
    assert bilge_pumps_ok([], False) is True


@pytest.mark.parametrize("bad", [[math.nan, 11.0], [11.0, None], [11.0, True], "11,11"])
def test_bad_pump_capacities_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        bilge_pumps_ok(bad, True)


def test_below_deck_flag_must_be_bool():
    with pytest.raises(TypeError):
        bilge_pumps_ok([11.0, 11.0], 1)
