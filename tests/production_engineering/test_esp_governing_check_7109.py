# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""ESP screen: a failing check governs, including a rate below the pump minimum (#7109)."""

import pytest

from digitalmodel.production_engineering.esp_pump_hydraulics import size_esp

BASE = dict(dynamic_fluid_level_m=1000.0, pump_setting_depth_m=1200.0,
            wellhead_pressure_kpa=1000.0, specific_gravity=1.0,
            tubing_inner_diameter_m=0.062, head_per_stage_m=6.0, bhp_per_stage_hp=0.25,
            max_stages=250, motor_rating_hp=80.0, min_rate_m3_per_day=80.0,
            max_rate_m3_per_day=250.0)


def rate_check(result):
    return next(c for c in result.checks if c["name"] == "rate_within_range")


def test_rate_below_minimum_governs():
    # 50 m3/d against an 80 to 250 m3/d range: utilization 80 / 50 = 1.6.
    result = size_esp(flow_rate_m3_per_day=50.0, **BASE)
    assert result.screening_status == "fail"
    assert result.governing_check == "rate_within_range"
    assert rate_check(result)["utilization"] == pytest.approx(80.0 / 50.0, rel=1e-12)
    assert rate_check(result)["passes"] is False


def test_rate_inside_range_uses_the_nearer_bound():
    # 100 m3/d: max(100 / 250, 80 / 100) = 0.8, and the check passes.
    result = size_esp(flow_rate_m3_per_day=100.0, **BASE)
    assert rate_check(result)["utilization"] == pytest.approx(0.8, rel=1e-12)
    assert rate_check(result)["passes"] is True


def test_rate_at_minimum_passes_with_unit_utilization():
    result = size_esp(flow_rate_m3_per_day=80.0, **BASE)
    assert rate_check(result)["utilization"] == pytest.approx(1.0, rel=1e-12)
    assert rate_check(result)["passes"] is True


def test_zero_rate_with_positive_minimum_governs():
    result = size_esp(flow_rate_m3_per_day=0.0, **BASE)
    assert result.governing_check == "rate_within_range"
    assert rate_check(result)["utilization"] == float("inf")
    assert result.screening_status == "fail"
