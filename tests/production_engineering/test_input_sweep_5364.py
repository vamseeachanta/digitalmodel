"""Input sweep #5364 (PRO-58): ESP sizing refuses NaN and negative heads."""

import math

import pytest

from digitalmodel.production_engineering.esp_pump_hydraulics import size_esp

# 150 stages in a 140-stage housing: fails on stage count.
BASE = dict(
    flow_rate_m3_per_day=1200.0, dynamic_fluid_level_m=1800.0,
    pump_setting_depth_m=2500.0, wellhead_pressure_kpa=2000.0,
    specific_gravity=0.85, tubing_inner_diameter_m=0.076,
    head_per_stage_m=15.0, bhp_per_stage_hp=0.5, max_stages=140,
    motor_rating_hp=250.0, min_rate_m3_per_day=600.0,
    max_rate_m3_per_day=2000.0, hazen_williams_c=120.0,
)


def test_valid_case_keeps_its_answer():
    r = size_esp(**BASE)
    assert r.stages_required > 140
    assert r.screening_status == "fail"


@pytest.mark.parametrize(
    "name, value",
    [
        ("dynamic_fluid_level_m", -1800.0),  # main: head reduced, stages fit, pass
        ("wellhead_pressure_kpa", -2000.0),  # main: discharge head < 0, pass
        ("dynamic_fluid_level_m", math.nan),
        ("motor_rating_hp", math.nan),
        ("motor_rating_hp", -250.0),
        ("max_rate_m3_per_day", math.nan),
        ("flow_rate_m3_per_day", -1200.0),
        ("hazen_williams_c", math.nan),
    ],
)
def test_bad_input_is_refused(name, value):
    with pytest.raises(ValueError, match=name):
        size_esp(**dict(BASE, **{name: value}))
