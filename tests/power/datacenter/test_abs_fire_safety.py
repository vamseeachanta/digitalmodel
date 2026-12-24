"""Tests for the ABS data-centre server-space fire-safety screen (#6494 A)."""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.power.datacenter.abs_fire_safety import (
    battery_requirements_apply,
    escape_route_ok,
    manual_call_point_ok,
    portable_extinguisher_count,
    server_space_category,
)


def test_category_a_from_transformer_above_10_kva():
    assert server_space_category(oil_transformer_kva=10.5) == "category_a"
    assert server_space_category(oil_transformer_kva=10) == "server_space"


def test_category_a_from_coolant_flash_point_below_135_c():
    assert server_space_category(coolant_flash_point_c=134.9) == "category_a"
    assert server_space_category(coolant_flash_point_c=135) == "server_space"


def test_battery_above_20_kwh_makes_other_machinery_space():
    assert server_space_category(li_ion_battery_kwh=20.1) == "other_machinery"
    assert server_space_category(li_ion_battery_kwh=20) == "server_space"
    # Category A outranks the battery rule.
    assert (
        server_space_category(oil_transformer_kva=50, li_ion_battery_kwh=100)
        == "category_a"
    )


def test_battery_thresholds_in_and_out_of_control_station():
    assert battery_requirements_apply(20.0) is False
    assert battery_requirements_apply(np.float64(20.01)) is True
    assert battery_requirements_apply(2.0, in_control_station=True) is False
    assert battery_requirements_apply(np.int32(3), in_control_station=True) is True


@pytest.mark.parametrize(
    "area, count",
    [(0, 1), (249.9, 1), (250.1, 2), (1600, 2), (1601, 4), (2500, 4),
     (2501, 6), (3500, 6), (3501, 8), (np.int32(4000), 8)],
)
def test_extinguisher_count_by_floor_area(area, count):
    assert portable_extinguisher_count(area) == count


def test_extinguisher_count_at_exactly_250_takes_higher_count():
    # The edition leaves 250 m2 unset; the screen assumes the higher count.
    assert portable_extinguisher_count(250) == 2


def test_manual_call_point_and_escape_route_limits():
    assert manual_call_point_ok(20.0) is True
    assert manual_call_point_ok(20.01) is False
    assert escape_route_ok(width_m=0.71, dead_end_m=7.0) is True
    assert escape_route_ok(width_m=0.70, dead_end_m=0.0) is False
    assert escape_route_ok(width_m=1.2, dead_end_m=7.1) is False


@pytest.mark.parametrize(
    "bad", [math.nan, math.inf, -1.0, True, None, "250", np.float64("nan")]
)
def test_bad_inputs_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        portable_extinguisher_count(bad)
    with pytest.raises((TypeError, ValueError)):
        manual_call_point_ok(bad)


@pytest.mark.parametrize("bad", [math.nan, -5, False, "10", np.bool_(True)])
def test_category_inputs_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        server_space_category(oil_transformer_kva=bad)
    with pytest.raises((TypeError, ValueError)):
        battery_requirements_apply(bad)


def test_control_station_flag_must_be_bool():
    with pytest.raises(TypeError):
        battery_requirements_apply(5.0, in_control_station=1)


@pytest.mark.parametrize("energy", [0, 1.0, 10.0, 20.0, np.int64(10), np.float32(0.5), 500.0])
def test_barge_battery_requirements_apply_at_any_energy(energy):
    # 2/13 (data-centre barge within 5 NM): recognised standard and
    # third-party certification for every lithium-ion battery, no threshold.
    assert battery_requirements_apply(energy, data_centre_barge=True) is True
    assert battery_requirements_apply(energy, in_control_station=True, data_centre_barge=True) is True


def test_offshore_battery_threshold_unchanged_without_barge_flag():
    assert battery_requirements_apply(10.0) is False
    assert battery_requirements_apply(20.000001) is True


@pytest.mark.parametrize("bad", [math.nan, -1.0, None, "10", np.bool_(True)])
def test_barge_battery_still_refuses_bad_energy(bad):
    with pytest.raises((TypeError, ValueError)):
        battery_requirements_apply(bad, data_centre_barge=True)


@pytest.mark.parametrize("flag", [1, np.bool_(True), None, "yes"])
def test_barge_flag_must_be_bool(flag):
    with pytest.raises(TypeError):
        battery_requirements_apply(5.0, data_centre_barge=flag)


def test_battery_limit_cites_only_the_clauses_that_set_it():
    from pathlib import Path

    import digitalmodel.power.datacenter.abs_fire_safety as mod

    line = next(s for s in Path(mod.__file__).read_text(encoding="utf-8").splitlines()
                if s.startswith("LI_ION_KWH_LIMIT"))
    assert "2/13" not in line
