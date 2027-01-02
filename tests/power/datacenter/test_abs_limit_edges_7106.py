"""ABS data-centre screens: a value on a clause limit counts as on it (#7106).

Each limit value is built the way a caller builds it, by adding decimal steps,
so it lands one or a few floating-point steps off the limit. Judged through
``digitalmodel.common.limits`` (1e-9 relative), it reads as the limit itself;
1e-6 relative past the limit still reads as past it.
"""

from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.power.datacenter.abs_emergency_bilge import bilge_pumps_ok, emergency_power_ok
from digitalmodel.power.datacenter.abs_fire_safety import (
    battery_requirements_apply,
    escape_route_ok,
    manual_call_point_ok,
    portable_extinguisher_count,
    server_space_category,
)
from digitalmodel.power.datacenter.abs_notation_survey import (
    barge_notation_ok,
    part_7b_surveys_apply,
    uwild_in_lieu_of_drydocking,
)


def steps(step: float, count: int) -> float:
    """Running total of ``count`` steps, as a caller's loop adds them."""
    total = 0.0
    for _ in range(count):
        total += step
    return total


def test_built_values_sit_off_their_limits():
    # Guards the tests below: each value really is off the limit in binary.
    assert steps(0.1, 10) < 1.0 and steps(0.1, 60) < 6.0 and steps(0.1, 180) < 18.0
    assert steps(0.1, 450) > 45.0 and steps(1.1, 10) < 11.0 and steps(0.071, 10) < 0.71
    assert steps(0.7, 10) > 7.0 and steps(0.1, 200) > 20.0 and steps(0.1, 2500) < 250.0
    assert steps(0.1, 100) < 10.0 and steps(1.35, 100) < 135.0 and steps(0.1, 20) > 2.0
    assert steps(0.1, 50) < 5.0


@pytest.mark.parametrize(
    ("unit_type", "duration", "takeover"),
    [
        ("jetty_moored_barge", steps(0.1, 10), None),  # 1 h, 2/21.2
        ("barge_near_shore", steps(0.1, 60), None),  # 6 h, 2/16, 2/17
        ("offshore", steps(0.1, 180), 30.0),  # 18 h, 1/9 iii
        ("offshore", 18.0, steps(0.1, 450)),  # 45 s, 1/9 ii
        ("barge_near_shore", np.float32(6.0), np.int32(45)),
    ],
)
def test_emergency_supply_on_its_limit_passes(unit_type, duration, takeover):
    assert emergency_power_ok(unit_type, duration, takeover) is True


def test_emergency_supply_past_its_limit_fails():
    assert emergency_power_ok("jetty_moored_barge", 1.0 * (1 - 1e-6)) is False
    assert emergency_power_ok("offshore", 18.0, 45.0 * (1 + 1e-6)) is False


def test_bilge_pumps_of_11_m3h_built_from_steps_count():
    pump = steps(1.1, 10)
    assert bilge_pumps_ok([pump, pump], True) is True
    assert bilge_pumps_ok(np.array([pump, pump]), True) is True
    assert bilge_pumps_ok([pump, 11.0 * (1 - 1e-6)], True) is False


def test_escape_route_and_call_point_on_their_limits():
    assert escape_route_ok(steps(0.071, 10), 0.0) is True  # 0.71 m, 2/11
    assert escape_route_ok(1.0, steps(0.7, 10)) is True  # 7 m, 2/11
    assert manual_call_point_ok(steps(0.1, 200)) is True  # 20 m, 1/6.4
    assert escape_route_ok(0.71 * (1 - 1e-6), 0.0) is False
    assert escape_route_ok(1.0, 7.0 * (1 + 1e-6)) is False
    assert manual_call_point_ok(20.0 * (1 + 1e-6)) is False


@pytest.mark.parametrize(
    ("area", "count"),
    [
        (steps(0.1, 2500), 2),  # 250 m2: the screen's stated count at the limit
        (250.0 * (1 - 1e-6), 1),
        (steps(0.1, 16000) * (1 + 1e-12), 2),  # 1600 m2 is not above 1600
        (1600.0 * (1 + 1e-6), 4),
        (2500.0 * (1 + 1e-12), 4),
        (3500.0 * (1 + 1e-12), 6),
        (3500.0 * (1 + 1e-6), 8),
    ],
)
def test_extinguisher_count_on_each_step(area, count):
    assert portable_extinguisher_count(area) == count


def test_server_space_thresholds_on_their_limits():
    # 1/6.1 vi and vii: above 10 kVA, below 135 degC; on the limit is neither.
    assert server_space_category(oil_transformer_kva=10.0 * (1 + 1e-12)) == "server_space"
    assert server_space_category(coolant_flash_point_c=steps(1.35, 100)) == "server_space"
    assert server_space_category(oil_transformer_kva=10.0 * (1 + 1e-6)) == "category_a"
    assert server_space_category(coolant_flash_point_c=135.0 * (1 - 1e-6)) == "category_a"
    # 1/6.1 viii, 1/8: above 20 kWh, above 2 kWh in a control station.
    assert battery_requirements_apply(steps(0.1, 200)) is False
    assert battery_requirements_apply(steps(0.1, 20), in_control_station=True) is False
    assert battery_requirements_apply(20.0 * (1 + 1e-6)) is True


def test_notation_and_survey_limits_on_their_limits():
    assert barge_notation_ok(5.0 * (1 + 1e-12), 36) is True  # 5 NM, 2/2.1
    assert barge_notation_ok(5.0 * (1 + 1e-6), 36) is False
    assert part_7b_surveys_apply(steps(0.1, 50)) is True  # 5 years, 4/3.3.2
    assert part_7b_surveys_apply(5.0 * (1 - 1e-6)) is False
    assert uwild_in_lieu_of_drydocking(4, steps(0.1, 200), years_on_station=steps(0.1, 50)) is True
    assert uwild_in_lieu_of_drydocking(4, 20.0 * (1 + 1e-6), years_on_station=5.0) is False
