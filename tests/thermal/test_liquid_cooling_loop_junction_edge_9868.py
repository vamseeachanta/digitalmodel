"""Junction exactly on its limit counts as on it, not over it (#9868)."""

from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.thermal.liquid_cooling_loop import liquid_cooling_loop_screen

ONE_BRANCH = [[{"length_m": 12.0, "diameter_m": 0.0254, "roughness_m": 1.5e-6}]]


def _screen(supply, rise, r_cp, power, limit):
    return liquid_cooling_loop_screen(
        it_load_kw=100.0, coolant="water", supply_temp_c=supply, target_dt_c=rise,
        branch_segments=ONE_BRANCH, k_factors=[4.0],
        coldplate_thermal_resistance_c_per_w=r_cp, chip_power_w=power, junction_limit_c=limit,
    )


def _junction_flags(r):
    return [f for f in r["flags"] if f.startswith("junction")]


@pytest.mark.parametrize("supply, rise, r_cp, power, limit", [
    (23.0, 5.0, 0.07, 1100.0, 105.0),   # 28 + 77 = 105, float gives 105.00000000000001
    (20.0, 5.0, 0.14, 700.0, 123.0),    # 25 + 98 = 123, float gives 123.00000000000001
    (np.int32(23), np.int32(5), 0.07, np.int32(1100), np.int32(105)),
])
def test_junction_on_the_limit_has_zero_headroom_and_no_flag(supply, rise, r_cp, power, limit):
    r = _screen(supply, rise, r_cp, power, limit)
    assert r["temperatures"]["junction_headroom_k"] == 0.0
    assert _junction_flags(r) == []


def test_junction_just_over_the_limit_still_fails():
    r = _screen(23.0, 5.0, 0.07, 1100.0, 104.99)
    assert r["temperatures"]["junction_headroom_k"] == pytest.approx(-0.01)
    assert _junction_flags(r) == ["junction 105.0 degC exceeds the 105.0 degC limit"]


def test_junction_just_under_the_limit_keeps_its_headroom():
    r = _screen(23.0, 5.0, 0.07, 1100.0, 105.01)
    assert r["temperatures"]["junction_headroom_k"] == pytest.approx(0.01)
    assert _junction_flags(r) == []


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), True, np.bool_(True), None, "105", 1j])
def test_junction_limit_refuses_non_real_values(bad):
    if bad is None:  # None means no limit given: headroom is not established
        r = _screen(23.0, 5.0, 0.07, 1100.0, None)
        assert r["temperatures"]["junction_headroom_k"] is None
        return
    with pytest.raises(ValueError):
        _screen(23.0, 5.0, 0.07, 1100.0, bad)
