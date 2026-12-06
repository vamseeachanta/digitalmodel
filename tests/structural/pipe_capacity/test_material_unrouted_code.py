"""Temperature de-rating router refuses an unrouted code (#4349 leftover, #4412)."""

import pytest

from digitalmodel.structural.pipe_capacity.custom.MaterialProperties import (
    MaterialProperties,
)


# Compatibility value from make_api_rp_1111_cfg in
# tests/structural/pipe_capacity/test_pipe_capacity_common.py:188.
API_RP_1111_FACTOR = 1.0


def _cfg(*codes):
    return {"Design": [{"Code": [{"Outer_Pipe": code} for code in codes]}]}


def test_single_unrouted_code_is_named_and_leaves_design_unchanged():
    cfg = _cfg("DNV-OS-F101-2013")
    with pytest.raises(ValueError, match="'DNV-OS-F101-2013'"):
        MaterialProperties(cfg).set_up_temperature_derating(pipe_flag="Outer_Pipe")
    assert cfg == _cfg("DNV-OS-F101-2013")


def test_later_unrouted_code_leaves_only_the_earlier_factor():
    routed = "API RP 1111-2009"
    unrouted = "DNV-OS-F101-2013"
    cfg = _cfg(routed, unrouted)
    with pytest.raises(ValueError, match=repr(unrouted)):
        MaterialProperties(cfg).set_up_temperature_derating(pipe_flag="Outer_Pipe")
    factors = cfg["Design"][0]["Material"]["temperature_derating"]["Outer_Pipe"]
    assert factors == {routed: API_RP_1111_FACTOR}


def test_routed_code_still_returns_unit_derating():
    result = MaterialProperties(_cfg("API RP 1111-2009")).temperatureDerating(
        {"Code": "API RP 1111-2009"})
    assert result["temperature_derating"] == API_RP_1111_FACTOR
