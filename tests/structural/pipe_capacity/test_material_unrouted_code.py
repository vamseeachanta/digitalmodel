"""Temperature de-rating router refuses an unrouted code (#4349 leftover, #4412)."""

import pytest

from digitalmodel.structural.pipe_capacity.custom.MaterialProperties import (
    MaterialProperties,
)


def _cfg(code):
    return {"Design": [{"Code": [{"Outer_Pipe": code}]}]}


def test_unrouted_code_is_refused_by_name_before_any_write():
    cfg = _cfg("DNV-OS-F101-2013")
    with pytest.raises(ValueError, match="'DNV-OS-F101-2013'"):
        MaterialProperties(cfg).set_up_temperature_derating(pipe_flag="Outer_Pipe")
    assert cfg == _cfg("DNV-OS-F101-2013")


def test_routed_code_still_returns_unit_derating():
    result = MaterialProperties(_cfg("API RP 1111-2009")).temperatureDerating(
        {"Code": "API RP 1111-2009"})
    assert result["temperature_derating"] == 1
