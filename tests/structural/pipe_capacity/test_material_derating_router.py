"""The unsourced "Other" curve is refused; named families retain factor 1."""

from copy import deepcopy
import re

import pytest

from digitalmodel.structural.pipe_capacity.custom.MaterialProperties import MaterialProperties


REFUSAL = (
    "temperature de-rating for Code 'Other' is not implemented because the "
    "former curve has no documented source; see DNV-OS-F101 (October 2013), "
    "Figure 2 for C-Mn de-rating. No replacement calculation is provided."
)
NAMED_CODES = [
    "ASME B31.8",
    "API STD 2RD-2013",
    "API RP 1111-2009",
    "API RP 16Q",
    "API TR 5C3",
    "30 CFR Part 250",
]


@pytest.mark.parametrize("properties", [
    {},
    {"temperature": 150.0, "S": 65000.0, "U": 77000.0},
])
def test_other_code_fails_closed(properties):
    data = {"Code": "Other", **properties}
    original = deepcopy(data)
    with pytest.raises(NotImplementedError, match="^" + re.escape(REFUSAL) + "$"):
        MaterialProperties({}).temperatureDerating(data)
    assert data == original


@pytest.mark.parametrize("pipe_flag", ["Outer_Pipe", "Inner_Pipe"])
def test_setup_other_code_fails_before_mutation(pipe_flag):
    cfg = {"Design": [{"Code": [{pipe_flag: "Other"}]}]}
    original = deepcopy(cfg)
    with pytest.raises(NotImplementedError, match="^" + re.escape(REFUSAL) + "$"):
        MaterialProperties(cfg).set_up_temperature_derating(pipe_flag)
    assert cfg == original


@pytest.mark.parametrize("code", NAMED_CODES)
def test_routed_codes_keep_unit_factor(code):
    data = {"Code": code}
    result = MaterialProperties({}).temperatureDerating(data)
    assert result is data
    assert result == {"Code": code, "temperature_derating": 1}


@pytest.mark.parametrize("pipe_flag", ["Outer_Pipe", "Inner_Pipe"])
@pytest.mark.parametrize("code", NAMED_CODES)
def test_setup_routed_codes_keep_unit_factor(code, pipe_flag):
    cfg = {"Design": [{"Code": [{pipe_flag: code}]}]}
    MaterialProperties(cfg).set_up_temperature_derating(pipe_flag)
    assert cfg["Design"][0]["Material"]["temperature_derating"] == {
        pipe_flag: {code: 1}
    }
