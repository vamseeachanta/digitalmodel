"""The unsourced "Other" curve is refused; named families retain factor 1."""

from copy import deepcopy
import re

import numpy as np
import pytest

from digitalmodel.asset_integrity.custom.MaterialProperties import MaterialProperties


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


# A design temperature inside the 250 degF no-de-rating domain (#3279 A79).
TEMPERATURE = {"Ambient": {"Outer_Pipe": 50, "Inner_Pipe": 50},
               "Operating": {"Outer_Pipe": 82, "Inner_Pipe": 82}}


@pytest.mark.parametrize("code", NAMED_CODES)
def test_routed_codes_keep_unit_factor(code):
    data = {"Code": code, "temperature": 82}
    result = MaterialProperties({}).temperatureDerating(data)
    assert result is data
    assert result == {"Code": code, "temperature": 82, "temperature_derating": 1}


@pytest.mark.parametrize("pipe_flag", ["Outer_Pipe", "Inner_Pipe"])
@pytest.mark.parametrize("code", NAMED_CODES)
def test_setup_routed_codes_keep_unit_factor(code, pipe_flag):
    cfg = {"Design": [{"Code": [{pipe_flag: code}], "Temperature": TEMPERATURE}]}
    MaterialProperties(cfg).set_up_temperature_derating(pipe_flag)
    assert cfg["Design"][0]["Material"]["temperature_derating"] == {
        pipe_flag: {code: 1}
    }


@pytest.mark.parametrize("temperature", [np.timedelta64(2, "D"), 10**400])
def test_unusable_temperature_refused_by_name(temperature):
    with pytest.raises(ValueError, match="temperature"):
        MaterialProperties({}).temperatureDerating(
            {"Code": "ASME B31.8", "temperature": temperature}
        )


def test_misspelled_pipe_cannot_hide_maximum_temperature():
    # Operating 82 degF alone would qualify, but 500 exceeds the 250 degF limit.
    condition = {
        "Code": [{"Outer_Pipe": "ASME B31.8"}],
        "Temperature": {"Operating": {"Outer_Pipe": 82}, "Maximum": {"Outer_pipe": 500}},
    }
    with pytest.raises(ValueError, match="Outer_pipe"):
        MaterialProperties({"Design": [condition]}).set_up_temperature_derating("Outer_Pipe")
    assert "Material" not in condition


def test_pipe_mass_requires_consistent_wall_and_bore_areas():
    section = {"A": 1, "Ai": 20, "Ao": 30}
    design = {"InternalFluid": {"Outer_Pipe": 0}, "ExternalFluid": {"Outer_Pipe": 0}}
    cfg = {
        "Outer_Pipe": {
            "Material": {"Material": "steel"},
            "Manufacturing": {"Coupling Mass Ratio": 0},
            "section_properties": {"pipe": section},
        },
        "Material": {"steel": {"Rho": 0.28}},
        "Design": [design],
    }
    material = MaterialProperties(cfg)
    with pytest.raises(ValueError, match="Ao"):
        material.evaluate_mass_and_weight_properties("Outer_Pipe")
    assert "mass" not in design
    # Annulus area 30 - 20 = 10 in², 12 in/ft, density 0.28 lb/in³.
    section["A"] = 10
    material.evaluate_mass_and_weight_properties("Outer_Pipe")
    assert design["mass"]["wet"] == pytest.approx(33.6)


UNROUTED_CODE = "DNV-OS-F101-2013"
UNROUTED_MESSAGE = f"no temperature de-rating route for Code {UNROUTED_CODE!r}"
INVALID_CODES = [
    ("ASME B310", "no temperature de-rating route for Code 'ASME B310'"),
    ("30 CFR Part 2500", "no temperature de-rating route for Code '30 CFR Part 2500'"),
    ("API RP 16QQ", "no temperature de-rating route for Code 'API RP 16QQ'"),
    ("ASME Section VIII", "no temperature de-rating route for Code 'ASME Section VIII'"),
    ("API 579-1/ASME FFS-1", "no temperature de-rating route for Code 'API 579-1/ASME FFS-1'"),
    (UNROUTED_CODE, UNROUTED_MESSAGE),
    (None, "Code None must be a string"),
    (["ASME"], "Code ['ASME'] must be a string"),
]


@pytest.mark.parametrize(("code", "message"), INVALID_CODES)
def test_invalid_code_refused_directly(code, message):
    data = {"Code": code, "temperature": 82}
    original = deepcopy(data)
    with pytest.raises(ValueError, match="^" + re.escape(message) + "$"):
        MaterialProperties({}).temperatureDerating(data)
    assert data == original


@pytest.mark.parametrize("pipe_flag", ["Outer_Pipe", "Inner_Pipe"])
@pytest.mark.parametrize(("code", "message"), INVALID_CODES)
def test_setup_invalid_code_refused_before_write(pipe_flag, code, message):
    cfg = {"Design": [{"Code": [{pipe_flag: code}]}]}
    original = deepcopy(cfg)
    with pytest.raises(ValueError, match="^" + re.escape(message) + "$"):
        MaterialProperties(cfg).set_up_temperature_derating(pipe_flag)
    assert cfg == original


@pytest.mark.parametrize("pipe_flag", ["Outer_Pipe", "Inner_Pipe"])
@pytest.mark.parametrize("same_condition", [True, False], ids=["same-load", "next-load"])
def test_mixed_codes_refused_before_first_write(pipe_flag, same_condition):
    first = {"Code": [{pipe_flag: NAMED_CODES[0]}]}
    cfg = {"Design": [first]}
    invalid = {pipe_flag: UNROUTED_CODE}
    if same_condition:
        first["Code"].append(invalid)
    else:
        cfg["Design"].append({"Code": [invalid]})

    original = deepcopy(cfg)
    with pytest.raises(ValueError, match="^" + re.escape(UNROUTED_MESSAGE) + "$"):
        MaterialProperties(cfg).set_up_temperature_derating(pipe_flag)
    assert cfg == original


@pytest.mark.parametrize("pipe_flag", ["Outer_Pipe", "Inner_Pipe"])
def test_setup_keeps_family_substrings_and_load_destinations(pipe_flag):
    codes = ["per ASME B31.4", "API RP 16Q-2017"]
    cfg = {"Design": [{"Code": [{pipe_flag: code}], "Temperature": TEMPERATURE}
                      for code in codes]}
    MaterialProperties(cfg).set_up_temperature_derating(pipe_flag)
    for condition, code in zip(cfg["Design"], codes, strict=True):
        assert condition["Material"]["temperature_derating"] == {pipe_flag: {code: 1}}


@pytest.mark.parametrize("refusing_pipe", ["Inner_Pipe", "Outer_Pipe"])
@pytest.mark.parametrize(("code", "error", "message"), [
    (UNROUTED_CODE, ValueError, UNROUTED_MESSAGE),
    (None, ValueError, "Code None must be a string"),
    ("Other", NotImplementedError, REFUSAL),
])
def test_evaluation_refuses_code_before_either_pipe_is_modified(refusing_pipe, code, error, message):
    pipe = {
        "Material": {"Material": "steel"},
        "Manufacturing": {"Coupling Mass Ratio": 0.1},
        "section_properties": {"pipe": {"A": 2, "Ai": 3, "Ao": 5}},
    }
    routed = {"Outer_Pipe": NAMED_CODES[0], "Inner_Pipe": NAMED_CODES[1]}
    condition = {
        "Code": [routed],
        "InternalFluid": {"Outer_Pipe": 1, "Inner_Pipe": 1},
        "ExternalFluid": {"Outer_Pipe": 1, "Inner_Pipe": 1},
    }
    cfg = {
        "Outer_Pipe": pipe,
        "Inner_Pipe": deepcopy(pipe),
        "Material": {"steel": {"Rho": 1}},
        "Design": [condition, deepcopy(condition)],
    }
    cfg["Design"][1]["Code"].append({**routed, refusing_pipe: code})
    original = deepcopy(cfg)

    with pytest.raises(error, match=re.escape(message)):
        MaterialProperties(cfg).evaluate_material_properties()
    assert cfg == original
