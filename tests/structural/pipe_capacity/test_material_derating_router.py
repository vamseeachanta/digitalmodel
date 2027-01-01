"""The unsourced "Other" curve is refused; named families retain factor 1."""

from copy import deepcopy
import re

import pytest

from digitalmodel.structural.pipe_capacity.custom.MaterialProperties import MaterialProperties
from digitalmodel.structural.pipe_capacity.pipe_capacity import PipeCapacity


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


UNROUTED_CODE = "DNV-OS-F101-2013"
UNROUTED_MESSAGE = f"no temperature de-rating route for Code {UNROUTED_CODE!r}"
INVALID_CODES = [
    ("ASME Section VIII", "no temperature de-rating route for Code 'ASME Section VIII'"),
    ("API 579-1/ASME FFS-1", "no temperature de-rating route for Code 'API 579-1/ASME FFS-1'"),
    (UNROUTED_CODE, UNROUTED_MESSAGE),
    (None, "Code None must be a string"),
    (["ASME"], "Code ['ASME'] must be a string"),
]


@pytest.mark.parametrize(("code", "message"), INVALID_CODES)
def test_invalid_code_refused_directly(code, message):
    data = {"Code": code}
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
    cfg = {"Design": [{"Code": [{pipe_flag: code}]} for code in codes]}
    MaterialProperties(cfg).set_up_temperature_derating(pipe_flag)
    for condition, code in zip(cfg["Design"], codes, strict=True):
        assert condition["Material"]["temperature_derating"] == {pipe_flag: {code: 1}}


@pytest.fixture
def evaluation_config():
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
    return {
        "Outer_Pipe": pipe,
        "Inner_Pipe": deepcopy(pipe),
        "Material": {"steel": {"Rho": 1}},
        "Design": [condition, deepcopy(condition)],
    }


def test_missing_inner_pipe_preserves_outer_results(evaluation_config):
    cfg = evaluation_config
    del cfg["Inner_Pipe"]
    cfg["Design"] = cfg["Design"][:1]
    cfg["Design"][0]["Material"] = {"temperature_derating": {"Outer_Pipe": {NAMED_CODES[0]: 0.8}}}
    original = deepcopy(cfg)
    with pytest.raises(KeyError, match="Inner_Pipe"):
        MaterialProperties(cfg).evaluate_material_properties()
    assert cfg == original


@pytest.mark.parametrize("refusing_pipe", ["Inner_Pipe", "Outer_Pipe"])
@pytest.mark.parametrize(("code", "error", "message"), [
    (UNROUTED_CODE, ValueError, UNROUTED_MESSAGE),
    (None, ValueError, "Code None must be a string"),
    ("Other", NotImplementedError, REFUSAL),
])
def test_evaluation_refuses_code_before_either_pipe_is_modified(
    evaluation_config, refusing_pipe, code, error, message,
):
    cfg = evaluation_config
    routed = cfg["Design"][0]["Code"][0]
    cfg["Design"][1]["Code"].append({**routed, refusing_pipe: code})
    original = deepcopy(cfg)

    with pytest.raises(error, match=re.escape(message)):
        MaterialProperties(cfg).evaluate_material_properties()
    assert cfg == original


@pytest.mark.parametrize("code", [
    f"{UNROUTED_CODE} / {NAMED_CODES[0]}",
    f"{NAMED_CODES[1]} / dnv-st-f201",
])
def test_dnv_cannot_borrow_another_family_derating(code):
    data = {"Code": code}
    with pytest.raises(ValueError, match="no temperature de-rating route"):
        MaterialProperties({}).temperatureDerating(data)
    assert data == {"Code": code}


@pytest.mark.parametrize("position", [0, 1, 2])
def test_router_refuses_dnv_before_pipe_setup(position):
    # Synthetic single pipe with one unsupported selector among routed codes.
    codes = [{"Outer_Pipe": code} for code in NAMED_CODES[:3]]
    codes[position]["Outer_Pipe"] = UNROUTED_CODE
    cfg = {
        "Outer_Pipe": {
            "Material": {"Material": "steel", "Material_Grade": "sample",
                         "SMYS": 50000, "SMTS": 60000},
            "Geometry": {"Nominal_OD": 10, "Nominal_ID": None, "Design_WT": 0.5},
        },
        "Inner_Pipe": None,
        "Design": [{"Code": codes}],
    }
    original = deepcopy(cfg)
    with pytest.raises(ValueError, match=re.escape(UNROUTED_MESSAGE)):
        PipeCapacity().router(cfg)
    assert cfg == original


def test_missing_code_refused_explicitly():
    with pytest.raises(ValueError, match="Code"):
        MaterialProperties({}).temperatureDerating({})


@pytest.mark.parametrize("condition", [
    {}, {"Code": []}, {"Code": [{"Outer_Pipe": NAMED_CODES[0]}]},
])
def test_router_requires_code_for_each_active_pipe(condition):
    cfg = {"Outer_Pipe": {}, "Inner_Pipe": {}, "Design": [condition]}
    with pytest.raises(ValueError, match="Code"):
        PipeCapacity().router(cfg)
