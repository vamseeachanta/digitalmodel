"""An unrouted design code is refused by name instead of crashing later (#4349)."""

from copy import deepcopy

import pytest

from digitalmodel.asset_integrity.custom.MaterialProperties import MaterialProperties


SUPPORTED = "ASME B31.8"
UNROUTED = "DNV-OS-F101"


def test_unrouted_code_is_refused_by_name():
    data = {"Code": UNROUTED}
    with pytest.raises(ValueError) as error:
        MaterialProperties({}).temperatureDerating(data)
    assert str(error.value) == f"no temperature de-rating route for Code {UNROUTED!r}"
    assert data == {"Code": UNROUTED}


@pytest.mark.parametrize("code", [["ASME"], None], ids=["list", "null"])
def test_non_string_code_is_refused_by_name(code):
    data = {"Code": code}
    original = deepcopy(data)
    with pytest.raises(ValueError) as error:
        MaterialProperties({}).temperatureDerating(data)
    assert f"Code {code!r}" in str(error.value)
    assert data == original


@pytest.mark.parametrize("pipe_flag", ["Outer_Pipe", "Inner_Pipe"])
@pytest.mark.parametrize(
    "code_groups",
    [
        pytest.param([[UNROUTED]], id="single-code"),
        pytest.param([[SUPPORTED, UNROUTED]], id="same-load-condition"),
        pytest.param([[SUPPORTED], [UNROUTED]], id="later-load-condition"),
    ],
)
def test_setup_preserves_configuration_on_refusal(pipe_flag, code_groups):
    cfg = {
        "Design": [
            {"Code": [{pipe_flag: code} for code in group]} for group in code_groups
        ]
    }
    original = deepcopy(cfg)
    with pytest.raises(ValueError, match="'DNV-OS-F101'"):
        MaterialProperties(cfg).set_up_temperature_derating(pipe_flag)
    assert cfg == original


def test_setup_merges_resolved_factors_into_each_load_condition():
    pipe = "Outer_Pipe"
    other_code = "API RP 16Q"
    existing = {"Inner_Pipe": {SUPPORTED: 1}}
    first = {
        "Code": [{pipe: SUPPORTED}, {pipe: other_code}],
        "Material": {"temperature_derating": deepcopy(existing)},
        "Temperature": {"Operating": {pipe: 82}},  # inside 250 degF (#3279 A79)
    }
    second = {"Code": [{pipe: other_code}], "Temperature": {"Operating": {pipe: 82}}}
    router = MaterialProperties({"Design": [first, second]})

    router.set_up_temperature_derating(pipe)

    assert first["Material"]["temperature_derating"] == {
        **existing,
        pipe: {SUPPORTED: 1, other_code: 1},
    }
    assert second["Material"]["temperature_derating"] == {pipe: {other_code: 1}}
