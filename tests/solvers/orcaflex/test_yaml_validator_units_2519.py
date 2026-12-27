"""UnitsSystem value check and unit record for issue #2519.

OrcaFlex text files write ``UnitsSystem`` as ``SI``, ``US`` or ``User``;
with ``User`` the file also names ``LengthUnits``, ``MassUnits``,
``ForceUnits`` and ``TemperatureUnits`` (see the OrcaFlex-written files in
docs/domains/orcaflex/examples). The validator records what each file
states and refuses any other value. YAML inputs resolve through
``yaml.safe_load``: ``true`` is a bool, ``.nan`` a float, a date a
datetime.date.
"""

import pytest

from digitalmodel.solvers.orcaflex.yaml_validator import (
    OrcaFlexYAMLValidator,
    validate_orcaflex_yaml,
)

REFUSED = ["true", "false", ".nan", ".inf", "0", "1", "2026-01-01", "[SI]",
           "{a: 1}", "''", "' SI'", "si", "Metric", "SI units", "'12:00'"]


def _run(tmp_path, text, strict_profile=False):
    path = tmp_path / "model.yml"
    path.write_text(text, encoding="utf-8")
    result = validate_orcaflex_yaml(path, strict_profile=strict_profile)
    unit_errors = [i for i in result.errors if i.property.endswith(("UnitsSystem", "Units"))]
    return result, unit_errors


@pytest.mark.parametrize("strict_profile", [False, True])
@pytest.mark.parametrize("value", REFUSED)
def test_general_units_system_outside_set_is_an_error(tmp_path, value, strict_profile):
    result, errors = _run(tmp_path, f"General:\n  UnitsSystem: {value}\n", strict_profile)
    assert not result.valid
    assert len(errors) == 1
    assert "UnitsSystem" in errors[0].message
    assert result.units == {}


@pytest.mark.parametrize("value", REFUSED)
def test_fragment_units_system_outside_set_is_an_error(tmp_path, value):
    result, errors = _run(tmp_path, f"UnitsSystem: {value}\n")
    assert not result.valid
    assert len(errors) == 1


@pytest.mark.parametrize("value", ["SI", "US"])
@pytest.mark.parametrize("template", ["General:\n  UnitsSystem: {}\n", "UnitsSystem: {}\n"])
def test_stated_units_system_is_accepted_and_recorded(tmp_path, value, template):
    result, errors = _run(tmp_path, template.format(value))
    assert errors == []
    assert result.valid
    assert result.units == {"model.yml": {"UnitsSystem": value}}


def test_user_units_are_recorded(tmp_path):
    text = ("General:\n  UnitsSystem: User\n  LengthUnits: ft\n  MassUnits: lb\n"
            "  ForceUnits: kpf\n  TemperatureUnits: °C\n")
    result, errors = _run(tmp_path, text, strict_profile=True)
    assert errors == []
    assert result.valid
    assert result.units == {"model.yml": {
        "UnitsSystem": "User", "LengthUnits": "ft", "MassUnits": "lb",
        "ForceUnits": "kpf", "TemperatureUnits": "°C"}}


@pytest.mark.parametrize("key", ["LengthUnits", "MassUnits", "ForceUnits", "TemperatureUnits"])
@pytest.mark.parametrize("value", ["true", ".nan", "0", "''", "' '", "[ft]", "~", "2026-01-01"])
@pytest.mark.parametrize("system", ["  UnitsSystem: User\n", "", "  UnitsSystem: ~\n"])
def test_user_unit_names_must_be_text(tmp_path, key, value, system):
    text = f"General:\n{system}  {key}: {value}\n"
    result, errors = _run(tmp_path, text)
    assert not result.valid
    assert [e.property for e in errors] == [key]
    assert result.units == {}


@pytest.mark.parametrize("system", ["SI", "US"])
def test_unit_names_under_si_or_us_are_an_error(tmp_path, system):
    """SI and US fix their own units, so a stated unit name would be ignored."""
    result, errors = _run(tmp_path, f"General:\n  UnitsSystem: {system}\n  LengthUnits: ft\n")
    assert not result.valid
    assert [e.property for e in errors] == ["LengthUnits"]


def test_unit_names_without_stated_system_are_recorded(tmp_path):
    """Another include can state UnitsSystem, so the names are kept, not refused."""
    result, errors = _run(tmp_path, "General:\n  LengthUnits: ft\n")
    assert errors == []
    assert result.units == {"model.yml": {"LengthUnits": "ft"}}


def test_absent_or_default_units_system_records_nothing(tmp_path):
    """No unit system is inferred: ``~`` and an absent key record nothing."""
    for text in ("General:\n  StageDuration: [10, 100]\n", "General:\n  UnitsSystem: ~\n"):
        result, errors = _run(tmp_path, text)
        assert errors == []
        assert result.valid
        assert result.units == {}


def test_directory_keeps_each_file_record(tmp_path):
    (tmp_path / "a.yml").write_text("General:\n  UnitsSystem: SI\n", encoding="utf-8")
    (tmp_path / "b.yml").write_text("UnitsSystem: US\n", encoding="utf-8")
    result = OrcaFlexYAMLValidator().validate_directory(tmp_path)
    assert result.units == {"a.yml": {"UnitsSystem": "SI"}, "b.yml": {"UnitsSystem": "US"}}


def test_include_example_with_user_units_is_recorded():
    """An OrcaFlex-written General include from the repository examples."""
    from pathlib import Path

    path = (Path(__file__).resolve().parents[3] / "docs/domains/orcaflex/examples/modular"
            / "A05/A05 Catenary with semisub/includes/01_general.yml")
    result = validate_orcaflex_yaml(path)
    assert result.units["01_general.yml"]["UnitsSystem"] == "User"
    assert result.units["01_general.yml"]["LengthUnits"] == "ft"
