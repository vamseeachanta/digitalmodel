"""Reference cable against the COREWIND 66 kV sets (#7296).

Janocha et al. (2024) Table 5, p. 15 and Table 1, p. 5 (630 mm2 reference
cable) against COREWIND D3.1 (2020) Table 3.3-2, p. 27 (150 and 800 mm2), as
transcribed in data/cross_sections/power_cable_source_catalogue.yaml.
"""

import copy
import json
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.subsea.umbilicals.cable_cases import (
    DEFAULT_CATALOGUE,
    GRAVITY_M_S2,
    NOT_ESTABLISHED,
    reconcile_reference_cable,
)


def test_reference_cable_lies_between_the_two_corewind_sets():
    result = reconcile_reference_cable()
    assert result["reference_conductor_mm2"] == 630
    assert result["bracket_conductor_mm2"] == [150, 800]
    assert result["interpolation_fraction"] == pytest.approx(480 / 650)
    od = result["properties"]["outer_diameter_m"]
    assert od["reference"] == pytest.approx(0.184)
    assert od["bracket"] == pytest.approx([0.146, 0.192])
    assert od["interpolated"] == pytest.approx(0.146 + 480 / 650 * 0.046)
    assert od["difference_pct"] == pytest.approx(2.240, abs=5e-4)
    assert od["within_bracket"] is True


def test_air_weight_converts_newtons_to_mass_with_standard_gravity():
    mass = reconcile_reference_cable()["properties"]["mass_in_air_kg_m"]
    assert mass["reference"] == pytest.approx(547.0 / GRAVITY_M_S2)
    assert mass["reference"] == pytest.approx(55.778, abs=5e-4)
    assert mass["bracket"] == pytest.approx([36.5, 72.3])
    assert mass["interpolated"] == pytest.approx(36.5 + 480 / 650 * 35.8)
    assert mass["difference_pct"] == pytest.approx(-11.374, abs=5e-4)
    assert mass["within_bracket"] is True


def test_properties_held_by_one_source_only_are_not_compared():
    result = reconcile_reference_cable()
    assert set(result["properties"]) == {"outer_diameter_m", "mass_in_air_kg_m",
                                         "axial_stiffness_n"}
    one_sided = result["not_compared"]
    for name in ("weight_in_seawater", "terminated_axial_working_load_limit",
                 "torsional_stiffness", "minimum_bend_radius", "bending_stiffness"):
        assert name in one_sided and NOT_ESTABLISHED in one_sided[name]
    assert "interpolation" in result["basis"] and "not a source value" in result["basis"]
    assert "Table 3.3-2" in result["sources"]["corewind"]
    assert "Table 5" in result["sources"]["reference"]


def _write(tmp_path: Path, data: dict) -> Path:
    path = tmp_path / DEFAULT_CATALOGUE.name
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    schema = DEFAULT_CATALOGUE.with_name(DEFAULT_CATALOGUE.name.replace(".yaml", ".schema.json"))
    (tmp_path / schema.name).write_text(schema.read_text(encoding="utf-8"), encoding="utf-8")
    return path


def test_reference_outside_the_corewind_bracket_is_refused(tmp_path):
    data = yaml.safe_load(DEFAULT_CATALOGUE.read_text(encoding="utf-8"))
    bad = copy.deepcopy(data)
    bad["reference_cable_66kv"]["conductor_mm2"] = 1000
    with pytest.raises(ValueError, match="outside"):
        reconcile_reference_cable(_write(tmp_path, bad))


def test_reference_weight_in_another_unit_is_refused(tmp_path):
    data = yaml.safe_load(DEFAULT_CATALOGUE.read_text(encoding="utf-8"))
    bad = copy.deepcopy(data)
    bad["reference_cable_66kv"]["properties"]["weight_in_air"]["unit"] = "kg/m"
    with pytest.raises(ValueError, match="N/m"):
        reconcile_reference_cable(_write(tmp_path, bad))


# Follow-up to #8520 (after-merge read): Janocha et al. (2024) section 2.4
# prints EA = 658 MN for the 66 kV cable, so axial stiffness is compared.
def test_axial_stiffness_is_compared_with_the_published_ea():
    result = reconcile_reference_cable()
    ea = result["properties"]["axial_stiffness_n"]
    assert ea["reference"] == pytest.approx(658e6)
    assert ea["bracket"] == pytest.approx([439e6, 830e6])
    # 439 + (480 / 650) * 391 = 727.738462 MN; (658 - 727.738462) / 727.738462
    assert ea["interpolated"] == pytest.approx(727.738462e6, abs=1.0)
    assert ea["difference_pct"] == pytest.approx(-9.582902, abs=5e-7)
    assert ea["within_bracket"] is True
    assert "axial_stiffness" not in result["not_compared"]
    assert not any("axial stiffness" in why for why in result["not_compared"].values())


def _bad_value(tmp_path, where, name, value):
    data = yaml.safe_load(DEFAULT_CATALOGUE.read_text(encoding="utf-8"))
    if where == "reference":
        data["reference_cable_66kv"]["properties"][name]["value"] = value
    else:
        data["dynamic_cable_66kv"]["property_sets"][0]["properties"][name]["value"] = value
    return _write(tmp_path, data)


@pytest.mark.parametrize("where, name", [
    ("reference", "outer_diameter"), ("reference", "weight_in_air"),
    ("reference", "axial_stiffness"), ("corewind", "outer_diameter"),
    ("corewind", "axial_stiffness"),
])
def test_nan_catalogue_value_is_refused(tmp_path, where, name):
    # jsonschema lets NaN through exclusiveMinimum 0; the function must not.
    with pytest.raises(ValueError, match="finite"):
        reconcile_reference_cable(_bad_value(tmp_path, where, name, float("nan")))


@pytest.mark.parametrize("value", [float("inf"), True, None, "658", "2026-01-01", 0])
def test_non_positive_or_non_number_ea_is_refused(tmp_path, value):
    path = _bad_value(tmp_path, "reference", "axial_stiffness", value)
    if value == "2026-01-01":  # unquoted, YAML reads it as a date
        path.write_text(path.read_text(encoding="utf-8").replace("'2026-01-01'", "2026-01-01"),
                        encoding="utf-8")
    with pytest.raises(ValueError):
        reconcile_reference_cable(path)


def test_nan_reference_conductor_is_refused(tmp_path):
    data = yaml.safe_load(DEFAULT_CATALOGUE.read_text(encoding="utf-8"))
    data["reference_cable_66kv"]["conductor_mm2"] = float("nan")
    with pytest.raises(ValueError, match="finite"):
        reconcile_reference_cable(_write(tmp_path, data))


@pytest.mark.parametrize("token", ["10:30", "10:30.0"])
def test_time_form_cannot_supply_reference_ea(tmp_path, token):
    path = _bad_value(tmp_path, "reference", "axial_stiffness", 658.0)
    text = path.read_text(encoding="utf-8").replace("value: 658.0", f"value: {token}")
    path.write_text(text, encoding="utf-8")
    with pytest.raises(ValueError, match="time-form"):
        reconcile_reference_cable(path)


def test_previous_version_one_catalogue_needs_reference_ea(tmp_path):
    data = yaml.safe_load(DEFAULT_CATALOGUE.read_text(encoding="utf-8"))
    del data["reference_cable_66kv"]["properties"]["axial_stiffness"]
    path = _write(tmp_path, data)
    # The earlier version 1 schema did not declare reference EA.
    schema_path = path.with_suffix(".schema.json")
    schema = json.loads(schema_path.read_text(encoding="utf-8"))
    props = schema["properties"]["reference_cable_66kv"]["properties"]["properties"]
    props["required"].remove("axial_stiffness")
    del props["properties"]["axial_stiffness"]
    schema_path.write_text(json.dumps(schema), encoding="utf-8")
    with pytest.raises(ValueError, match="axial_stiffness"):
        reconcile_reference_cable(path)


def test_missing_reference_ea_is_refused(tmp_path):
    data = yaml.safe_load(DEFAULT_CATALOGUE.read_text(encoding="utf-8"))
    del data["reference_cable_66kv"]["properties"]["axial_stiffness"]
    with pytest.raises(ValueError, match="axial_stiffness"):
        reconcile_reference_cable(_write(tmp_path, data))


def test_reference_ea_in_another_unit_is_refused(tmp_path):
    data = yaml.safe_load(DEFAULT_CATALOGUE.read_text(encoding="utf-8"))
    data["reference_cable_66kv"]["properties"]["axial_stiffness"]["unit"] = "kN"
    with pytest.raises(ValueError, match="MN"):
        reconcile_reference_cable(_write(tmp_path, data))


@pytest.mark.parametrize("catalogue", [None, True, np.True_, 3, 1.5, np.int64(3),
                                       np.timedelta64(3), 1 + 2j])
def test_catalogue_must_be_a_path(catalogue):
    with pytest.raises(ValueError, match="catalogue"):
        reconcile_reference_cable(catalogue)
