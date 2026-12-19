# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Multi-zone YAML screening, checked against hand sums of synthetic zones.

zone_a: 120 m2 * 0.05 A/m2 * 0.2 = 1.2 A; * 87,600 h = 105,120 Ah;
/ (1500 * 0.8) = 87.6 kg. zone_b has twice the area: 2.4 A, 210,240 Ah, 175.2 kg.
Totals: 3.6 A, 315,360 Ah, 262.8 kg.
"""

import copy
import json
from pathlib import Path

import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.cathodic_protection import cli, multi_zone_design_spec as multi
from digitalmodel.cathodic_protection.design_spec import design_from_yaml

EXAMPLES = Path(__file__).resolve().parents[2] / "examples/cathodic_protection"
TEMPLATE = EXAMPLES / "synthetic_multi_zone.yml"
SINGLE = EXAMPLES / "synthetic_design.yml"


@pytest.fixture
def data():
    return yaml.safe_load(TEMPLATE.read_text(encoding="utf-8"))


def save(tmp_path, data):
    path = tmp_path / "zones.yml"
    path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    return path


def test_example_matches_hand_sums():
    before = TEMPLATE.read_bytes()
    result = multi.design_zones_from_yaml(TEMPLATE)
    assert [zone["name"] for zone in result["zones"]] == ["zone_a", "zone_b"]
    assert [zone["current_demand_A"] for zone in result["zones"]] == pytest.approx([1.2, 2.4])
    assert [zone["required_anode_mass_kg"] for zone in result["zones"]] == pytest.approx([87.6, 175.2])
    assert result["totals"] == pytest.approx({
        "current_demand_A": 3.6, "required_charge_Ah": 315360.0, "required_anode_mass_kg": 262.8,
    })
    assert result["units"] == {
        "current_demand_A": "A", "required_charge_Ah": "Ah", "required_anode_mass_kg": "kg",
    }
    assert "Electrical continuity" in result["limitation"]
    assert json.loads(json.dumps(result)) == result
    assert TEMPLATE.read_bytes() == before


def test_one_zone_equals_the_single_zone_route(tmp_path, data):
    path = save(tmp_path, {"zones": data["zones"][:1]})
    zone = multi.design_zones_from_yaml(str(path))["zones"][0]
    assert zone.pop("name") == "zone_a"
    assert zone == design_from_yaml(str(SINGLE))


def test_order_is_kept_and_does_not_change_totals(tmp_path, data):
    expected = multi.design_zones_from_yaml(TEMPLATE)["totals"]
    data["zones"].reverse()
    result = multi.design_zones_from_yaml(save(tmp_path, data))
    assert [zone["name"] for zone in result["zones"]] == ["zone_b", "zone_a"]
    assert result["totals"] == expected


def test_perfect_coating_adds_nothing(tmp_path, data):
    data["zones"][1]["design"]["coating_fraction"] = 0.0
    result = multi.design_zones_from_yaml(save(tmp_path, data))
    assert result["zones"][1]["current_demand_A"] == 0.0
    assert result["totals"]["current_demand_A"] == pytest.approx(1.2)


@pytest.mark.parametrize("field,value", [
    ("design_life_years", 20.0), ("electrochemical_capacity_Ah_kg", 2000.0), ("utilisation", 0.9),
])
def test_different_anode_basis_is_not_summed(tmp_path, data, field, value):
    data["zones"][1]["design"][field] = value
    with pytest.raises(ValidationError, match=f"share {field}"):
        multi.design_zones_from_yaml(save(tmp_path, data))


def _repeat(data):
    data["zones"][1]["name"] = "  zone_a "


@pytest.mark.parametrize("change,message", [
    (_repeat, "zone names must be unique"),
    (lambda d: d["zones"][0].update(name=" "), "at least 1 character"),
    (lambda d: d["zones"][0].pop("name"), "Field required"),
    (lambda d: d.update(zones=[]), "at least 1 item"),
    (lambda d: d.update(design_life_years=10.0), "Extra inputs"),
    (lambda d: d["zones"][0].update(area_m2=1.0), "Extra inputs"),
    (lambda d: d["zones"][1]["design"].pop("units"), "Field required"),
    (lambda d: d["zones"][1]["design"].update(area_m2=float("nan")), "finite number"),
    (lambda d: d["zones"][1]["design"].update(area_m2="240"), "valid number"),
])
def test_invalid_zone_stops_before_any_calculation(tmp_path, monkeypatch, data, change, message):
    changed = copy.deepcopy(data)
    change(changed)
    path = save(tmp_path, changed)
    monkeypatch.setattr(multi, "calculate_design", lambda spec: pytest.fail("calculated"))
    with pytest.raises(ValidationError, match=message):
        multi.design_zones_from_yaml(path)


@pytest.mark.parametrize("text", [
    "zones: []\nzones: []\n", "!!python/object/apply:os.getcwd []\n", "zones: [\n",
])
def test_ambiguous_or_unsafe_yaml_is_rejected(tmp_path, text):
    path = tmp_path / "bad.yml"
    path.write_text(text, encoding="utf-8")
    with pytest.raises(yaml.YAMLError):
        multi.design_zones_from_yaml(path)


def test_total_beyond_float_range_is_an_error(tmp_path, data):
    """Each zone needs about 1.2e308 A; the sum passes the largest float, 1.8e308."""
    for zone in data["zones"]:
        zone["design"].update(
            area_m2=1.2e308, current_density_A_m2=1.0, coating_fraction=1.0,
            design_life_years=1 / 8760, electrochemical_capacity_Ah_kg=1500.0,
        )
    with pytest.raises(ValueError, match="Total current_demand_A exceeds"):
        multi.design_zones_from_yaml(save(tmp_path, data))


def test_cli_reads_both_kinds_of_file(capsys):
    assert cli.main(["design", "--config", str(TEMPLATE)]) == 0
    assert json.loads(capsys.readouterr().out) == multi.design_zones_from_yaml(TEMPLATE)
    assert cli.main(["design", "--config", str(SINGLE)]) == 0
    assert json.loads(capsys.readouterr().out) == design_from_yaml(str(SINGLE))


def test_cli_reports_input_errors_without_a_result(tmp_path, capsys):
    for path in (tmp_path / "missing.yml", save(tmp_path, {"zones": []}), save(tmp_path, [1])):
        assert cli.main(["design", "--config", str(path)]) == 1
        captured = capsys.readouterr()
        assert captured.out == "" and captured.err.startswith("CP design failed:")
