"""Explicit multi-zone YAML inputs for preliminary CP screening (#1723).

Hand arithmetic (synthetic inputs, not material or standard values): each zone
uses 0.05 A/m2, coating fraction 0.2, ten years (87,600 h), 1,500 Ah/kg and
utilisation 0.8. Zone areas 120 m2 and 240 m2 give 1.2 A + 2.4 A = 3.6 A,
3 x 105,120 = 315,360 Ah and 3 x 87.6 = 262.8 kg. The sums are arithmetic
aggregation only, not a complete multi-zone design.
"""

from __future__ import annotations

import copy
from pathlib import Path

import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.cathodic_protection import _kernels as kernel
from digitalmodel.cathodic_protection.design_spec import CPDesignSpec, calculate_design
from digitalmodel.cathodic_protection.multi_zone_design_spec import design_zones_from_yaml

EXAMPLE = Path(__file__).resolve().parents[2] / "examples/cathodic_protection/synthetic_multi_zone.yml"
UNITS = {"area_m2": "m2", "current_density_A_m2": "A/m2", "coating_fraction": "1",
         "design_life_years": "year", "electrochemical_capacity_Ah_kg": "Ah/kg",
         "utilisation": "1"}


def _design(area=120.0, **overrides):
    design = {"area_m2": area, "current_density_A_m2": 0.05, "coating_fraction": 0.2,
              "design_life_years": 10.0, "electrochemical_capacity_Ah_kg": 1500.0,
              "utilisation": 0.8, "basis_description": f"Synthetic zone of {area} m2",
              "units": dict(UNITS)}
    design.update(overrides)
    return design


def _request(*zones):
    zones = zones or (("splash", _design(120.0)), ("submerged", _design(240.0)))
    return {"zones": [{"name": name, "design": design} for name, design in zones]}


def _write(tmp_path, data, name="zones.yml"):
    path = tmp_path / name
    path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    return str(path)


def test_totals_and_per_zone_values(tmp_path):
    result = design_zones_from_yaml(_write(tmp_path, _request()))
    assert [z["name"] for z in result["zones"]] == ["splash", "submerged"]
    assert result["zones"][0]["current_demand_A"] == pytest.approx(1.2)
    assert result["zones"][1]["current_demand_A"] == pytest.approx(2.4)
    assert result["zones"][1]["required_anode_mass_kg"] == pytest.approx(175.2)
    totals = result["totals"]
    assert totals["current_demand_A"] == pytest.approx(3.6)
    assert totals["required_charge_Ah"] == pytest.approx(315360.0)
    assert totals["required_anode_mass_kg"] == pytest.approx(262.8)
    assert result["units"]["current_demand_A"] == "A"
    assert "not a complete multi-zone design" in result["limitation"]


def test_each_zone_retains_its_full_basis(tmp_path):
    request = _request()
    result = design_zones_from_yaml(_write(tmp_path, request))
    for zone, source in zip(result["zones"], request["zones"]):
        assert zone["input_basis"] == source["design"]
        assert zone["units"]["area_m2"] == "m2"


def test_zone_result_equals_the_single_zone_calculation(tmp_path):
    result = design_zones_from_yaml(_write(tmp_path, _request()))
    single = calculate_design(CPDesignSpec.model_validate(_design(240.0)))
    zone = {k: v for k, v in result["zones"][1].items() if k != "name"}
    assert zone == single


def test_reordered_zones_keep_totals(tmp_path):
    forward = design_zones_from_yaml(_write(tmp_path, _request(), "a.yml"))
    reverse = design_zones_from_yaml(_write(tmp_path, _request(
        ("submerged", _design(240.0)), ("splash", _design(120.0))), "b.yml"))
    assert reverse["totals"] == forward["totals"]
    assert [z["name"] for z in reverse["zones"]] == ["submerged", "splash"]


def test_perfect_coating_zone_contributes_zero(tmp_path):
    result = design_zones_from_yaml(_write(tmp_path, _request(
        ("coated", _design(120.0, coating_fraction=0.0)), ("bare", _design(240.0)))))
    assert result["zones"][0]["current_demand_A"] == 0.0
    assert result["totals"]["current_demand_A"] == pytest.approx(2.4)


def test_calls_the_shared_kernels_once_per_zone(tmp_path, monkeypatch):
    calls = []
    original = kernel.current_demand

    def spy(*args):
        calls.append(args)
        return original(*args)

    monkeypatch.setattr(kernel, "current_demand", spy)
    design_zones_from_yaml(_write(tmp_path, _request()))
    assert calls == [(120.0, 0.05, 0.2), (240.0, 0.05, 0.2)]


def test_input_bytes_and_mapping_are_unchanged(tmp_path):
    request = _request()
    original = copy.deepcopy(request)
    path = _write(tmp_path, request)
    before = Path(path).read_bytes()
    design_zones_from_yaml(path)
    assert Path(path).read_bytes() == before
    assert request == original
    assert sorted(p.name for p in tmp_path.iterdir()) == ["zones.yml"]


def test_names_are_stripped_and_must_be_unique(tmp_path):
    result = design_zones_from_yaml(_write(tmp_path, _request(
        ("  splash  ", _design(120.0)), ("submerged", _design(240.0)))))
    assert result["zones"][0]["name"] == "splash"
    with pytest.raises(ValidationError, match="unique"):
        design_zones_from_yaml(_write(tmp_path, _request(
            ("splash", _design(120.0)), (" splash", _design(240.0))), "dup.yml"))


@pytest.mark.parametrize("data", [
    {"zones": []},
    {"zones": [{"name": "", "design": _design()}]},
    {"zones": [{"name": "a", "design": _design(), "extra": 1}]},
    {"zones": [{"name": "a", "design": _design()}], "extra": 1},
    {"zones": [{"design": _design()}]},
    {"zones": [{"name": "a"}]},
    {"zones": [{"name": "a", "design": {k: v for k, v in _design().items() if k != "units"}}]},
    {"zones": [{"name": "a", "design": _design(area=float("nan"))}]},
    {"zones": [{"name": "a", "design": _design(area="120")}]},
    {"zones": {"a": _design()}},
    [_design()],
], ids=["empty", "blank-name", "zone-extra", "top-extra", "no-name", "no-design",
        "missing-units", "nan", "string-number", "mapping-not-list", "list-root"])
def test_invalid_requests_are_rejected(tmp_path, data):
    with pytest.raises(ValidationError):
        design_zones_from_yaml(_write(tmp_path, data))


@pytest.mark.parametrize("field,value", [
    ("design_life_years", 20.0),
    ("electrochemical_capacity_Ah_kg", 2000.0),
    ("utilisation", 0.9),
])
def test_mismatched_common_basis_is_rejected_before_calculation(tmp_path, monkeypatch,
                                                                field, value):
    calls = []
    monkeypatch.setattr(kernel, "current_demand", lambda *a: calls.append(a) or 1.0)
    with pytest.raises(ValueError, match=field):
        design_zones_from_yaml(_write(tmp_path, _request(
            ("a", _design(120.0)), ("b", _design(240.0, **{field: value})))))
    assert calls == []


def test_duplicate_yaml_key_and_unsafe_tag_are_rejected(tmp_path):
    dup = tmp_path / "dup.yml"
    dup.write_text("zones: []\nzones: []\n", encoding="utf-8")
    with pytest.raises(yaml.YAMLError, match="duplicate"):
        design_zones_from_yaml(str(dup))
    unsafe = tmp_path / "unsafe.yml"
    unsafe.write_text("zones: !!python/object/apply:os.getcwd []\n", encoding="utf-8")
    with pytest.raises(yaml.YAMLError):
        design_zones_from_yaml(str(unsafe))


def test_overflow_in_aggregation_is_rejected(tmp_path):
    # Each zone is finite (1.5e308 A over 1e-300 years) but the summed current is not.
    big = dict(area_m2=1.5e308, current_density_A_m2=1.0, coating_fraction=1.0,
               design_life_years=1e-300)
    with pytest.raises(ValueError, match="aggregat"):
        design_zones_from_yaml(_write(tmp_path, _request(
            ("a", _design(**big)), ("b", _design(**big)))))


def test_synthetic_example_runs():
    result = design_zones_from_yaml(str(EXAMPLE))
    assert result["totals"]["current_demand_A"] == pytest.approx(3.6)
    assert result["totals"]["required_charge_Ah"] == pytest.approx(315360.0)
    assert result["totals"]["required_anode_mass_kg"] == pytest.approx(262.8)
    for zone in result["zones"]:
        assert zone["input_basis"]["basis_description"].startswith("Synthetic")
