"""Regression examples for field screening with invalid engineering inputs."""
import json
import math
from pathlib import Path

import pytest

from digitalmodel.field_development.benchmarks import SubseaProject
from digitalmodel.field_development.facility_sizing import water_injection_pump_power
from digitalmodel.field_development.hp_modu_supply import load_scenario
from digitalmodel.field_development.lng_train_energy import Cited, run_inputs, storage_hours
from digitalmodel.field_development.rig_capability import assess
from digitalmodel.field_development.screening import flowline_diameter_sweep, size_cable
from digitalmodel.field_development.stranded_barrels import load_field_recoveries
from digitalmodel.field_development.subsea_bridge import SubseaFieldCatalog
from digitalmodel.field_development.timeline import timeline_duration_stats


@pytest.mark.parametrize("args", [(0.1, 1e7, True), (False, 1e7, 0.8), (0.1, True, 0.8)])
def test_boolean_pump_inputs(args):
    with pytest.raises((TypeError, ValueError)):
        water_injection_pump_power(*args)
    assert water_injection_pump_power(0.1, 1e7, 0.8).shaft_power_kw == 1250


@pytest.mark.parametrize("load,text", [
    (load_scenario, "demand_rig_days: {15000: [400, 400], 15000: [100, 100]}"),
    (load_field_recoveries, """fields:
  - name: A
    ooip_mmbbl: 1000
    ooip_mmbbl: 100
    observed_recovery: 0.2
    analog_recovery_low: 0.3
    analog_recovery_high: 0.4
"""),
])
def test_duplicate_input_keys(tmp_path, load, text):
    path = tmp_path / "case.yaml"
    path.write_text(text)
    with pytest.raises(ValueError, match="duplicate"):
        load(path)


@pytest.mark.parametrize("key,value", [
    ("trains", 1.9), ("tanks", 1.9), ("tank_volume_m3", True), ("specific_power_kwh_per_t", True),
])
def test_lng_plant_inputs(key, value):
    inputs = json.loads((Path(__file__).parent / "data/lng_typical_train_inputs.json").read_text())
    assert run_inputs(inputs)["plant_shaft_power_mw"] == pytest.approx(350)
    inputs[key]["value"] = value
    with pytest.raises((TypeError, ValueError)):
        run_inputs(inputs)


@pytest.mark.parametrize("rate", [True, math.inf])
def test_storage_rate(rate):
    inputs = dict(working_volume_m3=Cited(160000, "synthetic"), lng_density_kg_m3=Cited(450, "synthetic"))
    assert storage_hours(**inputs, lng_t_per_h=1000) == 72
    with pytest.raises((TypeError, ValueError)):
        storage_hours(**inputs, lng_t_per_h=rate)


def test_impossible_pressure_gain():
    with pytest.raises(ValueError, match="elevation"):
        flowline_diameter_sweep(300, 100, -500, 0.000045, 850, 0.002, 2000, 1500)


@pytest.mark.parametrize("key,value", [
    ("min_hookload_lbf", -1), ("min_mud_psi", True), ("min_drawworks_hp", math.nan),
])
def test_invalid_rig_requirement(key, value):
    with pytest.raises((ValueError, TypeError), match=key):
        assess({"program": {"well_design": {"heaviest_string_lbf": 800000}},
                "required_capability": {key: value}})


@pytest.mark.parametrize("flag", [math.nan, "unknown", None])
def test_unknown_equipment(flag):
    with pytest.raises(ValueError):
        assess({"candidate_rigs": [{"source": "hp_flexrig", "overrides": {"top_drive": flag}}]})


@pytest.mark.parametrize("args", [(True, 400, 100, 0.9), (100, 400, 100, 0), (100, 400, math.nan, 0.9)])
def test_invalid_cable_duty(args):
    with pytest.raises((ValueError, TypeError)):
        size_cable(*args)


def test_zero_year_is_missing():
    projects = [SubseaProject(name=str(y), year_fid=y, year_first_oil=2022) for y in (0, 2020)]
    stats = timeline_duration_stats(projects)["fid_to_first_oil"]
    assert stats["mean"] == stats["p50"] == 2022 - 2020


def catalog(depth=2000):
    return SubseaFieldCatalog.from_dict({"gom_fields": [
        dict(name=name, water_depth_m=d, year=2020, capacity_bopd=100000, host="Spar", operator="A")
        for name, d in [("A", 1500), ("B", depth)]
    ]})


@pytest.mark.parametrize("depth_weight", [-0.2, 0, 1])
def test_invalid_weight(depth_weight):
    with pytest.raises(ValueError, match="weight"):
        catalog().find_gom_analogue(1500, 100000, depth_weight=depth_weight, capacity_weight=1 - depth_weight)


@pytest.mark.parametrize("call", [
    lambda: catalog("NaN"),
    lambda: catalog().query(water_depth_min_m=math.nan),
    lambda: catalog().query(water_depth_max_m=math.inf),
    lambda: catalog().find_gom_analogue(math.nan, 100000),
    lambda: catalog().find_gom_analogue(1500, math.inf),
])
def test_nonfinite_analogue_inputs(call):
    with pytest.raises(ValueError):
        call()
