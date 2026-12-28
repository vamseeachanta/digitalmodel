"""Lifecycle inputs and output preservation."""

import json

import numpy as np
import pytest
import yaml

from digitalmodel.well_access.intervention_rates import resolve_access_multiplier
from digitalmodel.well_access.lifecycle_summary import compare_architectures
from digitalmodel.well_access.models import AccessClass, WellProgram
from digitalmodel.well_access.router import router
from digitalmodel.well_access.wed_calibration import WedCalibration

DRY = AccessClass.DRY_TREE_TLP
SUB = AccessClass.SUBSEA_HUB_SPOKE
BAND = "band_5000_10000"


@pytest.mark.parametrize("output", ["summary_json", "note_md"])
def test_calibration_survives_output_alias(tmp_path, output):
    path = tmp_path / "calibration.json"
    data = json.dumps({"base_rates": {"workover": {
        "duration_days": 45, "resource_class": "modu",
        "age_curve": [dict(age_min_yr=0, age_max_yr=1, rate_per_well_year=0.2)],
    }}})
    path.write_text(data)
    params = {
        "well_program": dict(n_wells=20, field_life_years=1, access_class=DRY.value),
        "calibration_path": path.name, "outputs": {"directory": ".", output: path.name},
    }
    with pytest.raises(ValueError, match="calibration"):
        router({"_config_dir_path": tmp_path, "well_access": params})
    assert path.read_text() == data
    assert list(tmp_path.iterdir()) == [path]


@pytest.mark.parametrize("dry,sub", [(SUB, DRY), (DRY, DRY), (SUB, SUB)])
def test_architecture_roles(dry, sub):
    with pytest.raises(ValueError, match="class"):
        compare_architectures(WellProgram(20, 1, DRY), dry, sub, {}, {}, [], 120)


def test_unknown_multiplier_architecture():
    with pytest.raises(ValueError):
        resolve_access_multiplier(SUB, {"subsea_hub_spokes": {"workover": 0.5}})


@pytest.mark.parametrize("life", [float("nan"), True, 1.5])
def test_integral_program_life(life):
    with pytest.raises(ValueError, match="field_life_years"):
        WellProgram(20, life, SUB)


@pytest.mark.parametrize("field", ["n_wells", "field_life_years", "first_production_year", "facility_availability"])
def test_program_time_and_boolean_values_are_not_numbers(field):
    valid = dict(n_wells=np.int32(20), field_life_years=np.int32(2), access_class=SUB)
    assert WellProgram(**valid).field_life_years == 2
    for bad in (np.timedelta64(1, "D"), np.datetime64("2026-01-01"), np.bool_(True),
                np.ma.masked, None, 1j, "bad", np.nan):
        with pytest.raises((TypeError, ValueError), match=field):
            WellProgram(**(valid | {field: bad}))


@pytest.fixture
def raw():
    with open(WedCalibration.load().source_path, encoding="utf-8") as stream:
        return yaml.safe_load(stream)


@pytest.mark.parametrize("ratio", [None, True, 0, -1, 1.0, float("inf")])
def test_ratio_matches_supply(raw, ratio):
    raw["bands"][BAND]["utilization_ratio_gom_resident"]["central"] = ratio
    with pytest.raises((TypeError, ValueError)):
        WedCalibration.from_dict(raw).access_multiplier_from_supply_ratio(BAND)


def test_no_supply_with_positive_demand(raw):
    raw["fleet_supply"]["rig_days_per_yr_gom_resident"]["central"] = 0
    raw["bands"][BAND]["utilization_ratio_gom_resident"]["central"] = None
    assert WedCalibration.from_dict(raw).access_multiplier_from_supply_ratio(BAND)["m_access"] == 0


def test_unique_band_names(raw):
    raw["bands"]["shelf_lt_500"]["band"] = BAND
    with pytest.raises(ValueError, match="duplicate"):
        WedCalibration.from_dict(raw)


@pytest.mark.parametrize("snapshot", [None, {"bands": {}}, {"bands": {"x": {}}}])
def test_missing_snapshot_data(snapshot):
    with pytest.raises(ValueError):
        WedCalibration.from_dict(snapshot)


@pytest.mark.parametrize("capacity", [True, -1, float("nan"), None])
def test_capacity_required(raw, capacity):
    raw["fleet_supply"]["rig_days_per_yr_gom_resident"]["central"] = capacity
    with pytest.raises((ValueError, TypeError)):
        WedCalibration.from_dict(raw).calibrated_resource_pools()


@pytest.mark.parametrize("lead,batch", [(-45, True), (True, True), (float("inf"), False), (45, "false")])
def test_pool_inputs(lead, batch):
    with pytest.raises((TypeError, ValueError)):
        WedCalibration.load().calibrated_resource_pools(mobilisation_lead_days=lead, batch_campaign=batch)


@pytest.mark.parametrize("key,value", [
    ("modu_servicing", "false"), ("subsea_wells", True),
    ("subsea_wells", -2), ("subsea_wells", 2.9),
])
def test_band_fields(raw, key, value):
    raw["bands"][BAND][key] = value
    with pytest.raises((ValueError, TypeError)):
        WedCalibration.from_dict(raw)


def test_fractional_floor(raw):
    raw["bands"][BAND]["empirical"]["total_rig_days_floor"] = 10.75
    assert WedCalibration.from_dict(raw).band(BAND).total_rig_days_floor == 10.75


def test_planning_basis():
    wed = WedCalibration.load()
    assert "assumed utilisation" in wed.calibrated_resource_pools.__doc__
    assert wed.calibrated_resource_pools()[0]["available_days_per_year"] == pytest.approx(2 * 0.70 * 365)
