"""Follow-up to #7415 (after-merge read): flex-joint stiffness, required gap keys, input domains.

1. B01 gives a flex-joint stiffness: line "Flex Joint Rigid Piece" has
   connection bending stiffness Infinity at the Flex Joint buoy and 120 at its
   lower end (OrcaFlex SI; unit kN.m/deg assumed, not confirmed in the
   OrcaFlex help). The catalogue records 120 as a cited field.
2. The gap keys ``effective_mass_per_length`` reads (``buoyancy``,
   ``lmrp_bop``) are required by the schema, so a row without them fails at
   load instead of crashing later.
3. ``expand_matrix`` refuses depth <= 0, mud density < 0 and wave height < 0,
   naming the axis, and refuses non-numbers (bool, None, NaN, masked,
   timedelta, complex, text). ``effective_mass_per_length`` checks its mud and
   row numbers through ``digitalmodel.common.validate``.
"""

import copy
import datetime
import json
import math
import shutil
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.parametrics.case_spec import validate_case_spec
from digitalmodel.riser_database import drilling_riser_stackups as drs

ROW = "orcina-b01-drilling-riser"
FIELD = "flex_joint.lower_end_bending_stiffness_kn_m_per_deg"
STIFFNESS_KEY = "ConnectionxBendingStiffness, ConnectionyBendingStiffness"

# Steel 7850 x pi/4 x (0.65^2 - 0.60^2) = 385.336; mud 2200 x pi/4 x 0.36 = 622.035;
# displaced 1025 x pi/4 x 0.4225 = 340.126; main tube 667.245 kg/m.
MAIN_TUBE_KG_M = 667.2448


def _source_flex_joint(row):
    lines = drs._read_include(drs._source_dir(row), "07_lines.yml")["Lines"]
    return next(item for item in lines if item["Name"] == "Flex Joint Rigid Piece")[STIFFNESS_KEY]


# --- 1. flex-joint stiffness ---------------------------------------------------

def test_flex_joint_stiffness_is_a_cited_field_equal_to_the_example():
    row = drs.stackup_row(ROW)
    assert FIELD in drs.SOURCE_FIELDS
    assert drs.catalogue_value(row, FIELD) == 120.0
    assert drs.source_value(row, FIELD) == 120.0
    assert "flex_joint_stiffness" not in row["gaps"]
    assert row["flex_joint"]["stiffness_unit_basis"].startswith("assumed: ")


def test_flex_joint_upper_end_is_rigid_and_both_ends_isotropic_in_the_example():
    row = drs.stackup_row(ROW)
    (upper_x, upper_y), (lower_x, lower_y) = _source_flex_joint(row)
    assert (upper_x, upper_y, lower_y) == ("Infinity", None, None)
    assert lower_x == row["flex_joint"]["lower_end_bending_stiffness_kn_m_per_deg"]
    assert row["flex_joint"]["upper_end"].startswith("rigid: ")


def test_base_case_spec_carries_the_flex_joint_value_not_a_gap():
    flex = drs.base_case_spec(ROW)["structure"]["flex_joint"]
    assert isinstance(flex, dict)
    assert flex["lower_end_bending_stiffness_kn_m_per_deg"] == 120.0
    assert "not established" not in json.dumps(flex)


def test_no_published_text_still_says_the_flex_joint_stiffness_is_not_established():
    text = (drs.DATABASE_DIR / "data.json").read_text(encoding="utf-8")
    assert "infinite connection bending stiffness\"" not in text
    assert "flex_joint_stiffness" not in text


def test_no_pending_changelog_entry_says_the_flex_joint_stiffness_is_not_established():
    """The release fold publishes ``changelog.d``; it must not repeat the old gap."""
    fragments = Path(__file__).resolve().parents[2] / "changelog.d"
    for fragment in fragments.glob("*.md"):
        text = fragment.read_text(encoding="utf-8")
        if "drilling_riser_stackups" in text and "not established" in text:
            assert "flex-joint stiffness" not in text, fragment.name
    followup = (fragments / "7415-flex-joint-followup.md").read_text(encoding="utf-8")
    assert "drilling_riser_stackups" in followup and "120" in followup


# --- 2. gap keys the functions read are required ------------------------------

def _copy(tmp_path):
    directory = shutil.copytree(drs.DATABASE_DIR, tmp_path / drs.DATABASE)
    return directory, json.loads((directory / "data.json").read_text(encoding="utf-8"))


@pytest.mark.parametrize("key", ["buoyancy", "lmrp_bop"])
def test_a_row_without_a_gap_the_functions_read_is_refused_at_load(tmp_path, key):
    directory, data = _copy(tmp_path)
    del data["records"][0]["gaps"][key]
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        drs.load_stackups(directory)


def test_catalogue_predating_the_tensioner_ring_is_refused_at_load(tmp_path):
    directory, data = _copy(tmp_path)
    schema = json.loads((directory / "schema.json").read_text(encoding="utf-8"))
    schema["$defs"]["record"]["required"].remove("tensioner_ring")
    del data["records"][0]["tensioner_ring"]
    (directory / "schema.json").write_text(json.dumps(schema), encoding="utf-8")
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="tensioner_ring"):
        drs.load_stackups(directory)


def test_a_row_without_its_flex_joint_record_is_refused_at_load(tmp_path):
    directory, data = _copy(tmp_path)
    del data["records"][0]["flex_joint"]
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        drs.load_stackups(directory)


def test_a_flex_joint_gap_instead_of_a_value_loads_and_writes_a_case(tmp_path):
    directory, data = _copy(tmp_path)
    data["records"][0]["flex_joint"]["lower_end_bending_stiffness_kn_m_per_deg"] = (
        "not established: test row")
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    case = drs.base_case_spec(ROW, directory)
    assert case["structure"]["flex_joint"]["lower_end_bending_stiffness_kn_m_per_deg"].startswith(
        "not established")


def _previous_catalogue(tmp_path):
    """The catalogue as on main before this follow-up, with its own schema.

    Undoes this PR's catalogue change: no ``flex_joint`` record or unit, the
    flex-joint gap text back in ``gaps``, and a schema that neither declares
    nor requires ``flex_joint`` nor requires the two gap keys. Both versions
    declare ``schema_version: 1``.
    """
    directory, data = _copy(tmp_path)
    schema = json.loads((directory / "schema.json").read_text(encoding="utf-8"))
    row = data["records"][0]
    del row["flex_joint"]
    del data["units"]["connection_bending_stiffness"]
    row["gaps"] = {
        "buoyancy": row["gaps"]["buoyancy"],
        "lmrp_bop": row["gaps"]["lmrp_bop"],
        "flex_joint_stiffness": "not established: the example riser ends have infinite "
                                "connection bending stiffness",
        "riser_joint_rating": row["gaps"]["riser_joint_rating"],
    }
    record = schema["$defs"]["record"]
    record["required"].remove("flex_joint")
    del record["properties"]["flex_joint"]
    del record["properties"]["gaps"]["required"]
    (directory / "data.json").write_text(json.dumps(data, indent=2), encoding="utf-8")
    (directory / "schema.json").write_text(json.dumps(schema, indent=2), encoding="utf-8")
    assert data["schema_version"] == 1
    return directory


def test_previous_catalogue_with_its_own_schema_is_refused_at_load(tmp_path):
    directory = _previous_catalogue(tmp_path)
    with pytest.raises(CatalogueValidationError, match="flex_joint"):
        drs.load_stackups(directory)


def test_previous_catalogue_never_reaches_the_case_generators_as_a_key_error(tmp_path):
    directory = _previous_catalogue(tmp_path)
    with pytest.raises(CatalogueValidationError, match="flex_joint"):
        drs.base_case_spec(ROW, directory)
    with pytest.raises(CatalogueValidationError, match="flex_joint"):
        drs.expand_matrix(ROW, directory=directory, water_depths_m=[1020],
                          mud_densities_kg_m3=[2200], wave_heights_m=[1.5])


@pytest.mark.parametrize("key", ["buoyancy", "lmrp_bop"])
def test_supplied_schema_without_required_gaps_still_refuses_a_missing_gap(tmp_path, key):
    directory, data = _copy(tmp_path)
    schema = json.loads((directory / "schema.json").read_text(encoding="utf-8"))
    del schema["$defs"]["record"]["properties"]["gaps"]["required"]
    del data["records"][0]["gaps"][key]
    (directory / "schema.json").write_text(json.dumps(schema), encoding="utf-8")
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match=key):
        drs.load_stackups(directory)


@pytest.mark.parametrize("value", [0, -120.0, None, True, "120", "not established:"])
def test_supplied_schema_without_flex_joint_rules_still_checks_the_stiffness(tmp_path, value):
    directory, data = _copy(tmp_path)
    schema = json.loads((directory / "schema.json").read_text(encoding="utf-8"))
    schema["$defs"]["record"]["properties"]["flex_joint"] = {"type": "object"}
    data["records"][0]["flex_joint"]["lower_end_bending_stiffness_kn_m_per_deg"] = value
    (directory / "schema.json").write_text(json.dumps(schema), encoding="utf-8")
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        drs.load_stackups(directory)


def test_hand_built_row_without_a_gap_gives_a_value_error_not_a_key_error():
    row = copy.deepcopy(drs.stackup_row(ROW))
    del row["gaps"]["buoyancy"]
    with pytest.raises(ValueError, match="buoyancy"):
        drs.effective_mass_per_length(row)


# --- effective_mass_per_length input domain -----------------------------------

BAD_SCALARS = [True, np.bool_(True), None, float("nan"), float("inf"), -1.0, -1e-9,
               np.timedelta64(5), np.datetime64("2026-01-01"), datetime.timedelta(1),
               datetime.datetime(2026, 1, 1), 1 + 0j, "2200", np.ma.masked]


@pytest.mark.parametrize("mud", [m for m in BAD_SCALARS if m is not None], ids=repr)
def test_effective_mass_refuses_a_bad_mud_density(mud):
    with pytest.raises((ValueError, TypeError)):
        drs.effective_mass_per_length(drs.stackup_row(ROW), mud)


@pytest.mark.parametrize("mud", [2200.0, 2200, np.float64(2200.0), np.float32(2200.0),
                                 np.int64(2200), None], ids=repr)
def test_effective_mass_accepts_real_mud_density_types(mud):
    w = drs.effective_mass_per_length(drs.stackup_row(ROW), mud)
    assert w["main_tube"]["effective_kg_m"] == pytest.approx(MAIN_TUBE_KG_M, abs=1e-4)


def test_effective_mass_at_zero_mud_density():
    # 385.336 - 340.126 = 45.210 kg/m.
    w = drs.effective_mass_per_length(drs.stackup_row(ROW), 0.0)
    assert w["main_tube"]["contents_kg_m"] == 0.0
    assert w["main_tube"]["effective_kg_m"] == pytest.approx(45.2095, abs=1e-4)


@pytest.mark.parametrize("path,value", [
    (("seawater_density_kg_m3",), float("nan")),
    (("seawater_density_kg_m3",), np.timedelta64(1025)),
    (("seawater_density_kg_m3",), True),
    (("riser_pipe", "steel_density_kg_m3"), None),
    (("riser_pipe", "outer_diameter_m"), -0.65),
    (("riser_pipe", "inner_diameter_m"), 0.65),
    (("choke_and_kill", "count"), 1.5),
    (("choke_and_kill", "count"), np.bool_(True)),
    (("choke_and_kill", "count"), -1),
], ids=repr)
def test_effective_mass_refuses_bad_row_numbers(path, value):
    row = copy.deepcopy(drs.stackup_row(ROW))
    target = row
    for part in path[:-1]:
        target = target[part]
    target[path[-1]] = value
    with pytest.raises((ValueError, TypeError)):
        drs.effective_mass_per_length(row)


def test_effective_mass_accepts_numpy_row_numbers():
    row = copy.deepcopy(drs.stackup_row(ROW))
    row["seawater_density_kg_m3"] = np.float32(1025.0)
    row["choke_and_kill"]["count"] = np.int64(2)
    # Total: 667.245 + 2 x 88.139 = 843.522 kg/m.
    assert drs.effective_mass_per_length(row)["total_effective_kg_m"] == pytest.approx(
        843.5220, abs=1e-3)


# --- 3. expand_matrix axis domains --------------------------------------------

GOOD = {"water_depths_m": [1020.0], "mud_densities_kg_m3": [2200.0], "wave_heights_m": [1.5]}


@pytest.mark.parametrize("axis,value", [
    ("water_depths_m", -5.0), ("water_depths_m", 0.0), ("water_depths_m", -0.0),
    ("mud_densities_kg_m3", -1.0), ("mud_densities_kg_m3", -1e-9),
    ("wave_heights_m", -2.0),
], ids=repr)
def test_expand_matrix_refuses_out_of_domain_values_naming_the_axis(axis, value):
    with pytest.raises(ValueError, match=axis):
        drs.expand_matrix(ROW, **{**GOOD, axis: [value]})


@pytest.mark.parametrize("axis", sorted(GOOD))
@pytest.mark.parametrize("value", [m for m in BAD_SCALARS if not (
    isinstance(m, float) and m < 0)], ids=repr)
def test_expand_matrix_refuses_non_numbers_on_every_axis(axis, value):
    with pytest.raises(ValueError, match=axis):
        drs.expand_matrix(ROW, **{**GOOD, axis: [value]})


@pytest.mark.parametrize("axis", sorted(GOOD))
@pytest.mark.parametrize("bad", [None, 1020.0, np.ma.array([1.0, 2.0], mask=[False, True]),
                                 [[1.0, 2.0]], np.array([True])], ids=repr)
def test_expand_matrix_refuses_a_malformed_axis(axis, bad):
    with pytest.raises(ValueError, match=axis):
        drs.expand_matrix(ROW, **{**GOOD, axis: bad})


def test_expand_matrix_keeps_zero_mud_and_still_water_and_numpy_types():
    cases = drs.expand_matrix(ROW, water_depths_m=np.array([1020, 1500], dtype=np.int64),
                              mud_densities_kg_m3=[np.float32(0.0)],
                              wave_heights_m=[0.0, np.float64(6.0)])
    assert len(cases) == 4
    for case in cases:
        validate_case_spec(case)
    assert [c["environment"]["water_depth_m"] for c in cases] == [1020, 1020, 1500, 1500]
    assert [c["structure"]["riser_length_m"] for c in cases] == [1020.0, 1020.0, None, None]
    assert {c["structure"]["contents_density_kg_per_m3"] for c in cases} == {0.0}
    assert [c["environment"]["wave"]["height_m"] for c in cases] == [0.0, 6.0, 0.0, 6.0]


def test_worked_matrix_is_unchanged():
    cases = drs.expand_matrix(ROW, water_depths_m=[500.0, 1020.0, 1500.0],
                              mud_densities_kg_m3=[1030.0, 1500.0, 2200.0],
                              wave_heights_m=[1.5, 6.0])
    assert len(cases) == 18 and len({c["case_id"] for c in cases}) == 18
    first, last = cases[0], cases[-1]
    assert (first["environment"]["water_depth_m"], first["structure"]["contents_density_kg_per_m3"],
            first["environment"]["wave"]["height_m"]) == (500.0, 1030.0, 1.5)
    assert (last["environment"]["water_depth_m"], last["structure"]["contents_density_kg_per_m3"],
            last["environment"]["wave"]["height_m"]) == (1500.0, 2200.0, 6.0)
    assert math.isclose(sum(c["environment"]["water_depth_m"] for c in cases), 6 * 3020.0)


def test_source_yaml_is_the_held_copy():
    path = drs.DATABASE_DIR.parents[1] / drs.stackup_row(ROW)["source_dir"] / "includes" / "07_lines.yml"
    assert "Flex Joint Rigid Piece" in [line["Name"] for line in yaml.safe_load(path.read_text())["Lines"]]
