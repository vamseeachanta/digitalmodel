"""Floating wind platform catalogue, neutral case generator and worked matrix (#7307).

Spot values are the report numbers recorded with their locators in
``docs/domains/orcaflex/wind/fowt-volturnus/basis.yml`` (Allen et al. 2020,
NREL/TP-5000-76773) and ``fowt-oc4/basis.yml`` (Robertson et al. 2014,
NREL/TP-5000-60601). A drift test ties every catalogue value to those files.
"""

import copy
import json
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.floating_wind.platform_cases import (
    BASIS_FIELDS,
    DEFAULT_SEA_STATES,
    expand_cases,
    load_platforms,
    to_modular_spec,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

ROOT = Path(__file__).resolve().parents[2]
CATALOGUE = ROOT / "data" / "floating_wind_platforms"


def rows():
    return {row["id"]: row for row in load_platforms(CATALOGUE)}


def test_catalogue_spot_values_against_the_reports():
    catalogue = rows()
    assert {"iea15-volturnus-s", "nrel5-oc4-deepcwind", "nrel5-oc3-hywind"} <= set(catalogue)
    volturnus = catalogue["iea15-volturnus-s"]
    # Allen et al. (2020) Table 1 (p. 3), Table 2 (p. 6), Table 6 (p. 13).
    assert volturnus["water_depth_m"] == 200.0
    assert volturnus["system_mass_kg"] == 20093000.0
    assert volturnus["displacement_m3"] == 20206.0
    assert volturnus["mooring"]["mass_per_length_kg_m"] == 685.0
    assert volturnus["mooring"]["minimum_breaking_load_n"] == 22286000.0
    assert volturnus["mooring"]["unstretched_length_m"] == 850.0
    assert volturnus["mooring"]["pretension_n"] == 2437000.0
    oc4 = catalogue["nrel5-oc4-deepcwind"]
    # Robertson et al. (2014) Table 4-6 (p. 25), Table 5-1 (p. 26).
    assert oc4["displacement_m3"] == 13917.0
    assert oc4["mooring"]["axial_stiffness_n"] == 753600000.0
    assert oc4["mooring"]["unstretched_length_m"] == 835.5
    # Not published in the report: kept as a gap, not filled in.
    assert oc4["mooring"]["minimum_breaking_load_n"] is None
    assert oc4["system_mass_kg"] is None
    assert "not established" in oc4["gaps"]


@pytest.mark.parametrize("row_id", ["iea15-volturnus-s", "nrel5-oc4-deepcwind"])
def test_catalogue_matches_the_cited_basis_file(row_id):
    row = rows()[row_id]
    basis = yaml.safe_load((ROOT / row["basis_file"]).read_text(encoding="utf-8"))
    for field, path in BASIS_FIELDS.items():
        node = basis
        for key in path:
            node = node.get(key, {}) if isinstance(node, dict) else {}
        value = row
        for key in field.split("."):
            value = value[key]
        if value is None:
            assert not node or node.get("value") is None
        else:
            assert value == node["value"], field
            assert row["citation"]["catalogue_number"] in node["source"]


def test_case_spec_is_solver_neutral_and_yaml_round_trips():
    spec, = expand_cases([rows()["iea15-volturnus-s"]], sea_states=DEFAULT_SEA_STATES[:1],
                         headings_deg=[0.0])
    assert set(spec) == {"case_id", "geometry", "materials", "environment", "soil",
                         "load_case", "method", "sources"}
    # Allen et al. (2020) Table 12, DLC 1.1: Hs 1.84 m, Tp 7.44 s, gamma 1, 12 m/s.
    assert spec["environment"]["waves"] == {"type": "jonswap", "hs_m": 1.84, "tp_s": 7.44,
                                            "gamma": 1.0, "heading_deg": 0.0}
    assert spec["environment"]["wind"] == {"speed_m_s": 12.0, "heading_deg": 0.0}
    assert spec["environment"]["water_depth_m"] == 200.0
    assert spec["soil"]["status"] == "not established"
    assert yaml.safe_load(yaml.safe_dump(spec)) == spec


def test_modular_spec_validates_and_carries_the_sea_state():
    spec, = expand_cases([rows()["iea15-volturnus-s"]], sea_states=DEFAULT_SEA_STATES[1:],
                         headings_deg=[30.0])
    modular = to_modular_spec(spec)
    # The schema's validators rewrite their input, so validate a copy.
    ProjectInputSpec(**copy.deepcopy(modular))
    # DLC 6.1: Hs 10.7 m, Tp 14.2 s, gamma 2.75, 47.5 m/s, parked (no thrust).
    assert modular["environment"]["waves"]["height"] == 10.7
    assert modular["environment"]["waves"]["direction"] == 30.0
    assert modular["environment"]["raw_properties"]["WaveTrains"][0]["WaveGamma"] == 2.75
    assert modular["environment"]["wind"] == {"speed": 47.5, "direction": 30.0}
    assert modular["metadata"]["name"] == spec["case_id"]


def test_oc4_operating_case_carries_the_derived_thrust_and_says_so():
    spec, = expand_cases([rows()["nrel5-oc4-deepcwind"]], sea_states=DEFAULT_SEA_STATES[:1],
                         headings_deg=[0.0])
    assert spec["load_case"]["rotor_thrust"] == (
        "steady thrust interpolated from the derived rotor performance table "
        "(no independent comparator)")
    modular = to_modular_spec(spec)
    ProjectInputSpec(**modular)
    assert modular["fowt"]["rotor_thrust"]["wind_speed"] == 12.0


def test_worked_matrix_case_count_and_unique_ids():
    # 2 platforms with a builder x 2 sea states (DLC 1.1 and 6.1) x 3 headings = 12 cases.
    built = [row for row in rows().values() if row["builder"] is not None]
    cases = expand_cases(built, sea_states=DEFAULT_SEA_STATES,
                         headings_deg=[0.0, 30.0, 60.0])
    assert len(cases) == 12
    assert len({case["case_id"] for case in cases}) == 12
    for case in cases:
        ProjectInputSpec(**to_modular_spec(case))


@pytest.mark.parametrize("headings", [[], [0.0, 0.0], [float("nan")], [360.0], [-1.0]])
def test_expand_rejects_bad_headings(headings):
    with pytest.raises(ValueError):
        expand_cases(list(rows().values()), sea_states=DEFAULT_SEA_STATES,
                     headings_deg=headings)


def test_loader_rejects_an_uncited_row(tmp_path):
    target = tmp_path / "floating_wind_platforms"
    shutil.copytree(CATALOGUE, target)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    data["records"][0]["citation_id"] = "missing"
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        load_platforms(target)
