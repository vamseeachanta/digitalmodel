"""ITI Energy barge and MIT/NREL TLP rows of the floating wind catalogue (#7307).

Spot values are the OpenFAST r-test (commit dd5feaaa) model inputs, recorded
with their file and line locators in the rows' basis files:

ITI barge, glue-codes/openfast/5MW_ITIBarge_DLL_WTurb_WavesIrr:
- 5MW_ITIBarge_DLL_WTurb_WavesIrr.fst line 38: WtrDpth 150 m;
- NRELOffshrBsline5MW_ITIBarge4_HydroDyn.dat line 24: PtfmVol0 6000 m3;
- NRELOffshrBsline5MW_ITIBarge4_ElastoDyn.dat line 90: PtfmMass 5452000 kg;
- NRELOffshrBsline5MW_ITIBarge4_MAP.dat: line 4 Diam 0.0809 m, MassDenInAir
  130.403 kg/m, EA 589.0E6 N; lines 15-16 UnstrLen 473.312 m (two lines);
  line 20 "repeat 270 180 90" (two lines plus three copies of each, eight).

MIT/NREL TLP, glue-codes/openfast/5MW_TLP_DLL_WTurb_WavesIrr_WavesMulti:
- 5MW_TLP_DLL_WTurb_WavesIrr_WavesMulti.fst line 38: WtrDpth 200 m;
- NRELOffshrBsline5MW_MIT_NREL_TLP_HydroDyn.dat line 24: PtfmVol0 12179.6 m3;
- NRELOffshrBsline5MW_MIT_NREL_TLP_ElastoDyn.dat line 90: PtfmMass 8600410 kg;
- NRELOffshrBsline5MW_MIT_NREL_TLP_MAP.dat: line 4 Diam 0.127 m, MassDenInAir
  116.027 kg/m, EA 1.5E9 N; line 13 UnstrLen 151.73 m; line 17
  "repeat 270 180 90 0 270 180 90" (one tendon plus seven copies, eight).
"""

from pathlib import Path

import pytest
import yaml

from digitalmodel.floating_wind.platform_cases import (
    BASIS_FIELDS,
    DEFAULT_SEA_STATES,
    expand_cases,
    load_platforms,
    to_modular_spec,
)

ROOT = Path(__file__).resolve().parents[2]
CATALOGUE = ROOT / "data" / "floating_wind_platforms"

EXPECTED = {
    "nrel5-iti-barge": {
        "platform_type": "barge",
        "water_depth_m": 150.0,
        "displacement_m3": 6000.0,
        "system_mass_kg": 6149066.72,
        "platform_mass": 5452000.0,
        "mooring": {
            "line_count": 8,
            "mass_per_length_kg_m": 130.403,
            "axial_stiffness_n": 589000000.0,
            "unstretched_length_m": 473.312,
        },
        "diameter": 0.0809,
        # 1025 x 6000 - 5,452,000 = 698,000 kg.
        "surplus_kg": 698000.0,
    },
    "nrel5-mit-nrel-tlp": {
        "platform_type": "tlp",
        "water_depth_m": 200.0,
        "displacement_m3": 12179.6,
        "system_mass_kg": 9297476.72,
        "platform_mass": 8600410.0,
        "mooring": {
            "line_count": 8,
            "mass_per_length_kg_m": 116.027,
            "axial_stiffness_n": 1500000000.0,
            "unstretched_length_m": 151.73,
        },
        "diameter": 0.127,
        # 1025 x 12,179.6 - 8,600,410 = 3,883,680 kg, carried by the tendons.
        "surplus_kg": 3883680.0,
    },
}


@pytest.fixture(scope="module")
def rows():
    return {row["id"]: row for row in load_platforms(CATALOGUE)}


@pytest.mark.parametrize("row_id", sorted(EXPECTED))
def test_spot_values_against_the_model_files(rows, row_id):
    row, expected = rows[row_id], EXPECTED[row_id]
    assert row["platform_type"] == expected["platform_type"]
    assert row["builder"] is None
    assert row["turbine"] == "NREL 5 MW reference turbine"
    assert row["water_depth_m"] == expected["water_depth_m"]
    assert row["displacement_m3"] == expected["displacement_m3"]
    # System mass is the sum of the ElastoDyn masses (test_platform_system_mass_7307.py).
    assert row["system_mass_kg"] == expected["system_mass_kg"]
    for key, value in expected["mooring"].items():
        assert row["mooring"][key] == value, key
    assert row["mooring"]["nominal_diameter_m"] is None
    assert row["mooring"]["minimum_breaking_load_n"] is None
    assert row["mooring"]["pretension_n"] is None
    assert "not established" in row["gaps"]
    assert row["citation"]["source_class"] == "public_dataset"
    assert "dd5feaaa" in row["citation"]["revision"]


@pytest.mark.parametrize("row_id", sorted(EXPECTED))
def test_row_matches_its_basis_file(rows, row_id):
    row = rows[row_id]
    basis = yaml.safe_load((ROOT / row["basis_file"]).read_text(encoding="utf-8"))
    for field, path in BASIS_FIELDS.items():
        node = basis
        for key in path:
            node = node.get(key, {}) if isinstance(node, dict) else {}
        value = row
        for key in field.split("."):
            value = value[key]
        if value is None:
            assert not node or node.get("value") is None, field
        else:
            assert value == node["value"], field
            assert row["citation"]["catalogue_number"] in node["source"], field
    assert basis["published"]["platform_mass"]["value"] == EXPECTED[row_id]["platform_mass"]
    assert basis["mooring"]["volume_equivalent_diameter"]["value"] == EXPECTED[row_id]["diameter"]


@pytest.mark.parametrize("row_id", sorted(EXPECTED))
def test_buoyancy_exceeds_platform_mass(rows, row_id):
    row = rows[row_id]
    basis = yaml.safe_load((ROOT / row["basis_file"]).read_text(encoding="utf-8"))
    rho = basis["environment"]["water_density"]["value"]
    assert rho == 1025.0
    surplus = rho * row["displacement_m3"] - basis["published"]["platform_mass"]["value"]
    assert surplus == pytest.approx(EXPECTED[row_id]["surplus_kg"], abs=0.01)


def test_tlp_tendons_are_vertical_and_span_the_water_column(rows):
    basis = yaml.safe_load((ROOT / rows["nrel5-mit-nrel-tlp"]["basis_file"])
                           .read_text(encoding="utf-8"))
    fairlead = basis["mooring"]["fairlead"]["value"]
    anchor = basis["mooring"]["anchor_position"]["value"]
    assert fairlead[:2] == anchor[:2] == [27.0, 0.0]
    # Seabed at -200 m, fairlead at -47.89 m: 152.11 m span against the
    # 151.73 m unstretched tendon, so the tendon is stretched (taut) at rest.
    span = 200.0 - (-fairlead[2])
    assert span == pytest.approx(152.11, abs=1e-9)
    assert span > rows["nrel5-mit-nrel-tlp"]["mooring"]["unstretched_length_m"]


@pytest.mark.parametrize("row_id", sorted(EXPECTED))
def test_cases_expand_and_say_no_builder(rows, row_id):
    cases = expand_cases([rows[row_id]], sea_states=DEFAULT_SEA_STATES,
                         headings_deg=[0.0, 30.0, 60.0])
    assert len(cases) == 6
    assert cases[0]["geometry"]["platform_type"] == EXPECTED[row_id]["platform_type"]
    assert cases[0]["load_case"]["rotor_thrust"].startswith("not established")
    with pytest.raises(ValueError, match="no OrcaFlex builder"):
        to_modular_spec(cases[0])


def test_full_matrix_counts_five_platforms(rows):
    assert set(rows) == {"iea15-volturnus-s", "nrel5-oc4-deepcwind", "nrel5-oc3-hywind",
                         "nrel5-iti-barge", "nrel5-mit-nrel-tlp"}
    # 5 platforms x 2 sea states x 3 headings = 30 cases.
    cases = expand_cases(list(rows.values()), sea_states=DEFAULT_SEA_STATES,
                         headings_deg=[0.0, 30.0, 60.0])
    assert len({case["case_id"] for case in cases}) == 30
