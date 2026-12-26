"""OC3-Hywind spar row of the floating wind platform catalogue (#7307).

Spot values are the OpenFAST r-test (commit dd5feaaa) model inputs of
glue-codes/openfast/5MW_OC3Spar_DLL_WTurb_WavesIrr, recorded with their file
and line locators in docs/domains/orcaflex/wind/fowt-oc3-hywind/basis.yml:
- 5MW_OC3Spar_DLL_WTurb_WavesIrr.fst line 38: WtrDpth 320 m;
- NRELOffshrBsline5MW_OC3Hywind_HydroDyn.dat line 24: PtfmVol0 8029.21 m3;
- NRELOffshrBsline5MW_OC3Hywind_ElastoDyn.dat line 90: PtfmMass 7466330 kg;
- NRELOffshrBsline5MW_OC3Hywind_MAP.dat: line 4 Diam 0.09 m, MassDenInAir
  77.7066 kg/m, EA 384.243E6 N; line 13 UnstrLen 902.2 m; line 17
  "repeat 240 120" (one line plus two copies, three lines).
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


@pytest.fixture(scope="module")
def oc3():
    return {row["id"]: row for row in load_platforms(CATALOGUE)}["nrel5-oc3-hywind"]


def test_oc3_spot_values_against_the_model_files(oc3):
    assert oc3["platform_type"] == "spar"
    assert oc3["builder"] is None
    assert oc3["water_depth_m"] == 320.0
    assert oc3["displacement_m3"] == 8029.21
    # Sum of the ElastoDyn masses (test_platform_system_mass_7307.py).
    assert oc3["system_mass_kg"] == 8065654.49
    assert oc3["mooring"] == {
        "line_count": 3,
        "line_type": "single homogeneous line per MAP input (volume-equivalent, delta connection not modelled)",
        "nominal_diameter_m": None,
        "mass_per_length_kg_m": 77.7066,
        "axial_stiffness_n": 384243000.0,
        "minimum_breaking_load_n": None,
        "unstretched_length_m": 902.2,
        "pretension_n": None,
    }
    assert "not established" in oc3["gaps"]
    assert oc3["citation"]["source_class"] == "public_dataset"
    assert "dd5feaaa" in oc3["citation"]["revision"]


def test_oc3_matches_its_basis_file(oc3):
    basis = yaml.safe_load((ROOT / oc3["basis_file"]).read_text(encoding="utf-8"))
    for field, path in BASIS_FIELDS.items():
        node = basis
        for key in path:
            node = node.get(key, {}) if isinstance(node, dict) else {}
        value = oc3
        for key in field.split("."):
            value = value[key]
        if value is None:
            assert not node or node.get("value") is None, field
        else:
            assert value == node["value"], field
            assert oc3["citation"]["catalogue_number"] in node["source"], field
    assert basis["published"]["platform_mass"]["value"] == 7466330.0
    assert basis["mooring"]["volume_equivalent_diameter"]["value"] == 0.09


def test_oc3_hydrostatic_balance_is_consistent(oc3):
    # Buoyancy rho g V with WtrDens 1025 kg/m3 (fst line 33) exceeds the platform
    # mass alone: 1025 x 8029.21 = 8,229,940 kg against 7,466,330 kg, leaving
    # 763,610 kg for tower, rotor-nacelle and the vertical mooring pull.
    basis = yaml.safe_load((ROOT / oc3["basis_file"]).read_text(encoding="utf-8"))
    rho = basis["environment"]["water_density"]["value"]
    surplus = rho * oc3["displacement_m3"] - basis["published"]["platform_mass"]["value"]
    assert surplus == pytest.approx(763610.25, abs=0.01)
    assert surplus > 0


def test_oc3_cases_expand_and_say_no_builder(oc3):
    cases = expand_cases([oc3], sea_states=DEFAULT_SEA_STATES, headings_deg=[0.0, 30.0, 60.0])
    # 1 spar x 2 sea states x 3 headings = 6 cases.
    assert len(cases) == 6
    case = cases[0]
    assert case["geometry"]["platform_type"] == "spar"
    assert case["environment"]["water_depth_m"] == 320.0
    assert case["method"]["builder"] is None
    assert case["load_case"]["rotor_thrust"].startswith("not established")
    assert case["sources"]["report"] is not None
    with pytest.raises(ValueError, match="no OrcaFlex builder"):
        to_modular_spec(case)


def test_full_matrix_counts_three_platforms():
    names = {"iea15-volturnus-s", "nrel5-oc4-deepcwind", "nrel5-oc3-hywind"}
    rows = [row for row in load_platforms(CATALOGUE) if row["id"] in names]
    assert {row["id"] for row in rows} == names
    # 3 platforms x 2 sea states x 3 headings = 18 cases.
    cases = expand_cases(rows, sea_states=DEFAULT_SEA_STATES, headings_deg=[0.0, 30.0, 60.0])
    assert len({case["case_id"] for case in cases}) == 18
