"""Fixed offshore wind reference supports: catalogue, loader and neutral cases (#7306).

Spot values are checked against the cited files:
- IEA-15-240-RWT (IEA Wind TCP Task 37, commit 28ae083f), WT_Ontology/IEA-15-240-RWT.yaml,
  components.monopile: outer diameter 10.0 m; wall 0.055341 m from z -75 to -25 m,
  0.041058 m from 10 to 15 m; transition piece 100000 kg; outfitting factor 1.07;
  steel E 2.0e11 Pa, rho 7800 kg/m3. OpenFAST/IEA-15-240-RWT-Monopile/
  IEA-15-240-RWT-Monopile.fst: WtrDpth 30 m.
- OpenFAST r-test (commit dd5feaaa), glue-codes/openfast/5MW_OC3Mnpl_DLL_WTurb_WavesIrr:
  SubDyn PropSet 1, D 6.0 m, t 0.060 m, E 2.1e11 Pa, rho 8500 kg/m3, joints z -20.0001
  to 10 m; .fst WtrDpth 20 m.
"""
import math

import pytest

from digitalmodel.wind_energy.fixed_support_cases import (
    DEFAULT_DIRECTORY,
    expand_cases,
    load_supports,
    section_properties,
)


@pytest.fixture(scope="module")
def rows():
    return {row["id"]: row for row in load_supports(DEFAULT_DIRECTORY)}


def test_iea15_monopile_spot_values(rows):
    row = rows["iea15-monopile"]
    assert row["water_depth_m"] == 30.0
    assert row["pile_toe_z_m"] == -75.0
    assert row["transition_piece_mass_kg"] == 100000.0
    assert row["outfitting_factor"] == 1.07
    assert row["material"] == {"youngs_modulus_pa": 2.0e11, "density_kg_m3": 7800.0,
                               "poisson_ratio": 0.3, "yield_strength_pa": 3.45e8}
    sections = row["sections"]
    assert sections[0] == {"z_bottom_m": -75.0, "z_top_m": -25.0,
                           "outer_diameter_m": 10.0, "wall_thickness_m": 0.055341}
    assert sections[-1] == {"z_bottom_m": 10.0, "z_top_m": 15.0,
                            "outer_diameter_m": 10.0, "wall_thickness_m": 0.041058}
    assert [s["wall_thickness_m"] for s in sections] == [
        0.055341, 0.053449, 0.051509, 0.049527, 0.047517, 0.045517,
        0.043527, 0.042242, 0.041058]
    for lower, upper in zip(sections, sections[1:]):
        assert lower["z_top_m"] == upper["z_bottom_m"]
    assert row["citation"]["source_class"] == "public_dataset"
    assert "28ae083f" in row["citation"]["revision"]


def test_oc3_monopile_spot_values(rows):
    row = rows["nrel5-oc3-monopile"]
    assert row["water_depth_m"] == 20.0
    assert row["pile_toe_z_m"] is None
    assert row["material"]["youngs_modulus_pa"] == 2.1e11
    assert row["material"]["density_kg_m3"] == 8500.0
    assert row["sections"] == [{"z_bottom_m": -20.0001, "z_top_m": 10.0,
                                "outer_diameter_m": 6.0, "wall_thickness_m": 0.06}]
    assert "not established" in row["gaps"]


def test_section_properties_by_hand():
    # D 6.0 m, t 0.060 m: A = pi (6.0^2 - 5.88^2) / 4 = 1.11966 m2;
    # I = pi (1296 - 1195.389) / 64 = 4.93872 m4; mass 1.11966 * 8500 = 9517.1 kg/m.
    props = section_properties(6.0, 0.06, youngs_modulus_pa=2.1e11, density_kg_m3=8500.0)
    assert props["area_m2"] == pytest.approx(math.pi * (36.0 - 5.88**2) / 4, rel=1e-12)
    assert props["area_m2"] == pytest.approx(1.11966, rel=1e-5)
    assert props["second_moment_m4"] == pytest.approx(4.93872, rel=1e-5)
    assert props["mass_per_length_kg_m"] == pytest.approx(9517.1, rel=1e-5)
    assert props["bending_stiffness_nm2"] == pytest.approx(2.1e11 * 4.93872, rel=1e-5)
    with pytest.raises(ValueError, match="wall"):
        section_properties(1.0, 0.5, youngs_modulus_pa=2e11, density_kg_m3=7850.0)


SEA_STATES = [  # parametric inputs of the test, not site data
    {"name": "ss1", "hs_m": 2.0, "tp_s": 8.0, "gamma": 1.0, "source": "parametric (test input)"},
    {"name": "ss2", "hs_m": 5.0, "tp_s": 11.0, "gamma": 2.0, "source": "parametric (test input)"},
    {"name": "ss3", "hs_m": 8.0, "tp_s": 13.0, "gamma": 3.3, "source": "parametric (test input)"},
]


def test_worked_matrix_case_count(rows):
    # 2 supports x 3 sea states x 2 headings = 12 cases.
    cases = expand_cases(list(rows.values()), sea_states=SEA_STATES, headings_deg=[0.0, 90.0])
    assert len(cases) == 12
    assert len({case["case_id"] for case in cases}) == 12
    case = next(c for c in cases if c["case_id"] == "iea15-monopile_ss2_h90")
    assert set(case) >= {"geometry", "materials", "environment", "soil", "load_case"}
    assert case["environment"]["water_depth_m"] == 30.0
    assert case["environment"]["waves"]["hs_m"] == 5.0
    assert case["geometry"]["embedded_length_m"] == pytest.approx(45.0)
    assert case["soil"]["status"] == "not established"
    first = case["geometry"]["sections"][0]
    assert first["mass_per_length_kg_m"] == pytest.approx(
        math.pi * (10.0**2 - (10.0 - 2 * 0.055341) ** 2) / 4 * 7800.0, rel=1e-12)
    oc3 = next(c for c in cases if c["case_id"].startswith("nrel5-oc3-monopile"))
    assert oc3["geometry"]["embedded_length_m"] is None


def test_expand_refuses_bad_inputs(rows):
    with pytest.raises(ValueError, match="sea_states"):
        expand_cases(list(rows.values()), sea_states=[], headings_deg=[0.0])
    with pytest.raises(ValueError, match="headings"):
        expand_cases(list(rows.values()), sea_states=SEA_STATES, headings_deg=[400.0])
