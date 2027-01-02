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


# --- Tower properties -------------------------------------------------------
# OpenFAST r-test (commit dd5feaaa), 5MW_OC3Mnpl_DLL_WTurb_WavesIrr:
#   NRELOffshrBsline5MW_OC3Monopile_ElastoDyn.dat TowerBsHt 10 m, TowerHt 87.6 m;
#   NRELOffshrBsline5MW_OC3Monopile_ElastoDyn_Tower.dat DISTRIBUTED TOWER PROPERTIES,
#   11 stations, HtFract 0 to 1: TMassDen 4306.51 to 1953.87 kg/m,
#   TwFAStif = TwSSStif 4.7449e11 to 8.949e10 N m2.
# IEA-15-240-RWT (commit 28ae083f), WT_Ontology/IEA-15-240-RWT.yaml, components.tower:
#   z 15 to 144.386 m, D 10.0 to 6.5 m, wall 0.039496 m (15 to 28 m) to 0.023998 m
#   (132.001 to 144.386 m), outfitting factor 1.07, material steel.
from digitalmodel.wind_energy.fixed_support_cases import tower_properties  # noqa: E402

OC3_MASS_DEN = [4306.51, 4030.44, 3763.45, 3505.52, 3256.66, 3016.86,
                2786.13, 2564.46, 2351.87, 2148.34, 1953.87]
OC3_EI = [4.7449e11, 4.1308e11, 3.5783e11, 3.0830e11, 2.6408e11, 2.2480e11,
          1.9006e11, 1.5949e11, 1.3277e11, 1.0954e11, 8.9490e10]


def test_oc3_tower_stations_from_the_elastodyn_file(rows):
    tower = rows["nrel5-oc3-monopile"]["tower"]
    assert tower["form"] == "distributed_stations"
    assert tower["base_z_m"] == 10.0 and tower["top_z_m"] == 87.6
    stations = tower["stations"]
    assert [s["height_fraction"] for s in stations] == pytest.approx(
        [i / 10 for i in range(11)], abs=0)
    assert [s["mass_per_length_kg_m"] for s in stations] == OC3_MASS_DEN
    assert [s["fore_aft_stiffness_nm2"] for s in stations] == OC3_EI
    assert [s["side_side_stiffness_nm2"] for s in stations] == OC3_EI
    assert tower["citation"]["source_class"] == "public_dataset"
    assert "dd5feaaa" in tower["citation"]["revision"]


def test_iea15_tower_sections_from_the_ontology(rows):
    tower = rows["iea15-monopile"]["tower"]
    assert tower["form"] == "tube_sections"
    assert tower["base_z_m"] == 15.0 and tower["top_z_m"] == 144.386
    assert tower["outfitting_factor"] == 1.07
    sections = tower["sections"]
    assert len(sections) == 10
    assert sections[0] == {"z_bottom_m": 15.0, "z_top_m": 28.0,
                           "outer_diameter_bottom_m": 10.0, "outer_diameter_top_m": 10.0,
                           "wall_thickness_m": 0.039496}
    assert sections[-1] == {"z_bottom_m": 132.0, "z_top_m": 144.386,
                            "outer_diameter_bottom_m": 6.572, "outer_diameter_top_m": 6.5,
                            "wall_thickness_m": 0.023998}
    assert [s["outer_diameter_top_m"] for s in sections] == [
        10.0, 9.926, 9.443, 8.833, 8.151, 7.39, 6.909, 6.748, 6.572, 6.5]
    assert [s["wall_thickness_m"] for s in sections] == [
        0.039496, 0.036456, 0.033779, 0.032192, 0.030708, 0.029101,
        0.027213, 0.024009, 0.020826, 0.023998]


def test_oc3_tower_mass_by_hand(rows):
    # Piecewise-linear TMassDen over 77.6 m, 10 intervals of 7.76 m:
    # mass = sum 7.76 (m_i + m_i+1) / 2 = 237098.4192 kg. The first moment of a linear
    # m over [z0, z1] is L (m0 (2 z0 + z1) + m1 (z0 + 2 z1)) / 6: centre of mass 43.82070 m.
    length = 7.76
    mass = sum(length * (a + b) / 2 for a, b in zip(OC3_MASS_DEN, OC3_MASS_DEN[1:]))
    assert mass == pytest.approx(237098.4192, rel=1e-10)
    z = [10.0 + length * i for i in range(11)]
    moment = sum(length * (m0 * (2 * z0 + z1) + m1 * (z0 + 2 * z1)) / 6
                 for m0, m1, z0, z1 in zip(OC3_MASS_DEN, OC3_MASS_DEN[1:], z, z[1:]))
    result = tower_properties(rows["nrel5-oc3-monopile"])
    assert result["mass_kg"] == pytest.approx(mass, rel=1e-12)
    assert result["centre_of_mass_z_m"] == pytest.approx(moment / mass, rel=1e-12)
    assert result["centre_of_mass_z_m"] == pytest.approx(43.82070, abs=1e-5)
    assert result["mass_with_outfitting_kg"] is None
    assert result["stations"][0]["z_m"] == 10.0
    assert result["stations"][1]["z_m"] == pytest.approx(17.76, rel=1e-12)
    assert result["stations"][-1]["z_m"] == pytest.approx(87.6, rel=1e-12)


def test_iea15_tower_mass_and_stiffness_by_hand(rows):
    # A tube with a linear diameter and constant wall has A = pi t (D - t), linear in z,
    # so each section's mass is pi t (D_mean - t) L rho exactly.
    tower = rows["iea15-monopile"]["tower"]
    rho, youngs = 7800.0, 2.0e11
    first = math.pi * 0.039496 * (10.0 - 0.039496) * 13.0 * rho
    assert first == pytest.approx(125_320.54, rel=1e-6)
    mass = sum(math.pi * s["wall_thickness_m"]
               * ((s["outer_diameter_bottom_m"] + s["outer_diameter_top_m"]) / 2
                  - s["wall_thickness_m"]) * (s["z_top_m"] - s["z_bottom_m"]) * rho
               for s in tower["sections"])
    result = tower_properties(rows["iea15-monopile"])
    assert result["mass_kg"] == pytest.approx(mass, rel=1e-12)
    assert result["mass_with_outfitting_kg"] == pytest.approx(1.07 * mass, rel=1e-12)
    assert tower["base_z_m"] < result["centre_of_mass_z_m"] < tower["top_z_m"]
    base = result["stations"][0]
    inner = 10.0 - 2 * 0.039496
    assert base["z_m"] == 15.0
    assert base["fore_aft_stiffness_nm2"] == pytest.approx(
        youngs * math.pi * (10.0**4 - inner**4) / 64, rel=1e-12)
    top = result["stations"][-1]
    assert top["z_m"] == 144.386
    assert top["mass_per_length_kg_m"] == pytest.approx(
        math.pi * 0.023998 * (6.5 - 0.023998) * rho, rel=1e-12)


def test_tower_base_must_meet_the_support_top(tmp_path):
    import json
    import shutil
    for name in ("data.json", "schema.json", "sources.yml"):
        shutil.copy(DEFAULT_DIRECTORY / name, tmp_path / name)
    data = json.loads((tmp_path / "data.json").read_text(encoding="utf-8"))
    data["records"][1]["tower"]["base_z_m"] = 11.0
    (tmp_path / "data.json").write_text(json.dumps(data), encoding="utf-8")
    from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
    with pytest.raises(CatalogueValidationError, match="tower base"):
        load_supports(tmp_path)


def test_cases_carry_the_tower(rows):
    cases = expand_cases([rows["nrel5-oc3-monopile"]], sea_states=SEA_STATES[:1],
                         headings_deg=[0.0])
    tower = cases[0]["geometry"]["tower"]
    assert tower["mass_kg"] == pytest.approx(237098.4192, rel=1e-10)
    assert tower["citation_id"] == "openfast-rtest-oc3-monopile-tower"
