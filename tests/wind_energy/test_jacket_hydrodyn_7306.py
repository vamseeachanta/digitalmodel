"""OC4 jacket hydrodynamic coefficients, flooding and marine growth (#7306, HydroDyn slice).

Spot values are checked against the cited file: OpenFAST r-test (commit dd5feaaa),
glue-codes/openfast/5MW_OC4Jckt_DLL_WTurb_WavesIrr_MGrowth/
NRELOffshrBsline5MW_OC4Jacket_HydroDyn.dat:
- SIMPLE CYLINDRICAL-MEMBER HYDRODYNAMIC COEFFICIENTS (model 1): every
  coefficient 1.00 (SimplCd, SimplCdMG, SimplCa, SimplCaMG, SimplCp, ...);
- AXIAL COEFFICIENTS: NAxCoef 1; AxCoefID 1 AxCd 0.00, AxCa 1.00, AxCp 1.00;
- MEMBERS: NMembers 112, MCoefMod 1 for every member; member 33 joints 3-8,
  member 105 joints 1-58 (SubDyn writes these two the other way round);
- FILLED MEMBERS: NFillGroups 1, 32 members (1-18, 21, 22, 25, 26, 29, 30,
  105-112), FillFSLoc 0.00 m, FillDens 1025 kg/m3;
- MARINE GROWTH: NMGDepths 2; MGDpth -2.00 m and -40.00 m, MGThck 0.100 m,
  MGDens 1100 kg/m3.
"""
import copy
import json
import shutil

import pytest

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.wind_energy.jacket_frames import (
    DEFAULT_DIRECTORY,
    expand_frame_cases,
    load_frames,
    parse_hydrodyn_members,
)

from tests.wind_energy.test_jacket_frames_7306 import SEA_STATES

MINI_HYDRODYN = """\
---------------------- AXIAL COEFFICIENTS --------------------------------------
             1   NAxCoef        - Number of axial coefficients (-)
AxCoefID  AxCd     AxCa     AxCp    AxFDMod   AxVnCOff  AxFDLoFSc
   (-)    (-)      (-)      (-)     (switch)   (Hz)       (-)
    1     0.00     1.00     1.00      0        0.00       1.00
---------------------- MEMBER JOINTS -------------------------------------------
             3   NJoints        - Number of joints (-)
JointID   Jointxi     Jointyi     Jointzi  JointAxID   JointOvrlp
   (-)     (m)         (m)         (m)        (-)       (switch)
    1     0.00000     0.00000   -10.00000      1            0
    2     0.00000     0.00000     0.00000      1            0
    3     3.00000     4.00000     0.00000      1            0
---------------- CYLINDRICAL MEMBER CROSS-SECTION PROPERTIES -------------------
             1   NPropSetsCyl    - Number of cylindrical member property sets (-)
PropSetID    PropD         PropThck
   (-)        (m)            (m)
    1        1.00000        0.05000
-------- SIMPLE CYLINDRICAL-MEMBER HYDRODYNAMIC COEFFICIENTS (model 1) ---------
     SimplCd    SimplCdMG    SimplCa    SimplCaMG    SimplCp    SimplCpMG   SimplAxCd  SimplAxCdMG   SimplAxCa  SimplAxCaMG  SimplAxCp   SimplAxCpMG    SimplCb    SimplCbMG
       (-)         (-)         (-)         (-)         (-)         (-)         (-)         (-)         (-)         (-)         (-)         (-)            (-)         (-)
       0.70        0.90        1.00        0.80        1.00        1.00        0.00        0.00        0.00        0.00        1.00        1.00           1.00        1.00
-------------------- MEMBERS -------------------------------------------------
             2   NMembers       - Number of members (-)
MemberID  MJointID1  MJointID2  MPropSetID1  MPropSetID2  MSecGeom    MSpinOrient   MDivSize   MCoefMod  MHstLMod  PropPot
  (-)        (-)        (-)         (-)          (-)      (switch)       (deg)        (m)      (switch)  (switch)  (flag)
   1          1          2           1            1           1            0         1.0000        1         1     FALSE
   2          3          2           1            1           1            0         1.0000        1         1     FALSE
---------------------- FILLED MEMBERS ------------------------------------------
             1   NFillGroups     - Number of filled member groups (-)
FillNumM FillMList             FillFSLoc     FillDens
(-)      (-)                   (m)           (kg/m^3)
    1   1     0.00           1025
---------------------- MARINE GROWTH -------------------------------------------
             2   NMGDepths      - Number of marine-growth depths specified (-)
MGDpth     MGThck       MGDens
(m)        (m)         (kg/m^3)
  -2.00     0.100    1100
  -8.00     0.050    1100
---------------------- MEMBER OUTPUT LIST --------------------------------------
"""


@pytest.fixture(scope="module")
def oc4():
    return {row["id"]: row for row in load_frames(DEFAULT_DIRECTORY)}["nrel5-oc4-jacket"]


def test_parser_reads_coefficients_flooding_and_marine_growth():
    hydro = parse_hydrodyn_members(MINI_HYDRODYN)
    assert hydro["simple_coefficients"]["cd"] == 0.70
    assert hydro["simple_coefficients"]["cd_mg"] == 0.90
    assert hydro["simple_coefficients"]["ca_mg"] == 0.80
    assert hydro["simple_coefficients"]["ax_cd"] == 0.0
    assert hydro["axial_coefficients"] == [
        {"id": 1, "cd": 0.0, "ca": 1.0, "cp": 1.0}]
    assert hydro["members"] == [
        {"id": 1, "joint_1": 1, "joint_2": 2, "coefficient_model": "simple"},
        {"id": 2, "joint_1": 3, "joint_2": 2, "coefficient_model": "simple"}]
    assert hydro["filled_members"] == [
        {"members": [1], "free_surface_z_m": 0.0, "fill_density_kg_m3": 1025.0}]
    assert hydro["marine_growth"] == [
        {"z_m": -2.0, "thickness_m": 0.1, "density_kg_m3": 1100.0},
        {"z_m": -8.0, "thickness_m": 0.05, "density_kg_m3": 1100.0}]
    assert hydro["joints"][2] == {"id": 3, "x_m": 3.0, "y_m": 4.0, "z_m": 0.0}
    assert hydro["cross_sections"] == [
        {"id": 1, "outer_diameter_m": 1.0, "wall_thickness_m": 0.05}]


def test_parser_refuses_coefficient_tables_it_does_not_read():
    text = MINI_HYDRODYN.replace("1.0000        1         1     FALSE\n   2",
                                 "1.0000        2         1     FALSE\n   2")
    with pytest.raises(ValueError, match="MCoefMod 2"):
        parse_hydrodyn_members(text)


def test_parser_refuses_fill_count_mismatch():
    with pytest.raises(ValueError, match="FillNumM"):
        parse_hydrodyn_members(MINI_HYDRODYN.replace("    1   1     0.00", "    2   1     0.00"))


@pytest.mark.parametrize(("keyword", "actual", "declared"), [
    ("NFillGroups", 1, 0),
    ("NFillGroups", 1, 2),
    ("NMGDepths", 2, 1),
])
def test_parser_refuses_inconsistent_hydrodynamic_row_counts(keyword, actual, declared):
    text = MINI_HYDRODYN.replace(f"{actual}   {keyword}", f"{declared}   {keyword}")
    with pytest.raises(ValueError, match=keyword):
        parse_hydrodyn_members(text)


def test_oc4_hydrodynamics_spot_values(oc4):
    hydro = oc4["hydrodynamics"]
    assert hydro["citation"]["source_class"] == "public_dataset"
    assert "HydroDyn" in hydro["citation"]["title"]
    assert set(hydro["simple_coefficients"].values()) == {1.0}
    assert len(hydro["simple_coefficients"]) == 14
    assert hydro["axial_coefficients"] == [{"id": 1, "cd": 0.0, "ca": 1.0, "cp": 1.0}]
    assert len(hydro["members"]) == 112
    assert {m["coefficient_model"] for m in hydro["members"]} == {"simple"}
    members = {m["id"]: m for m in hydro["members"]}
    assert (members[33]["joint_1"], members[33]["joint_2"]) == (3, 8)
    assert (members[105]["joint_1"], members[105]["joint_2"]) == (1, 58)
    (fill,) = hydro["filled_members"]
    assert fill["members"] == [*range(1, 19), 21, 22, 25, 26, 29, 30, *range(105, 113)]
    assert (fill["free_surface_z_m"], fill["fill_density_kg_m3"]) == (0.0, 1025.0)
    assert hydro["marine_growth"] == [
        {"z_m": -2.0, "thickness_m": 0.1, "density_kg_m3": 1100.0},
        {"z_m": -40.0, "thickness_m": 0.1, "density_kg_m3": 1100.0}]


def _copy(tmp_path):
    for name in ("schema.json", "sources.yml", "data.json"):
        shutil.copy(DEFAULT_DIRECTORY / name, tmp_path / name)
    return json.loads((tmp_path / "data.json").read_text())


def test_loader_refuses_hydrodynamic_member_not_in_the_frame(tmp_path):
    data = _copy(tmp_path)
    data["records"][0]["hydrodynamics"]["members"][0]["joint_2"] = 64
    (tmp_path / "data.json").write_text(json.dumps(data))
    with pytest.raises(CatalogueValidationError, match="hydrodynamic member 1"):
        load_frames(tmp_path)


def test_loader_refuses_fill_of_an_unknown_member(tmp_path):
    data = _copy(tmp_path)
    data["records"][0]["hydrodynamics"]["filled_members"][0]["members"].append(999)
    (tmp_path / "data.json").write_text(json.dumps(data))
    with pytest.raises(CatalogueValidationError, match="filled member"):
        load_frames(tmp_path)


def test_cases_carry_the_hydrodynamic_inputs(oc4):
    cases = expand_frame_cases([oc4], sea_states=SEA_STATES, headings_deg=[0.0, 90.0])
    assert len(cases) == 6
    hydro = cases[0]["hydrodynamics"]
    assert hydro["marine_growth"][1]["z_m"] == -40.0
    assert hydro["citation_id"] == "openfast-rtest-oc4-jacket-hydrodyn"
    assert "citation" not in hydro
    no_hydro = copy.deepcopy(oc4)
    del no_hydro["hydrodynamics"]
    case = expand_frame_cases([no_hydro], sea_states=SEA_STATES[:1], headings_deg=[0.0])[0]
    assert case["hydrodynamics"] == "not established"
