"""OC4 jacket (NREL 5 MW) space-frame catalogue, SubDyn parser and neutral cases (#7306).

Spot values are checked against the cited file: OpenFAST r-test (commit dd5feaaa),
glue-codes/openfast/5MW_OC4Jckt_DLL_WTurb_WavesIrr_MGrowth/
NRELOffshrBsline5MW_OC4Jacket_SubDyn.dat:
- NJoints 64, NMembers 112, NPropSetsCyl 6, NReact 4 (joints 61-64), NInterf 8;
- joint 1 at (6.0, 6.0, -45.5) m, joint 24 at (4.0, 4.0, 16.15) m,
  joint 61 at (6.0, -6.0, -50.001) m;
- member 1 joints 1-2 PropSet 2; member 33 joints 8-3 PropSet 1;
  member 105 joints 58-1 PropSet 5;
- PropSet 1 D 0.8 m, t 0.020 m; PropSet 2 D 1.2 m, t 0.050 m;
  PropSet 5 D 2.082 m, t 0.491 m, rho 3339.12 kg/m3 (grouted connection,
  equivalent tube per the file header); E 2.1e11 Pa, G 8.0769e10 Pa.
5MW_OC4Jckt_DLL_WTurb_WavesIrr_MGrowth.fst line 38: WtrDpth 50 m.
"""
import math

import pytest

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.wind_energy.jacket_frames import (
    DEFAULT_DIRECTORY,
    expand_frame_cases,
    frame_summary,
    load_frames,
    parse_subdyn_frame,
)

MINI_SUBDYN = """\
---- STRUCTURE JOINTS: joints connect structure members (~Hydrodyn Input File) --------
             3   NJoints     - Number of joints (-)
JointID JointXss JointYss JointZss JointType JointDirX JointDirY JointDirZ JointStiff
  (-)     (m)      (m)      (m)       (-)      (-)       (-)       (-)     (Nm/rad)
   1      0.0      0.0    -10.0        1      0.0       0.0       0.0      0.0
   2      0.0      0.0      0.0        1      0.0       0.0       0.0      0.0
   3      3.0      4.0      0.0        1      0.0       0.0       0.0      0.0
------------------- BASE REACTION JOINTS: 1/0 for Locked/Free DOF @ each Reaction Node ---------------------
             1   NReact      - Number of Joints with reaction forces
RJointID   RctTDXss    RctTDYss    RctTDZss    RctRDXss    RctRDYss    RctRDZss     SSIfile
  (-)       (flag)      (flag)      (flag)      (flag)      (flag)      (flag)      (string)
   1           1           1           1           1           1           1        ""
------- INTERFACE JOINTS: 1/0 for Locked (to the TP)/Free DOF @each Interface Joint ---------
             1   NInterf     - Number of interface joints locked to the Transition Piece (TP)
IJointID     TPID      ItfTDXss    ItfTDYss    ItfTDZss    ItfRDXss    ItfRDYss    ItfRDZss
  (-)        (-)        (flag)      (flag)      (flag)      (flag)      (flag)      (flag)
   3          1           1           1           1           1           1           1
----------------------------------- MEMBERS -------------------------------------------
             2   NMembers    - Number of members (-)
MemberID   MJointID1   MJointID2   MPropSetID1   MPropSetID2  MType  MSpin/COSMID
  (-)         (-)         (-)          (-)           (-)        (-)    (deg/-)
   1           1           2            1             1          1c        0
   2           2           3            1             1          1c        0
------------------ CIRCULAR BEAM CROSS-SECTION PROPERTIES -----------------------------
             1   NPropSetsCyl - Number of structurally unique circular cross-sections
PropSetID     YoungE          ShearG          MatDens          XsecD           XsecT
  (-)         (N/m2)          (N/m2)          (kg/m3)           (m)             (m)
   1        2.10000e+11     8.07690e+10       7850.00         1.000000        0.050000
----------------- RECTANGULAR BEAM CROSS-SECTION PROPERTIES ---------------------------
"""


@pytest.fixture(scope="module")
def oc4():
    rows = {row["id"]: row for row in load_frames(DEFAULT_DIRECTORY)}
    return rows["nrel5-oc4-jacket"]


def test_parser_reads_tables_and_counts():
    frame = parse_subdyn_frame(MINI_SUBDYN)
    assert frame["joints"] == [
        {"id": 1, "x_m": 0.0, "y_m": 0.0, "z_m": -10.0},
        {"id": 2, "x_m": 0.0, "y_m": 0.0, "z_m": 0.0},
        {"id": 3, "x_m": 3.0, "y_m": 4.0, "z_m": 0.0},
    ]
    assert frame["members"][1] == {"id": 2, "joint_1": 2, "joint_2": 3,
                                   "section_1": 1, "section_2": 1}
    assert frame["cross_sections"] == [
        {"id": 1, "youngs_modulus_pa": 2.1e11, "shear_modulus_pa": 8.0769e10,
         "density_kg_m3": 7850.0, "outer_diameter_m": 1.0, "wall_thickness_m": 0.05}]
    assert frame["reaction_joints"] == [1]
    assert frame["interface_joints"] == [3]


def test_parser_refuses_count_mismatch():
    with pytest.raises(ValueError, match="NMembers"):
        parse_subdyn_frame(MINI_SUBDYN.replace("2   NMembers", "3   NMembers"))


def test_mini_frame_summary_by_hand():
    frame = parse_subdyn_frame(MINI_SUBDYN)
    summary = frame_summary(frame)
    # Member lengths 10.0 m and 5.0 m (3-4-5 triangle); A = pi (1.0^2 - 0.9^2) / 4.
    area = math.pi * (1.0 - 0.81) / 4
    assert summary["member_lengths_m"] == pytest.approx([10.0, 5.0])
    assert summary["total_member_length_m"] == pytest.approx(15.0)
    assert summary["mass_kg"] == pytest.approx(15.0 * area * 7850.0, rel=1e-12)


def test_oc4_counts_and_spot_values(oc4):
    assert oc4["water_depth_m"] == 50.0
    assert len(oc4["joints"]) == 64
    assert len(oc4["members"]) == 112
    assert len(oc4["cross_sections"]) == 6
    assert oc4["reaction_joints"] == [61, 62, 63, 64]
    assert oc4["interface_joints"] == [24, 28, 32, 36, 53, 54, 55, 56]
    joints = {j["id"]: j for j in oc4["joints"]}
    assert joints[1] == {"id": 1, "x_m": 6.0, "y_m": 6.0, "z_m": -45.5}
    assert joints[24] == {"id": 24, "x_m": 4.0, "y_m": 4.0, "z_m": 16.15}
    assert joints[61] == {"id": 61, "x_m": 6.0, "y_m": -6.0, "z_m": -50.001}
    members = {m["id"]: m for m in oc4["members"]}
    assert members[1] == {"id": 1, "joint_1": 1, "joint_2": 2, "section_1": 2, "section_2": 2}
    assert members[33] == {"id": 33, "joint_1": 8, "joint_2": 3, "section_1": 1, "section_2": 1}
    assert members[105] == {"id": 105, "joint_1": 58, "joint_2": 1,
                            "section_1": 5, "section_2": 5}
    sections = {s["id"]: s for s in oc4["cross_sections"]}
    assert (sections[1]["outer_diameter_m"], sections[1]["wall_thickness_m"]) == (0.8, 0.02)
    assert (sections[2]["outer_diameter_m"], sections[2]["wall_thickness_m"]) == (1.2, 0.05)
    assert sections[5] == {"id": 5, "youngs_modulus_pa": 2.1e11, "shear_modulus_pa": 8.0769e10,
                           "density_kg_m3": 3339.12, "outer_diameter_m": 2.082,
                           "wall_thickness_m": 0.491}
    assert oc4["citation"]["source_class"] == "public_dataset"
    assert "dd5feaaa" in oc4["citation"]["revision"]


def test_oc4_geometry_is_four_fold_symmetric(oc4):
    # Mirror in x and in y maps the joint set onto itself (square jacket, legs at +-x, +-y).
    points = {(j["x_m"], j["y_m"], j["z_m"]) for j in oc4["joints"]}
    assert {(-x, y, z) for x, y, z in points} == points
    assert {(x, -y, z) for x, y, z in points} == points
    zs = [j["z_m"] for j in oc4["joints"]]
    assert min(zs) == -50.001 and max(zs) == 20.15


def test_oc4_summary_matches_hand_sum(oc4):
    summary = frame_summary(oc4)
    joints = {j["id"]: j for j in oc4["joints"]}
    sections = {s["id"]: s for s in oc4["cross_sections"]}
    expected = 0.0
    for member in oc4["members"]:
        a, b = joints[member["joint_1"]], joints[member["joint_2"]]
        length = math.dist((a["x_m"], a["y_m"], a["z_m"]), (b["x_m"], b["y_m"], b["z_m"]))
        s = sections[member["section_1"]]
        d, t = s["outer_diameter_m"], s["wall_thickness_m"]
        expected += length * math.pi * (d**2 - (d - 2 * t) ** 2) / 4 * s["density_kg_m3"]
    assert summary["mass_kg"] == pytest.approx(expected, rel=1e-12)
    # Leg member 1: joint 1 (6, 6, -45.5) to joint 2 (6, 6, -45.0) is 0.5 m long.
    assert summary["member_lengths_m"][0] == pytest.approx(0.5)
    assert min(summary["member_lengths_m"]) > 0


def test_loader_refuses_member_to_missing_joint(tmp_path, oc4):
    import json
    import shutil
    for name in ("schema.json", "sources.yml", "data.json"):
        shutil.copy(DEFAULT_DIRECTORY / name, tmp_path / name)
    data = json.loads((tmp_path / "data.json").read_text())
    data["records"][0]["members"][0]["joint_2"] = 999
    (tmp_path / "data.json").write_text(json.dumps(data))
    with pytest.raises(CatalogueValidationError, match="joint"):
        load_frames(tmp_path)


SEA_STATES = [  # parametric inputs of the test, not site data
    {"name": "ss1", "hs_m": 2.0, "tp_s": 8.0, "gamma": 1.0, "source": "parametric (test input)"},
    {"name": "ss2", "hs_m": 5.0, "tp_s": 11.0, "gamma": 2.0, "source": "parametric (test input)"},
    {"name": "ss3", "hs_m": 8.0, "tp_s": 13.0, "gamma": 3.3, "source": "parametric (test input)"},
]


def test_worked_matrix_case_count(oc4):
    # 1 jacket x 3 sea states x 4 headings = 12 cases.
    cases = expand_frame_cases([oc4], sea_states=SEA_STATES,
                               headings_deg=[0.0, 45.0, 90.0, 180.0])
    assert len(cases) == 12
    assert len({case["case_id"] for case in cases}) == 12
    case = next(c for c in cases if c["case_id"] == "nrel5-oc4-jacket_ss3_h45")
    assert set(case) >= {"geometry", "materials", "environment", "soil", "load_case"}
    assert case["geometry"]["type"] == "space_frame"
    assert len(case["geometry"]["members"]) == 112
    assert case["environment"]["water_depth_m"] == 50.0
    assert case["environment"]["waves"]["heading_deg"] == 45.0
    assert case["soil"]["status"] == "not established"
    assert case["geometry"]["supports"]["reaction_joints"] == [61, 62, 63, 64]


def test_changelog_does_not_call_frame_mass_steel(oc4):
    """The frame mass includes PropSet 5 (grouted connection, 3339.12 kg/m3), so it is not steel."""
    from pathlib import Path

    fragment = (Path(__file__).resolve().parents[2] / "changelog.d"
                / "7306-oc4-jacket-frame.md").read_text(encoding="utf-8")
    grout = [s for s in oc4["cross_sections"] if s["density_kg_m3"] != 7850.0]
    assert [s["id"] for s in grout] == [5]
    assert "steel mass" not in fragment.replace("not a steel mass", "")
    assert "grouted connection" in fragment


def test_subdyn_released_rotations_cannot_be_exported_as_clamped():
    # OpenFAST v4.0.5 SubDyn reaction table, translations fixed, rotations free.
    released = MINI_SUBDYN.replace('1           1           1        ""', '0 0 0 ""')
    with pytest.raises(ValueError, match="clamped"):
        parse_subdyn_frame(released)


@pytest.mark.parametrize("ends", [(1, 2), (2, 1)])
def test_frame_mass_refuses_tapered_members(ends):
    frame = parse_subdyn_frame(MINI_SUBDYN)
    section = frame["cross_sections"][0]
    section["wall_thickness_m"] = 0.03
    frame["cross_sections"].append(dict(section, id=2, outer_diameter_m=2.0))
    frame["members"][0].update(section_1=ends[0], section_2=ends[1])
    with pytest.raises(ValueError, match="taper"):
        frame_summary(frame)


# --- Tower and ElastoDyn platform mass (OpenFAST r-test commit dd5feaaa,
# 5MW_OC4Jckt_DLL_WTurb_WavesIrr_MGrowth/NRELOffshrBsline5MW_OC4Jacket_ElastoDyn.dat:
# TowerHt 88.15 m, TowerBsHt 20.15 m, PtfmMass 666000 kg, PtfmCMzt 18.15 m,
# PtfmRIner = PtfmPIner 6002880 kg m2, PtfmYIner 10229800 kg m2;
# ..._ElastoDyn_Tower.dat: 22 stations, HtFract 0 to 1, TMassDen 4900.472786 to
# 3260.985159 kg/m, TwFAStif = TwSSStif 4.5556e11 to 1.5481e11 N m2.)
OC4_FRACTIONS = [0.0, 0.025, 0.075, 0.125, 0.175, 0.225, 0.275, 0.325, 0.375, 0.425, 0.475,
                 0.525, 0.575, 0.625, 0.675, 0.725, 0.775, 0.825, 0.875, 0.925, 0.975, 1.0]
OC4_MASS_DEN = [4900.472786, 4900.472786, 4200.272421, 4057.180384, 3915.575049,
                3770.476234, 3626.859482, 3477.860118, 3291.027294, 3102.11339, 3123.48485,
                2969.643543, 2639.437112, 2517.768961, 2398.659195, 2282.133754, 2173.8144,
                2344.181633, 2687.066514, 2971.054769, 3260.985159, 3260.985159]


def test_oc4_tower_stations_from_the_elastodyn_file(oc4):
    tower = oc4["tower"]
    assert tower["form"] == "distributed_stations"
    assert tower["base_z_m"] == 20.15 and tower["top_z_m"] == 88.15
    assert [s["height_fraction"] for s in tower["stations"]] == OC4_FRACTIONS
    assert [s["mass_per_length_kg_m"] for s in tower["stations"]] == OC4_MASS_DEN
    assert tower["stations"][0]["fore_aft_stiffness_nm2"] == 4.5556e11
    assert tower["stations"][-1]["side_side_stiffness_nm2"] == 1.5481e11
    assert tower["citation"]["source_class"] == "public_dataset"


def test_oc4_tower_mass_by_hand(oc4):
    # Piecewise-linear TMassDen over 68 m: sum of 68 (f1 - f0) (m0 + m1) / 2 = 216614.228 kg.
    from digitalmodel.wind_energy.fixed_support_cases import tower_properties
    mass = sum(68.0 * (f1 - f0) * (m0 + m1) / 2 for f0, f1, m0, m1 in
               zip(OC4_FRACTIONS, OC4_FRACTIONS[1:], OC4_MASS_DEN, OC4_MASS_DEN[1:]))
    assert mass == pytest.approx(216614.228, rel=1e-8)
    result = tower_properties(oc4)
    assert result["mass_kg"] == pytest.approx(mass, rel=1e-12)
    assert 20.15 < result["centre_of_mass_z_m"] < 88.15


def test_oc4_platform_mass_from_the_elastodyn_file(oc4):
    platform = oc4["platform_mass"]
    assert platform["mass_kg"] == 666000.0
    assert platform["centre_z_m"] == 18.15
    assert platform["roll_inertia_kg_m2"] == 6002880.0
    assert platform["pitch_inertia_kg_m2"] == 6002880.0
    assert platform["yaw_inertia_kg_m2"] == 10229800.0


def test_oc4_tower_base_meets_the_interface_joints(tmp_path, oc4):
    import json
    import shutil
    top = max(j["z_m"] for j in oc4["joints"] if j["id"] in set(oc4["interface_joints"]))
    assert oc4["tower"]["base_z_m"] == top
    for name in ("schema.json", "sources.yml", "data.json"):
        shutil.copy(DEFAULT_DIRECTORY / name, tmp_path / name)
    data = json.loads((tmp_path / "data.json").read_text())
    data["records"][0]["tower"]["base_z_m"] = 21.0
    (tmp_path / "data.json").write_text(json.dumps(data))
    with pytest.raises(CatalogueValidationError, match="tower base"):
        load_frames(tmp_path)


def test_oc4_cases_carry_tower_and_platform_mass(oc4):
    cases = expand_frame_cases([oc4], sea_states=SEA_STATES[:1], headings_deg=[0.0])
    geometry = cases[0]["geometry"]
    assert geometry["tower"]["mass_kg"] == pytest.approx(216614.228, rel=1e-8)
    assert geometry["platform_mass"]["mass_kg"] == 666000.0
