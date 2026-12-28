"""Hand checks for 40 in chord joints and a 24 in tubular member."""
import math

import pytest

from digitalmodel.structural.jacket_topside import hydrostatic_checks as hydro
from digitalmodel.structural.jacket_topside.joint_checks import (
    ChordLoads, JointGeometry, JointLoads, joint_strength_uc,
)
from digitalmodel.structural.jacket_topside.member_checks import (
    MemberLoads, TubularSection, member_checks,
)
from digitalmodel.structural.jacket_topside.workflow import JacketChecksWorkflow


def joint(same=False, gap=4, wall=.75, **kw):
    geometry = JointGeometry(40, 1, [45 if same else 90]*2, [20]*2, [wall]*2, gap, same)
    return joint_strength_uc(geometry, JointLoads(500), 50, ChordLoads(0, 0, 0), **kw)


@pytest.mark.parametrize("bad", ["false", math.nan])
def test_joint_flag(bad):
    with pytest.raises(ValueError, match="one_third_increase"):
        joint(one_third_increase=bad)
    assert joint().unity_check == pytest.approx(500 / 306.25)


def test_hoop_flag():
    with pytest.raises(ValueError, match="one_third_increase"):
        hydro.hoop_buckling_uc(80, 1, 50, 29000, .3, 160, "false")
    assert hydro.hoop_buckling_uc(80, 1, 50, 29000, .3, 160)["unity_check"] == pytest.approx(1.10925, abs=1e-5)


def test_opposite_k():
    with pytest.raises(ValueError, match="same"):
        joint(classification={"K": 1})


def test_overlap():
    with pytest.raises(ValueError, match="overlap"):
        joint(True, -2, classification={"T/Y": 1})


def test_index():
    with pytest.raises(ValueError, match="brace_index"):
        joint(brace_index=True)


def compression(fb=10, fhe=21.636332):
    return hydro.compression_pressure_uc(10, fb, 10, 50, 32, 217.5, 47.606978, fhe, 21.636332, 2)


def test_bending_tension():
    with pytest.raises(ValueError, match="fb"):
        hydro.tension_pressure_uc(20, -8, 6, 50, 21.636332)
    assert hydro.tension_pressure_uc(20, 8, 6, 50, 21.636332)["unity_check"] == pytest.approx(1.28270, abs=1e-5)


@pytest.mark.parametrize("fb,fhe", [(-10, 21.636332), (10, math.nan), (10, 0), (10, None)])
def test_bending_compression(fb, fhe):
    with pytest.raises(ValueError, match="fb|Fhe"):
        compression(fb, fhe)
    # (25 - Fha/2)/(108.75 - Fha/2) + (10/Fha)^2
    assert compression()["unity_check"] == pytest.approx(1.04404, abs=1e-5)


def test_brace_wall():
    with pytest.raises(ValueError, match="wall"):
        joint(wall=12.7)


def test_hoop_wall():
    with pytest.raises(ValueError, match="wall"):
        hydro.hoop_buckling_uc(24, 12.7, 50, 29000, .4, 240)
    assert hydro.hoop_buckling_uc(24, .5, 50, 29000, .4, 240)["unity_check"] == pytest.approx(1.73342, abs=1e-5)


def test_lrfd_wall():
    with pytest.raises(ValueError, match="wall"):
        hydro.api_rp_2a_lrfd_1993_hoop_buckling_uc(
            outer_diameter_mm=24, wall_thickness_mm=12.7, unstiffened_length_mm=240,
            yield_strength_mpa=355, elastic_modulus_mpa=200000, hydrostatic_pressure_mpa=.4,
            pressure_load_factor=1.3)


def test_short_wave():
    assert hydro.design_head(.1, .05, 1, 150) == pytest.approx(.1 + .025 * math.exp(-.2*math.pi))
    for wave, depth in [(math.inf, 150), (1, math.nan)]:
        with pytest.raises(ValueError):
            hydro.design_head(.1, .05, wave, depth)


def member(**changes):
    inputs = dict(fa=18, fb=8, hydrostatic_pressure=0)
    inputs.update(changes)
    return member_checks(TubularSection(24, .5, 50, effective_length=600), MemberLoads(**inputs))


def test_missing_length():
    loads = MemberLoads(fa=18, fb=8, hydrostatic_pressure=0)
    missing = member_checks(TubularSection(24, .5, 50), loads)
    assert missing["governing"].status == "NOT_EVALUATED"
    assert missing["combined"].unity_check is None
    zero = member_checks(TubularSection(24, .5, 50, effective_length=0), loads)
    assert zero["combined"].unity_check == pytest.approx(18/30 + 8/34.8)
    assert member()["combined"].unity_check == pytest.approx(1.40262, abs=1e-5)


@pytest.mark.parametrize("key,value", [("is_tension", "false"), ("one_third_increase", "false"),
                                       ("hydrostatic_pressure", False), ("Cm", False), ("fa", True)])
def test_member_types(key, value):
    with pytest.raises(ValueError, match=key):
        member(**{key: value})


def test_boolean_section():
    with pytest.raises(ValueError, match="wall_thickness"):
        member_checks(TubularSection(24, True, 50, effective_length=600), MemberLoads())


def test_tension_allowable():
    check = member(is_tension=True)["combined"]
    assert check.allowable_stress == 30
    assert check.details["axial_ratio"] == .6
    assert check.unity_check == pytest.approx(.6 + 8/34.8)


def test_outputs(tmp_path):
    path = tmp_path / "both.csv"
    path.write_text("prior evidence")
    outputs = {"members_csv": "both.csv", "joints_csv": "sub/../both.csv", "summary_json": "summary.json"}
    with pytest.raises(ValueError, match="distinct"):
        JacketChecksWorkflow().router({"_config_dir_path": tmp_path, "jacket_checks": {"output": outputs}})
    assert path.read_text() == "prior evidence"
    assert not (tmp_path / "summary.json").exists()


@pytest.mark.parametrize("alias", ["hard_link", "case"])
def test_output_aliases(tmp_path, alias):
    # Review round 2, point 4: members.csv and a hard link joints.csv are one file.
    members = tmp_path / "members.csv"
    members.write_text("prior evidence")
    if alias == "hard_link":
        (tmp_path / "joints.csv").hardlink_to(members)
        outputs = {"members_csv": "members.csv", "joints_csv": "joints.csv"}
    else:
        outputs = {"members_csv": "members.csv", "joints_csv": "MEMBERS.csv"}
    with pytest.raises(ValueError, match="distinct"):
        JacketChecksWorkflow().router({"_config_dir_path": tmp_path, "jacket_checks": {"output": outputs}})
    assert members.read_text() == "prior evidence"
