"""API RP 2A-WSD (21st edition, Supplement 3, October 2007) Sec. 4.3 joint strength.

Expected values are hand calculations from Eq. 4.3-1 to 4.3-5 and Tables 4.3-1
and 4.3-2, written out in each test. Units: kips, inches, ksi.
"""

import math

import pytest

from digitalmodel.structural.jacket_topside.joint_checks import (
    ChordLoads,
    JointGeometry,
    JointLoads,
    JointType,
    classify_joint,
    joint_strength_uc,
    punching_shear_uc,
)
from digitalmodel.structural.jacket_topside.workflow import JacketChecksWorkflow

NO_CHORD_LOAD = ChordLoads(axial_load=0.0, ipb_moment=0.0, opb_moment=0.0)


def joint(kind="T/Y", D=40.0, T=1.0, d=20.0, t=0.75, theta=90.0, **kwargs):
    n = 1 if kind == "T/Y" else 2
    if kind == "K":
        kwargs.setdefault("gap", 4.0)
    return JointGeometry(
        D, T, [theta] * n, [d] * n, [t] * n, braces_on_same_side=kind == "K", **kwargs
    )


def typed(kind):
    """The load fractions of a brace that is wholly of one type."""
    return {"classification": {kind: 1.0}}


def capacity(geometry, *, axial=1.0, chord_fy=50.0, chord_loads=NO_CHORD_LOAD, **kwargs):
    return joint_strength_uc(geometry, JointLoads(axial_load=axial), chord_fy, chord_loads, **kwargs)


@pytest.mark.parametrize(
    "kind, D, d, t, expected",
    [
        # The five joints of issue #5140, T = 1 in, Fy = 50 ksi: Pa = Qu x 31.25 kips.
        # T/Y Qu = 2.8 + min(20 + 0.8 gamma, 36) x 0.5^1.6; X Qu = 2.8 + (12 + 0.1 gamma) x 0.5.
        ("T/Y", 24.0, 12.0, 0.5, 392.64),  # 2.8 + 29.6 x 0.329877 = 12.5644
        ("T/Y", 40.0, 20.0, 0.75, 458.61),  # 2.8 + 36 x 0.329877 = 14.6756
        ("X", 40.0, 20.0, 0.75, 306.25),  # 2.8 + 14 x 0.5 = 9.8
        ("X", 60.0, 30.0, 1.0, 321.88),  # 2.8 + 15 x 0.5 = 10.3
        # K, gap 4 in: Qg = 1 + 0.2 (1 - 0.28)^3 = 1.0746496;
        # Qu = 40 x 0.5^1.2 x Qg = 40 x 0.435275 x 1.0746496 = 18.7107.
        ("K", 40.0, 20.0, 0.75, 584.71),
    ],
)
def test_axial_compression_capacity(kind, D, d, t, expected):
    result = capacity(joint(kind, D=D, d=d, t=t), **typed(kind))
    assert result.allowable_axial == pytest.approx(expected, rel=1e-4)
    assert result.joint_type.value == kind


def test_ty_capacity_at_the_36_beta_limit_does_not_grow_with_gamma():
    # 20 + 0.8 gamma = 36 at gamma = 20, so gamma = 30 gives the same Qu. The
    # issue table lists 541 kips for this joint, which omits the "but <=" term.
    assert capacity(joint(D=60.0, d=30.0)).allowable_axial == pytest.approx(458.61, rel=1e-4)


@pytest.mark.parametrize(
    "geometry, qu",
    [
        (joint(), 15.0),  # 30 beta
        (joint("X"), 11.5),  # 23 beta
        (joint("X", d=40.0, brace_eccentricity=0.0), 32.7),  # 20.7 + 0.1 (340 - 220)
        (joint("X", d=40.0, brace_eccentricity=10.0), 23.0),  # e/D = 0.25: 23 beta
        (joint("X", d=40.0), 23.0),  # eccentricity not given: the lower of the two
    ],
)
def test_axial_tension_qu(geometry, qu):
    kind = "T/Y" if geometry.num_braces == 1 else "X"
    assert capacity(geometry, axial=-1.0, **typed(kind)).allowable_axial == pytest.approx(qu * 31.25)


def test_x_joint_q_beta_above_0_6():
    # beta = 0.8: Qbeta = 0.3 / (0.8 (1 - 0.6664)) = 1.124101; Qu = 14 x 1.124101 = 15.7374.
    assert capacity(joint("X", d=32.0), **typed("X")).allowable_axial == pytest.approx(491.79, rel=1e-4)


def test_moment_capacity_and_interaction_ratio():
    # beta 0.5, gamma 20, d 20 in: Ma = Qu x 31.25 x 20 = 625 Qu kip-in.
    # In-plane Qu = 19 x 0.435275 = 8.27023; out-of-plane 2.5 + 8.5 x 0.164938 = 3.90198.
    loads = JointLoads(axial_load=100.0, ipb_moment=1000.0, opb_moment=500.0)
    result = joint_strength_uc(joint(), loads, 50.0, NO_CHORD_LOAD)
    assert result.allowable_ipb_moment == pytest.approx(5168.9, rel=1e-4)
    assert result.allowable_opb_moment == pytest.approx(2438.7, rel=1e-4)
    # IR = 100/458.61 + (1000/5168.9)^2 + 500/2438.7 = 0.21805 + 0.03743 + 0.20503
    assert result.unity_check == pytest.approx(0.46051, rel=1e-4)
    reversed_loads = JointLoads(axial_load=100.0, ipb_moment=-1000.0, opb_moment=-500.0)
    assert joint_strength_uc(
        joint(), reversed_loads, 50.0, NO_CHORD_LOAD
    ).unity_check == pytest.approx(result.unity_check)


def test_brace_angle_raises_capacity_by_one_over_sine():
    assert capacity(joint(theta=30.0)).allowable_axial == pytest.approx(2 * 458.61, rel=1e-4)


@pytest.mark.parametrize("kind, c1, c2, c3", [("T/Y", 0.3, 0.0, 0.8), ("K", 0.2, 0.2, 0.3), ("X", 0.2, 0.0, 0.5)])
def test_chord_load_factor(kind, c1, c2, c3):
    # Py = 50 x pi/4 x (40^2 - 38^2) = 6126.106 kips; Mp = 50 x (40^3 - 38^3)/6 = 76066.67 kip-in.
    axial = -0.25 * 6126.106  # chord compression: FS Pc/Py = -0.4
    moment = 0.1875 * 76066.67  # FS M/Mp = 0.3, in-plane
    result = capacity(joint(kind), chord_loads=ChordLoads(axial, moment, 0.0), **typed(kind))
    expected = 1 - 0.4 * c1 - 0.3 * c2 - c3 * 0.25  # A^2 = 0.16 + 0.09
    assert result.details["Qf_axial"][kind] == pytest.approx(expected, rel=1e-6)
    assert result.details["Qf_moment"] == pytest.approx(1 - 0.08 - 0.1, rel=1e-6)


def test_x_joint_chord_coefficients_at_beta_1():
    # Table 4.3-2 at beta = 1.0: C1 = -0.2, C2 = 0, C3 = 0.2; A^2 = 0.16.
    result = capacity(
        joint("X", d=40.0), chord_loads=ChordLoads(-0.25 * 6126.106, 0.0, 0.0), **typed("X")
    )
    assert result.details["Qf_axial"]["X"] == pytest.approx(1 + 0.08 - 0.032, rel=1e-6)


def test_overloaded_chord_fails_a_loaded_joint():
    result = capacity(joint(), chord_loads=ChordLoads(-6126.0, 0.0, 0.0))
    assert result.allowable_axial == 0.0
    assert result.unity_check == math.inf
    assert result.passes is False


def test_one_third_increase_uses_fs_1_20():
    result = capacity(joint(), one_third_increase=True)
    assert result.details["safety_factor"] == 1.20
    assert result.allowable_axial == pytest.approx(458.61 * 4 / 3, rel=1e-4)


def test_tensile_strength_limits_fyc():
    result = capacity(joint(), chord_fu=55.0)  # 0.8 x 55 = 44 ksi < 50
    assert result.details["Fyc"] == pytest.approx(44.0)


def test_thickened_can_reduction():
    # Eq. 4.3-4: r = 50 / (2.5 x 40) = 0.5; factor = 0.5 + 0.5 x 0.5^2 = 0.625.
    result = capacity(joint(), nominal_chord_wt=0.5, can_length=50.0)
    assert result.allowable_axial == pytest.approx(0.625 * 458.61, rel=1e-4)
    # beta = 1: r = (4 - 3) x 30 / (1.5 x 40) = 0.5.
    assert capacity(
        joint("X", d=40.0), nominal_chord_wt=0.5, can_length=30.0
    ).details["can_factor"] == pytest.approx(0.625)


def test_weighted_average_for_mixed_classification():
    mixed = capacity(joint("K"), classification={"K": 0.6, "T/Y": 0.4})
    assert mixed.allowable_axial == pytest.approx(0.6 * 584.71 + 0.4 * 458.61, rel=1e-4)
    with pytest.raises(ValueError, match="add up to 1.0"):
        capacity(joint("K"), classification={"K": 0.6})


def two_brace_case(**kwargs):
    """Issue #5202: chord 1200 x 40 mm, braces 600 x 20 mm at 45 deg, Fy 345 MPa."""
    return JointGeometry(
        1200 / 25.4, 40 / 25.4, [45.0, 45.0], [600 / 25.4] * 2, [20 / 25.4] * 2,
        **{"gap": 100 / 25.4, **kwargs},
    )


FY_345 = 345 / 6.894757  # ksi
MN = 1 / 224.8089  # per kip


def test_two_brace_joint_without_load_path_takes_the_lowest_capacity():
    # beta 0.5, gamma 15; Fyc T^2 / (1.6 sin 45) = 345 x 1600 / 1.131371 = 487,904 N.
    # K:   Qg = 1 + 0.2 (1 - 2.8/12)^3 = 1.090126; Qu = (16 + 18) x 0.435275 x Qg = 16.1332 -> 7.871 MN
    # T/Y: Qu = 2.8 + (20 + 12) x 0.329877 = 13.3561 -> 6.517 MN
    # X:   Qu = 2.8 + (12 + 1.5) x 0.5 = 9.55 -> 4.659 MN
    by_type = {"K": 7.871, "T/Y": 6.517, "X": 4.659}
    for kind, expected in by_type.items():
        stated = capacity(two_brace_case(), chord_fy=FY_345, **typed(kind))
        assert stated.allowable_axial * MN == pytest.approx(expected, rel=2e-4)
    result = capacity(two_brace_case(), chord_fy=FY_345)
    assert result.allowable_axial * MN == pytest.approx(4.659, rel=2e-4)
    assert result.joint_type is JointType.X
    assert result.details["classification_basis"] == "lowest capacity of K, T/Y, X"
    assert {k: v * MN for k, v in result.details["allowable_axial_by_type"].items()} == (
        pytest.approx(by_type, rel=2e-4)
    )
    assert any("load path not given" in item for item in result.details["assumptions"])


def test_default_is_the_lowest_type_in_tension_and_on_opposite_faces():
    # X tension at beta 1, coaxial: 20.7 + 0.1 (17 x 30 - 220) = 49.7; T/Y: 30. T/Y is lower.
    opposite = joint("X", D=60.0, d=60.0, t=1.0, brace_eccentricity=0.0)
    result = capacity(opposite, axial=-1.0)
    assert result.joint_type is JointType.T_Y
    assert result.allowable_axial == pytest.approx(30 * 31.25)
    assert result.details["classification_basis"] == "lowest capacity of T/Y, X"


def test_gap_interpolation_below_0_05():
    # g = 0 is midway: Qg(+0.05) = 1 + 0.2 x 0.86^3 = 1.1272112;
    # Qg(-0.05) = 0.13 + 0.65 x 0.75 x sqrt(20) = 2.3101663; mean 1.7186888.
    result = capacity(joint("K", gap=0.0), brace_fy=50.0)
    assert result.details["Qg"] == pytest.approx(1.7186888)
    with pytest.raises(ValueError, match="brace_fy"):
        capacity(joint("K", gap=0.0))


@pytest.mark.parametrize(
    "geometry, kwargs, message",
    [
        (joint(d=7.0), {}, "beta"),
        (joint(T=2.5), {}, "gamma"),
        (joint(T=0.39), {}, "gamma"),
        (joint(theta=29.0), {}, "theta"),
        (joint(), {"chord_fy": 73.0}, "chord_fy"),
        (joint(), {"chord_fy": float("nan")}, "chord_fy"),
        (joint("K", gap=None), {}, "gap is required"),
        (joint("K", gap=-4.0), {}, "Sec. 4.4"),
        (joint(), {"axial": float("nan")}, "axial_load"),
        (joint(), {"chord_loads": None}, "chord_loads is required"),
        (joint(), {"nominal_chord_wt": 0.5}, "can_length"),
        (joint(), {"nominal_chord_wt": 1.5, "can_length": 50.0}, "must not exceed"),
    ],
)
def test_unusable_input_is_refused(geometry, kwargs, message):
    with pytest.raises(ValueError, match=message):
        capacity(geometry, **kwargs)


def test_more_than_two_braces_need_load_fractions():
    geometry = JointGeometry(40.0, 1.0, [45.0, 90.0, 45.0], [20.0] * 3, [0.75] * 3, gap=4.0)
    with pytest.raises(ValueError, match="classified"):
        classify_joint(geometry)
    assert capacity(geometry, classification={JointType.K: 1.0}).joint_type is JointType.K


def test_zero_load_and_bad_brace_index():
    result = capacity(joint(), axial=0.0)
    assert result.unity_check == 0.0
    assert result.passes is True
    with pytest.raises(IndexError):
        capacity(joint(), brace_index=5)


def test_punching_shear_uc_is_withdrawn():
    with pytest.raises(NotImplementedError, match="joint_strength_uc"):
        punching_shear_uc(joint(), JointLoads(), 50.0)


def _workflow_item(**changes):
    item = {
        "id": "J1",
        "geometry": dict(chord_od=40.0, chord_wt=1.0, brace_angles=[90.0], brace_ods=[20.0], brace_wts=[0.75]),
        "loads": {"axial_load": 500.0},
        "chord_loads": {"axial_load": 0.0, "ipb_moment": 0.0, "opb_moment": 0.0},
        "chord_fy": 50.0,
    }
    item.update(changes)
    return {"jacket_checks": {"joints": [{k: v for k, v in item.items() if v is not None}]}}


def test_workflow_passes_options_and_requires_chord_loads():
    result = JacketChecksWorkflow().router(_workflow_item())["jacket_checks"]
    assert result["overall_status"] == "FAIL"  # 500 / 458.61; the withdrawn check gave 869 kips
    result = JacketChecksWorkflow().router(_workflow_item(one_third_increase=True))["jacket_checks"]
    assert result["overall_status"] == "PASS"
    with pytest.raises(ValueError, match="chord_loads is required"):
        JacketChecksWorkflow().router(_workflow_item(chord_loads=None))
    with pytest.raises(ValueError, match="chord_utilization was replaced"):
        JacketChecksWorkflow().router(_workflow_item(chord_utilization=0.5))
