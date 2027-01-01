"""Pile axial load-transfer curves, t-z and Q-z (#7316, slice 2).

Ordinates: API RP 2GEO (2011) Sec. 8.4; the same values are in API RP 2A-WSD
21st edition, Sec. 6.7.2 (t-z, Figure 6.7.2-1) and Sec. 6.7.3 (Q-z,
Figure 6.7.3-1). Clay t-z: z/D 0.0016, 0.0031, 0.0057, 0.0080, 0.0100, 0.0200
at t/tmax 0.30, 0.50, 0.75, 0.90, 1.00, then the residual 0.70 to 0.90. Sand
t-z: t = tmax at z = 0.1 in (2.54 mm), the older linear RP 2A-WSD 21st ed.
curve, not the nonlinear RP 2GEO (2011) sand curve. Q-z: z/D 0.002, 0.013, 0.042, 0.073,
0.100 at Q/Qp 0.25, 0.50, 0.75, 0.90, 1.00.
"""
import math
from pathlib import Path

import pytest

from digitalmodel.geotechnical.pile_axial_cases import evaluate_case, expand_cases
from digitalmodel.geotechnical.pile_load_transfer import (
    QZ_ORDINATES,
    SAND_TZ_PEAK_DISPLACEMENT_M,
    TZ_CLAY_ORDINATES,
    case_load_transfer,
    mobilised,
    qz_curve,
    tz_curve,
)

CLAY = {"name": "nc-clay", "status": "synthetic", "basis": "generic example",
        "type": "clay", "submerged_unit_weight_kn_m3": 7.0,
        "su_mudline_kpa": 5.0, "su_gradient_kpa_per_m": 1.5}
SAND = {"name": "dense-sand", "status": "synthetic", "basis": "generic example",
        "type": "sand", "submerged_unit_weight_kn_m3": 10.0, "relative_density": "dense"}


def test_ordinates_match_api_rp_2geo_sec_8_4():
    assert TZ_CLAY_ORDINATES == ((0.0, 0.0), (0.0016, 0.30), (0.0031, 0.50),
                                 (0.0057, 0.75), (0.0080, 0.90), (0.0100, 1.00))
    assert QZ_ORDINATES == ((0.0, 0.0), (0.002, 0.25), (0.013, 0.50),
                            (0.042, 0.75), (0.073, 0.90), (0.100, 1.00))
    assert SAND_TZ_PEAK_DISPLACEMENT_M == pytest.approx(0.0254 * 0.1)


def test_clay_tz_worked_example():
    # D = 2.0 m, tmax = 50 kPa, residual 0.80: z = 0.0057 * 2 = 0.0114 m at 37.5 kPa;
    # peak 50 kPa at 0.0200 m; residual 40 kPa from z = 0.0400 m.
    curve = tz_curve("clay", diameter_m=2.0, t_max_kpa=50.0, residual_ratio=0.80)
    assert curve[3] == pytest.approx((0.0114, 37.5))
    assert curve[5] == pytest.approx((0.0200, 50.0))
    assert curve[-1] == pytest.approx((0.0400, 40.0))
    assert mobilised(curve, 0.0300) == pytest.approx(45.0)
    assert mobilised(curve, 1.0) == pytest.approx(40.0)


def test_clay_residual_has_no_default_and_is_bounded():
    with pytest.raises(ValueError, match="residual_ratio"):
        tz_curve("clay", diameter_m=1.0, t_max_kpa=10.0)
    with pytest.raises(ValueError, match=r"residual_ratio must be in \[0.7, 0.9\]"):
        tz_curve("clay", diameter_m=1.0, t_max_kpa=10.0, residual_ratio=1.0)


def test_sand_tz_reaches_peak_at_2_54_mm_whatever_the_diameter():
    for diameter in (0.5, 3.0):
        curve = tz_curve("sand", diameter_m=diameter, t_max_kpa=80.0)
        # pytest.approx compares flat sequences only, so each point is checked in turn.
        assert len(curve) == 2
        assert curve[0] == pytest.approx((0.0, 0.0))
        assert curve[1] == pytest.approx((0.00254, 80.0))
        assert mobilised(curve, 0.00127) == pytest.approx(40.0)
        assert mobilised(curve, 0.1) == pytest.approx(80.0)


def test_qz_worked_example():
    # D = 2.0 m, Qp = 1000 kN: Q = 500 kN at z = 0.013 * 2 = 0.026 m; full at 0.200 m.
    curve = qz_curve(diameter_m=2.0, q_max=1000.0)
    assert curve[2] == pytest.approx((0.026, 500.0))
    assert curve[-1] == pytest.approx((0.200, 1000.0))
    assert mobilised(curve, 0.055) == pytest.approx(625.0)


@pytest.mark.parametrize("bad", [0.0, -1.0, math.nan, math.inf, True, "2"])
def test_invalid_inputs_are_refused(bad):
    # validate raises TypeError for a wrong type (True, "2") and ValueError for a value.
    with pytest.raises((TypeError, ValueError)):
        tz_curve("sand", diameter_m=bad, t_max_kpa=10.0)
    with pytest.raises((TypeError, ValueError)):
        qz_curve(diameter_m=bad, q_max=1.0)
    if bad != 0.0:  # q_max = 0 is a zero curve (Su = 0 at the tip, #7350 read point 2)
        with pytest.raises((TypeError, ValueError)):
            qz_curve(diameter_m=1.0, q_max=bad)
    with pytest.raises(ValueError):
        mobilised([(0.0, 0.0), (0.01, 1.0)], bad if bad != 0.0 else -1.0)


def test_unknown_soil_is_refused():
    with pytest.raises(ValueError, match="clay.*sand"):
        tz_curve("silt", diameter_m=1.0, t_max_kpa=10.0)


@pytest.mark.parametrize("profile", [CLAY, SAND])
def test_case_curves_add_up_to_the_static_capacity(profile):
    (case,) = expand_cases(water_depths_m=[100.0], diameters_m=[1.5], penetrations_m=[20.0],
                           soil_profiles=[profile], tip_condition="plugged")
    result = case_load_transfer(case, residual_ratio=0.9)
    static = evaluate_case(case)
    perimeter = math.pi * 1.5
    friction = math.fsum(s["t_max_kpa"] * perimeter * s["thickness_m"] for s in result["slices"])
    assert friction == pytest.approx(static["skin_friction_kn"], rel=1e-12)
    assert result["tip"]["q_max_kn"] == pytest.approx(static["end_bearing_kn"], rel=1e-12)
    assert result["tip"]["qz_kn"][-1] == pytest.approx((0.15, static["end_bearing_kn"]))
    assert len(result["slices"]) == 20
    first = result["slices"][0]
    assert first["depth_mid_m"] == pytest.approx(0.5)
    assert first["tz_kpa"][-1][1] == pytest.approx(
        first["t_max_kpa"] * (0.9 if profile is CLAY else 1.0))
    assert "8.4" in result["method"]


def test_changelog_states_the_nested_approx_cause_for_each_pytest():
    # The repository pins pytest>=7.4.3,<9.0.0 (uv.lock: 8.4.2). There a nested list in
    # pytest.approx is compared exactly; only pytest 9 raises TypeError. Fragments move
    # into CHANGELOG.md at release, so both places are searched.
    root = Path(__file__).resolve().parents[2]
    texts = [p.read_text(encoding="utf-8") for p in sorted((root / "changelog.d").glob("*.md"))]
    texts.append((root / "CHANGELOG.md").read_text(encoding="utf-8"))
    entries = [" ".join(e.split()) for t in texts for e in t.split("\n- ")
               if "(#7316)" in e and "sand t-z test" in e]
    assert entries, "the #7316 sand t-z changelog entry is missing"
    for entry in entries:
        assert "never asserted" not in entry
        if "TypeError" in entry:
            assert "pytest 8 compared the tuples exactly" in entry
            assert "pytest 9 raises TypeError" in entry


# --- #7350 after-merge read (fix-forward) ---------------------------------------
import datetime  # noqa: E402

import numpy as np  # noqa: E402

UNPLUGGED_SAND = dict(water_depths_m=[100.0], diameters_m=[1.5], penetrations_m=[20.0],
                      soil_profiles=[SAND], wall_thickness_ratio=0.02)


def _spring_total(result, z):
    shaft = math.fsum(mobilised(s["tz_kpa"], z) * s["perimeter_m"] * s["thickness_m"]
                      for s in result["slices"])
    return shaft + mobilised(result["tip"]["qz_kn"], z)


def test_unplugged_tip_spring_carries_the_annulus_bearing_only():
    # Point 1. Dense sand, D 1.5 m, L 20 m, t/D 0.02: Di/D = 0.96, Qf = 4335.398 kN,
    # plugged q Ap = 14137.167 kN. Annulus = 14137.167 * (1 - 0.96^2) = 1108.354 kN;
    # internal friction = 4335.398 * 0.96 = 4161.982 kN; their sum 5270.336 kN is the
    # unplugged end_bearing_kn of evaluate_case.
    (case,) = expand_cases(**UNPLUGGED_SAND)
    static = evaluate_case(case)
    assert static["tip_basis"] == "unplugged"
    result = case_load_transfer(case)
    tip = result["tip"]
    assert tip["q_max_kn"] == pytest.approx(1108.354, abs=1e-3)
    assert tip["internal_friction_kn"] == pytest.approx(4161.982, abs=1e-3)
    assert tip["inner_diameter_m"] == pytest.approx(1.44, rel=1e-12)
    assert tip["qz_kn"][-1] == pytest.approx((0.15, 1108.354), abs=1e-3)
    for s in result["slices"]:
        assert s["perimeter_m"] == pytest.approx(math.pi * (1.5 + 1.44), rel=1e-12)
    # The springs still add up to the static capacity (9605.734 kN).
    peak = math.fsum(s["t_max_kpa"] * s["perimeter_m"] * s["thickness_m"]
                     for s in result["slices"]) + tip["q_max_kn"]
    assert peak == pytest.approx(static["total_capacity_kn"], rel=1e-12)
    assert static["total_capacity_kn"] == pytest.approx(9605.734, abs=1e-3)
    # At z = 2.54 mm the inner wall is fully mobilised (4161.982 kN) and the tip at
    # z/D = 0.0016933: Q/Qp = 0.25 * 0.0016933 / 0.002 = 0.211667, 234.602 kN. Tip
    # spring plus internal friction: 4396.58 kN (main: 0.211667 * 5270.336 = 1115.56 kN).
    tip_side = tip["internal_friction_kn"] + mobilised(tip["qz_kn"], 0.00254)
    assert tip_side == pytest.approx(4396.58, abs=0.01)
    # z = 10 mm: z/D 0.006667, Q/Qp = 0.25 + 0.25 * 0.004667 / 0.011 = 0.356061,
    # 394.64 kN + 4161.982 = 4556.62 kN.
    assert tip["internal_friction_kn"] + mobilised(tip["qz_kn"], 0.010) == pytest.approx(
        4556.62, abs=0.01)
    # Total resistance of a rigid pile at 2.54 mm: Qf + 4396.58 = 8731.98 kN.
    assert _spring_total(result, 0.00254) == pytest.approx(8731.98, abs=0.01)


@pytest.mark.parametrize("kwargs", [dict(tip_condition="plugged"), dict(tip_condition="closed"),
                                    dict(wall_thickness_ratio=0.4)])
def test_plugged_and_closed_tips_keep_the_outer_perimeter(kwargs):
    # t/D = 0.4: Di/D = 0.2, unplugged = 14137.2 * 0.96 + 4335.4 * 0.2 = 14438.8 kN
    # > q Ap = 14137.2 kN, so the pile plugs.
    (case,) = expand_cases(water_depths_m=[100.0], diameters_m=[1.5], penetrations_m=[20.0],
                           soil_profiles=[SAND], **kwargs)
    static = evaluate_case(case)
    assert static["tip_basis"].startswith(("plugged", "closed"))
    result = case_load_transfer(case)
    assert "internal_friction_kn" not in result["tip"]
    assert result["tip"]["q_max_kn"] == pytest.approx(static["end_bearing_kn"], rel=1e-12)
    for s in result["slices"]:
        assert s["perimeter_m"] == pytest.approx(math.pi * 1.5, rel=1e-12)


def test_open_lower_bound_is_refused():
    (case,) = expand_cases(water_depths_m=[100.0], diameters_m=[1.5], penetrations_m=[20.0],
                           soil_profiles=[SAND], tip_condition="open_lower_bound")
    with pytest.raises(ValueError, match="lower bound"):
        case_load_transfer(case)


ZERO_SU_LAYERED = {"name": "lay", "status": "s", "basis": "g", "type": "layered", "layers": [
    {"type": "clay", "thickness_m": 2, "submerged_unit_weight_kn_m3": 6,
     "su_top_kpa": 0, "su_gradient_kpa_per_m": 0},
    {"type": "sand", "thickness_m": 30, "submerged_unit_weight_kn_m3": 10,
     "relative_density": "dense"}]}
ZERO_SU_UNIFORM = {**CLAY, "name": "zero", "su_mudline_kpa": 0.0, "su_gradient_kpa_per_m": 0.0}


def test_zero_su_clay_slice_gives_a_zero_curve():
    # Point 2: evaluate_case accepts Su = 0 and gives 17551.6 kN for this profile.
    (case,) = expand_cases(water_depths_m=[100], diameters_m=[1.5], penetrations_m=[20],
                           soil_profiles=[ZERO_SU_LAYERED], tip_condition="plugged")
    static = evaluate_case(case)
    assert static["total_capacity_kn"] == pytest.approx(17551.6, abs=0.05)
    result = case_load_transfer(case, 0.8)
    clay = [s for s in result["slices"] if s["depth_mid_m"] < 2.0]
    assert len(clay) == 10  # at least ten slices per clay stratum (#8554)
    for s in clay:
        assert s["t_max_kpa"] == 0.0
        assert all(t == 0.0 for _, t in s["tz_kpa"])
    peak = math.fsum(s["t_max_kpa"] * s["perimeter_m"] * s["thickness_m"]
                     for s in result["slices"]) + result["tip"]["q_max_kn"]
    assert peak == pytest.approx(static["total_capacity_kn"], rel=1e-12)


def test_uniform_zero_su_case_gives_zero_curves():
    (case,) = expand_cases(water_depths_m=[100], diameters_m=[1.5], penetrations_m=[20],
                           soil_profiles=[ZERO_SU_UNIFORM], tip_condition="plugged")
    assert evaluate_case(case)["total_capacity_kn"] == 0.0
    result = case_load_transfer(case, 0.8)
    assert result["tip"]["q_max_kn"] == 0.0
    assert all(q == 0.0 for _, q in result["tip"]["qz_kn"])
    assert all(t == 0.0 for s in result["slices"] for _, t in s["tz_kpa"])


def test_zero_t_max_is_accepted():
    assert tz_curve("sand", 1.0, 0.0) == [(0.0, 0.0), (0.00254, 0.0)]
    assert tz_curve("clay", 1.0, 0, 0.8)[-1] == pytest.approx((0.02, 0.0))
    assert qz_curve(1.0, np.int64(0))[-1] == pytest.approx((0.1, 0.0))


CPT = {"name": "cpt", "status": "s", "basis": "g", "type": "cpt", "depth_m": [0, 10, 25],
       "qc_kpa": [5000, 15000, 20000], "submerged_unit_weight_kn_m3": 10}


def test_cpt_case_is_refused_with_a_clear_message():
    # Point 3: evaluate_case gives 25798.513 kN on main (Unified CPT method); load transfer crashed with a TypeError.
    (case,) = expand_cases(water_depths_m=[100], diameters_m=[1.5], penetrations_m=[20],
                           soil_profiles=[CPT], tip_condition="closed")
    assert evaluate_case(case)["total_capacity_kn"] == pytest.approx(25798.513, abs=0.05)
    with pytest.raises(ValueError, match="CPT") as exc:
        case_load_transfer(case)
    assert "RP 2GEO" not in str(exc.value)


def test_tension_case_is_refused_with_a_clear_message():
    (case,) = expand_cases(water_depths_m=[100], diameters_m=[1.5], penetrations_m=[20],
                           soil_profiles=[SAND], load_direction="tension")
    with pytest.raises(ValueError, match="tension"):
        case_load_transfer(case)


BAD_SCALARS = [True, np.bool_(True), math.nan, None, "0.8", "abc", 0.8 + 0j,
               np.timedelta64(1), datetime.timedelta(1), datetime.datetime(2026, 1, 1),
               np.ma.masked, math.inf]


@pytest.mark.parametrize("bad", BAD_SCALARS)
def test_case_load_transfer_refuses_invalid_case_and_catalogue(bad):
    (case,) = expand_cases(water_depths_m=[100], diameters_m=[1.5], penetrations_m=[20],
                           soil_profiles=[CLAY], tip_condition="closed")
    with pytest.raises(ValueError, match="catalogue_directory"):
        case_load_transfer(case, 0.8, catalogue_directory=bad)
    with pytest.raises(ValueError, match="case"):
        case_load_transfer(bad, 0.8)


@pytest.mark.parametrize("bad", BAD_SCALARS)
def test_tz_and_qz_refuse_unusual_scalars(bad):
    for call in (lambda: tz_curve("sand", bad, 10.0), lambda: tz_curve("sand", 1.0, bad),
                 lambda: qz_curve(bad, 1.0)):
        with pytest.raises((TypeError, ValueError)):
            call()
    if bad is not None:  # None means "not given" for residual_ratio
        with pytest.raises((TypeError, ValueError)):
            tz_curve("clay", 1.0, 10.0, bad)
        with pytest.raises((TypeError, ValueError)):
            tz_curve("sand", 1.0, 10.0, bad)
        with pytest.raises((TypeError, ValueError)):
            qz_curve(1.0, bad)


@pytest.mark.parametrize("bad", [True, np.bool_(True), math.nan, "0.8", 0.8 + 0j,
                                 np.timedelta64(1), datetime.timedelta(1), 0.5, 1.0])
def test_case_load_transfer_refuses_a_bad_residual_ratio_for_sand_too(bad):
    (case,) = expand_cases(water_depths_m=[100.0], diameters_m=[1.5], penetrations_m=[20.0],
                           soil_profiles=[SAND], tip_condition="plugged")
    with pytest.raises((TypeError, ValueError)):
        case_load_transfer(case, bad)


@pytest.mark.parametrize("bad", [None, "", "Clay", 1, b"clay"])
def test_soil_type_must_be_clay_or_sand_text(bad):
    with pytest.raises(ValueError, match="soil_type"):
        tz_curve(bad, 1.0, 10.0, 0.8)


def test_numpy_scalars_are_accepted():
    curve = tz_curve("clay", np.int64(2), np.float32(50.0), np.float64(0.8))
    assert curve[-1] == pytest.approx((0.04, 40.0))
    assert qz_curve(np.int32(2), np.int64(1000))[2] == pytest.approx((0.026, 500.0))
    (case,) = expand_cases(water_depths_m=[100.0], diameters_m=[1.5], penetrations_m=[20.0],
                           soil_profiles=[CLAY], tip_condition="plugged")
    a = case_load_transfer(case, np.float64(0.8))
    b = case_load_transfer(case, 0.8)
    assert a["slices"][0]["tz_kpa"] == b["slices"][0]["tz_kpa"]
