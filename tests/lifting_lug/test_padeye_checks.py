"""Hand-worked checks of the built-up padeye and API 17D (2021) Annex G padeye functions."""
import datetime
import math

import numpy as np
import pytest

from digitalmodel.lifting_lug import padeye_checks as P

LAYERS = [P.PlateLayer(140.0, 30.0, 1), P.PlateLayer(123.0, 22.5, 2)]


def test_hole_radii_and_cheek_thickness():
    assert P.pin_hole_diameter(70.0) == pytest.approx(73.5)  # 5 % governs
    assert P.pin_hole_diameter(20.0) == pytest.approx(23.0)  # 3 mm governs
    assert P.padeye_radii_from_pin(40.0) == pytest.approx((80.0, 70.0, 60.0))
    assert P.effective_cheek_thickness(25.0, 30.0) == pytest.approx(22.5)
    assert P.effective_cheek_thickness(20.0, 30.0) == pytest.approx(20.0)


def test_bearing_pullout_and_net_tension():
    # sum t = 30 + 2 * 22.5 = 75 mm; P = 1 MN on a 70 mm pin
    assert P.padeye_bearing_stress(1.0e6, 70.0, LAYERS) == pytest.approx(1.0e6 / (70 * 75))
    # 2 * [(140 - 40) 30 + 2 (123 - 40) 22.5] = 13470 mm2 with an 80 mm hole
    assert P.padeye_pullout_shear_area(80.0, LAYERS) == pytest.approx(13470.0)
    # (280 - 80) 30 + 2 (246 - 80) 22.5 = 13470 mm2
    assert P.padeye_net_tension_area(80.0, LAYERS) == pytest.approx(13470.0)
    assert P.padeye_net_tension_area(100.0, LAYERS) == pytest.approx(180 * 30 + 2 * 146 * 22.5)


def test_cheek_weld_gap_and_clearance():
    assert P.cheek_plate_load(1000.0, 22.5, LAYERS) == pytest.approx(300.0)
    assert P.ring_fillet_weld_throat_area(100.0, 10.0) == pytest.approx(2 * math.pi * 1000 / math.sqrt(2))
    assert P.shackle_jaw_side_gap(105.0, 75.0) == pytest.approx(15.0)
    assert P.sling_clearance(267.0, 100.0, 140.0, 80.0) == pytest.approx(67.0)


def test_built_up_section_tee():
    flange = P.Rectangle(100.0, 10.0, 5.0)
    web = P.Rectangle(10.0, 100.0, 60.0)
    s = P.built_up_section([flange, web])
    assert s.area == 2000.0
    assert s.centroid_y == pytest.approx(32.5)
    assert s.ixx_own == pytest.approx(100 * 1000 / 12 + 10 * 1e6 / 12)
    assert s.ixx_transfer == pytest.approx(2 * 1000 * 27.5**2)
    assert s.ixx == pytest.approx(s.ixx_own + s.ixx_transfer)
    assert s.iyy == pytest.approx(10 * 1e6 / 12 + 100 * 1000 / 12)


def test_base_moments_and_combined_stress():
    assert P.padeye_base_moments(10.0, 5.0, 2.0, 100.0, 20.0) == pytest.approx((200.0, -900.0))
    # opposite-sign normal stresses raise the von Mises stress: sqrt(100 + 100 + 100)
    assert P.combined_stress(10.0, -10.0, 0.0) == pytest.approx(math.sqrt(300.0))
    assert P.combined_stress(10.0, 10.0, 0.0) == pytest.approx(10.0)
    with pytest.raises(TypeError):
        P.combined_stress(10.0, -10.0, 0.0, abs_cross_term=True)  # unsafe option removed
    assert P.combined_stress(0.0, 0.0, 1.0) == pytest.approx(math.sqrt(3.0))


def test_api17d_design_load_and_shackle_rules():
    g = 9.80665
    assert P.api17d_padeye_design_load(2000.0, 1, 0.0, 2.0) == pytest.approx(5 * 2000 * 2.0 * g)
    c45 = math.cos(math.radians(45.0))
    assert P.api17d_padeye_design_load(2000.0, 4, 45.0, 2.0) == pytest.approx(3 * 2000 / (3 * c45) * 2.0 * g)
    assert P.dnv_shackle_wll(9000.0, 4, 45.0) == pytest.approx(9000.0 / (3 * c45))
    assert P.dnv_shackle_wll(9000.0, 2, 0.0) == pytest.approx(4500.0)
    assert P.dnv_shackle_wll(9000.0, 1, 0.0) == 9000.0
    with pytest.raises(ValueError):
        P.api17d_padeye_design_load(2000.0, 5, 0.0, 2.0)


@pytest.mark.parametrize("angle", [45.01, 60.0, 120.0, -1.0, float("nan")])
def test_sling_angle_outside_dnv_2_7_1_is_rejected(angle):
    # 120 degrees would otherwise give -78,453.2 N and -6,000 WLL units
    with pytest.raises(ValueError):
        P.api17d_padeye_design_load(2000.0, 4, angle, 2.0)
    with pytest.raises(ValueError):
        P.dnv_shackle_wll(9000.0, 4, angle)


@pytest.mark.parametrize("laf", [0.5, 0.999, 0.0, -1.0, float("nan"), float("inf"), np.float32(0.9)])
@pytest.mark.parametrize("lift_points", [1, 2, np.int32(4)])
def test_laf_below_one_cannot_undercut_the_3rg_5rg_rule(laf, lift_points):
    # The public rule (3Rg over n - 1 pad eyes, 5Rg for one) is the whole
    # design force; LAF 0.5, R = 10 t, n = 2 used to give 147,099.75 N < 3Rg.
    with pytest.raises(ValueError, match="laf must be finite and at least 1"):
        P.api17d_padeye_design_load(10_000.0, lift_points, 0.0, laf)


def test_laf_of_one_gives_the_public_rule_values():
    # Hand checks: 5 x 10,000 kg x 9.80665; 3Rg / (3 cos 30 deg); 3Rg / 1.
    assert P.api17d_padeye_design_load(10_000.0, 1, 0.0, 1.0) == pytest.approx(490_332.5, rel=1e-12)
    assert P.api17d_padeye_design_load(10_000.0, np.int32(4), 30.0, np.int64(1)) == pytest.approx(
        113_237.4, rel=1e-6)
    assert P.api17d_padeye_design_load(10_000.0, 2, 0.0, 1.0) == pytest.approx(294_199.5, rel=1e-12)


def test_three_leg_shackle_rule_is_not_invented():
    with pytest.raises(ValueError):
        P.dnv_shackle_wll(9000.0, 3, 0.0)


def test_api17d_geometry_limits():
    b = P.max_shackle_pin_diameter(30.0, 3.0, 0.5)
    assert b == pytest.approx(30.0 * 1.03 + 1.0)
    lo, hi = P.api17d_hole_limits(b)
    assert (lo, hi) == pytest.approx((1.03 * b, 1.06 * b))
    assert P.api17d_thickness_limits(40.0) == pytest.approx((30.0, 36.0))
    assert P.api17d_min_radius(hi) == pytest.approx(1.75 * hi)
    assert P.api17d_weld_height(30.0) == 15.0
    assert P.api17d_clearance(60000.0) == 25.4 and P.api17d_clearance(50000.0) == 12.7
    h = P.api17d_padeye_height(60.0, 15.0, 25.4)
    assert h == pytest.approx(70.4)
    tan30, cos30 = math.tan(math.radians(30)), math.cos(math.radians(30))
    assert P.api17d_padeye_length(60.0, h, 15.0) == pytest.approx(2 * (60 / cos30 + 55.4 * tan30))


def test_api17d_stresses_and_checks():
    # Fp = 100 kN, R = 60, DH = 35, t = 30: 3 Fp / (2 R t - DH t) = 300000 / 2550
    assert P.api17d_tearout_stress(1.0e5, 60.0, 35.0, 30.0) == pytest.approx(300000 / 2550)
    # vertical 100 kN design load, 100 kN static sling load: side force 5 kN normal to the eye
    w = P.api17d_weld_stresses(1.0e5, 0.0, 15.0, 200.0, 30.0, 70.0, static_sling_load_n=1.0e5)
    aw = 2 * 0.707 * 15 * 230
    assert w.throat_area == pytest.approx(aw)
    assert w.in_plane_shear_force == pytest.approx(0.0)
    assert w.out_of_plane_shear_force == pytest.approx(5000.0)
    assert w.tensile_force == pytest.approx(1.0e5)
    assert w.in_plane_moment == pytest.approx(0.0)
    assert w.out_of_plane_moment == pytest.approx(5000.0 * 70.0)
    # strong axis, unused here: I = 20,503,000 mm4, y = 115 mm
    assert w.in_plane_inertia == pytest.approx(20_503_000.0)
    assert w.in_plane_lever == pytest.approx(115.0)
    # weak axis carries the side force: I = 0.707 * 15 * 30^2 (600 + 30) / 6 = 1,002,172.5 mm4, y = 30 mm
    assert w.out_of_plane_inertia == pytest.approx(1_002_172.5)
    assert w.out_of_plane_lever == pytest.approx(30.0)
    assert w.out_of_plane_bending_stress == pytest.approx(350_000 * 30 / 1_002_172.5)  # 10.48 MPa
    assert w.out_of_plane_bending_stress == pytest.approx(10.4772, abs=1e-4)
    assert w.bending_stress == pytest.approx(w.out_of_plane_bending_stress)
    sd = w.bending_stress + 1.0e5 / aw
    assert w.max_shear_stress == pytest.approx(math.sqrt((sd / 2) ** 2 + (5000 / aw) ** 2))
    ok = P.api17d_checks(345.0, 100.0, w)
    assert all(ok.values())
    assert not P.api17d_checks(345.0, 300.0, w)["tearout"]  # 300 > 0.85 * 345 = 293.25


def test_side_force_uses_static_sling_load_and_both_axes():
    # 30 degree in-plane angle, design load 150 kN, static sling load 60 kN
    w = P.api17d_weld_stresses(1.5e5, 30.0, 15.0, 200.0, 30.0, 70.0, static_sling_load_n=6.0e4)
    f_in, f_out = 1.5e5 * 0.5, 0.05 * 6.0e4
    assert w.in_plane_shear_force == pytest.approx(f_in)
    assert w.out_of_plane_shear_force == pytest.approx(f_out)
    assert w.shear_stress == pytest.approx(math.hypot(f_in, f_out) / w.throat_area)
    assert w.bending_stress == pytest.approx(f_in * 70 * 115 / 20_503_000.0 + f_out * 70 * 30 / 1_002_172.5)


def test_zero_side_force_does_not_divide_by_zero():
    w = P.api17d_weld_stresses(1.0e5, 0.0, 15.0, 200.0, 30.0, 70.0,
                               static_sling_load_n=1.0e5, side_load_fraction=0.0)
    assert w.shear_stress == 0.0 and w.bending_stress == 0.0
    ok = P.api17d_checks(345.0, 100.0, w)
    assert ok["shear"] and ok["bending"]


def _weld(shear=0.0, tension=0.0, bending=0.0):
    sd = tension + bending
    return P.Api17dWeldStresses(1.0, 0.0, 0.0, shear, 0.0, tension, 0.0, 0.0, 0.0, 0.0, 1.0, 1.0,
                                0.0, 0.0, bending, sd, math.sqrt((sd / 2) ** 2 + shear ** 2))


# Annex G limits at Sy = 345 MPa: tear-out 0.85 Sy = 293.25, shear Sy / 2.5 = 138.0,
# tension Sy / 1.67 = 206.587, bending Sy / 1.52 = 226.974 MPa.
FY = 345.0
LIMITS = {"tearout": 293.25, "shear": 138.0, "tension": FY / 1.67, "bending": FY / 1.52}


def _case(check, stress):
    tear = stress if check == "tearout" else 100.0
    weld = _weld(**{check: stress}) if check in ("shear", "tension", "bending") else _weld()
    return tear, weld


@pytest.mark.parametrize("check", ["tearout", "shear", "tension", "bending"])
@pytest.mark.parametrize("reusable", [True, False])
def test_annex_g_limit_equality_passes_and_just_above_fails(check, reusable):
    # the code check has no equipment-type switch; the workbook policy may only be stricter
    limit = LIMITS[check]
    tear, weld = _case(check, limit)
    assert P.api17d_checks(FY, tear, weld)[check] is True
    tear, weld = _case(check, limit * (1 + 1e-6))
    assert P.api17d_checks(FY, tear, weld)[check] is False
    assert P.api17d_workbook_policy_checks(FY, tear, weld, reusable=reusable)[check] is False


def test_review_false_passes_now_fail():
    # shear 138.1 MPa, tear-out 300 MPa, permanent equipment: the old rule passed all five
    ok = P.api17d_checks(FY, 300.0, _weld(shear=138.1))
    assert not ok["tearout"] and not ok["shear"]
    pol = P.api17d_workbook_policy_checks(FY, 300.0, _weld(shear=138.1), reusable=False)
    assert not pol["tearout"] and not pol["shear"]
    # the old rule allowed (345 / sqrt(3)) / 1.44 = 138.3235 MPa shear
    assert (FY / math.sqrt(3)) / 1.44 == pytest.approx(138.3235, abs=1e-4)
    assert not P.api17d_checks(FY, 100.0, _weld(shear=138.3))["shear"]


def test_annex_g_limits_cannot_be_weakened():
    # review 3: the old keyword overrides let 345 MPa tear-out and 138.55 MPa shear pass
    for kw in ({"tearout_factor": 1.0}, {"shear_divisor": 2.49}, {"tension_sf": 1.0},
               {"bending_sf": 1.0}):
        with pytest.raises(TypeError):
            P.api17d_checks(FY, 300.0, _weld(shear=138.1), **kw)
    ok = P.api17d_checks(FY, 345.0, _weld(shear=FY / 2.49))
    assert not ok["tearout"] and not ok["shear"] and not ok["max_shear"]


@pytest.mark.parametrize("reusable", [True, False])
def test_max_shear_both_equipment_policies(reusable):
    # shear 100 MPa and direct stress SD chosen so tau_max = sqrt((SD/2)^2 + 100^2) = 138 MPa;
    # shear and tension each pass Annex G on their own
    sd = 2.0 * math.sqrt(138.0 ** 2 - 100.0 ** 2)
    below = P.api17d_checks(FY, 100.0, _weld(shear=100.0, tension=sd * (1 - 1e-9)))
    assert below["max_shear"] and below["shear"] and below["tension"]
    above = _weld(shear=100.0, tension=sd * (1 + 1e-6))
    assert P.api17d_checks(FY, 100.0, above)["max_shear"] is False
    assert P.api17d_workbook_policy_checks(FY, 100.0, above, reusable=reusable)["max_shear"] is False
    pol = P.api17d_workbook_policy_checks(FY, 100.0, _weld(shear=100.0, tension=sd * (1 - 1e-9)),
                                          reusable=reusable)
    # reusable: (0.85 * 345 / sqrt(3)) / 1.44 = 117.57 MPa < 138 fails; permanent: Annex G governs
    assert pol["max_shear"] is (not reusable)


def test_max_shear_limit_is_sy_over_2_5():
    # direct stress alone: tau_max = SD / 2; SD = 276 MPa gives 138 MPa exactly
    assert P.api17d_checks(FY, 100.0, _weld(tension=276.0))["max_shear"] is True
    assert P.api17d_checks(FY, 100.0, _weld(tension=276.1))["max_shear"] is False


def test_workbook_policy_reusable_is_stricter_only():
    # reusable: S = 0.85 Sy; tension limit 0.85 * 345 / 1.67 = 175.60 MPa
    t = 180.0
    assert P.api17d_checks(FY, 100.0, _weld(tension=t))["tension"]
    assert not P.api17d_workbook_policy_checks(FY, 100.0, _weld(tension=t), reusable=True)["tension"]
    assert P.api17d_workbook_policy_checks(FY, 100.0, _weld(tension=t), reusable=False)["tension"]
    # reusable tear-out limit 0.85 Sy equals the Annex G limit
    assert P.api17d_workbook_policy_checks(FY, 293.25, _weld(), reusable=True)["tearout"]
    # reusable max-shear limit 0.85 x 345 / (sqrt(3) x 1.44) = 117.57497669 MPa, inclusive:
    # 117.57 MPa passes and 117.58 MPa fails (#5743 review 4)
    assert P.api17d_workbook_policy_checks(FY, 100.0, _weld(shear=117.57), reusable=True)["max_shear"]
    assert not P.api17d_workbook_policy_checks(FY, 100.0, _weld(shear=117.58),
                                               reusable=True)["max_shear"]


def test_negative_tearout_fails():
    assert not P.api17d_checks(FY, -1.0, _weld())["tearout"]


def test_failing_tension_bending_and_max_shear_cases():
    fy = 345.0
    assert not P.api17d_checks(fy, 100.0, _weld(tension=fy / 1.60))["tension"]
    assert P.api17d_checks(fy, 100.0, _weld(tension=fy / 1.70))["tension"]
    assert not P.api17d_checks(fy, 100.0, _weld(bending=fy / 1.50))["bending"]
    # direct stress alone of 0.85 Sy gives tau_max = 0.425 Sy > 0.40 Sy
    assert not P.api17d_checks(fy, 100.0, _weld(tension=0.85 * fy))["max_shear"]


def test_out_of_plane_lever_from_load_point_hand_calc():
    """Issue #6866. Synthetic plate base 400 x 40 mm; hole 250 mm, load point 300 mm.

    M_out = 10 000 N * 300 mm = 3.0e6 N mm (the hole height gave 2.5e6).
    A = 16 000 mm^2, Z_out = 400 * 40^2 / 6 = 106 666.67 mm^3,
    Z_in = 40 * 400^2 / 6 = 1 066 666.67 mm^3, M_in = -20 000 * 250 = -5.0e6.
    fx = 180 000 / 16 000 + 3.0e6 / Z_out + 5.0e6 / Z_in
       = 11.25 + 28.125 + 4.6875 = 44.0625 MPa; fs = 20 000 / 16 000 = 1.25 MPa;
    von Mises = sqrt(44.0625^2 + 3 * 1.25^2) = 44.11566 MPa (39.43448 before).
    """
    moments = P.padeye_base_moments(20_000.0, 180_000.0, 10_000.0, 250.0, 0.0,
                                    out_of_plane_lever=300.0)
    m_out, m_in = moments
    assert m_out == pytest.approx(3.0e6, rel=1e-12)
    assert m_in == pytest.approx(-5.0e6, rel=1e-12)  # in-plane unchanged
    assert (moments.out_of_plane_lever, moments.in_plane_lever) == (300.0, 250.0)
    sec = P.built_up_section([P.Rectangle(b=400.0, h=40.0, y=0.0)])
    fx = 180_000.0 / sec.area + m_out * 20.0 / sec.ixx + abs(m_in) * 200.0 / sec.iyy
    assert fx == pytest.approx(44.0625, rel=1e-12)
    stress = P.combined_stress(fx, 0.0, 20_000.0 / sec.area)
    assert stress == pytest.approx(math.sqrt(44.0625 ** 2 + 3 * 1.25 ** 2), rel=1e-12)
    assert stress == pytest.approx(44.11566, abs=5e-6)


def test_default_out_of_plane_lever_is_hole_height_and_is_reported():
    moments = P.padeye_base_moments(10.0, 5.0, 2.0, 100.0, 20.0)
    assert moments == pytest.approx((200.0, -900.0))
    assert moments.out_of_plane_lever == 100.0
    assert moments.in_plane_lever == 100.0
    import pickle
    copy = pickle.loads(pickle.dumps(moments))
    assert copy == moments and copy.out_of_plane_lever == 100.0


def test_base_moments_numpy_integers_give_floats():
    m_out, m_in = P.padeye_base_moments(np.int32(10), np.int64(5), np.int32(2), np.int32(100),
                                        np.int16(20), out_of_plane_lever=np.int32(150))
    assert (m_out, m_in) == (300.0, -900.0)
    assert type(m_out) is float and type(m_in) is float


_BASE_ARGS = {"in_plane": 10.0, "vertical": 5.0, "out_of_plane": 2.0,
              "hole_height": 100.0, "vertical_offset": 20.0}
_BAD_ANY = [True, np.bool_(True), None, float("nan"), float("inf"), "1", 1 + 0j, np.ma.masked,
            datetime.timedelta(1), datetime.datetime(2026, 1, 1)]


@pytest.mark.parametrize("name", list(_BASE_ARGS))
@pytest.mark.parametrize("bad", _BAD_ANY, ids=repr)
def test_base_moments_refuse_bad_inputs(name, bad):
    with pytest.raises((TypeError, ValueError), match=rf"\b{name} must"):
        P.padeye_base_moments(**{**_BASE_ARGS, name: bad})


@pytest.mark.parametrize("bad", [b for b in _BAD_ANY if b is not None] + [0.0, -1.0], ids=repr)
def test_out_of_plane_lever_refuses_bad_inputs(bad):
    with pytest.raises((TypeError, ValueError), match=r"\bout_of_plane_lever must"):
        P.padeye_base_moments(**_BASE_ARGS, out_of_plane_lever=bad)


@pytest.mark.parametrize("bad", [0.0, -1.0])
def test_hole_height_must_be_positive(bad):
    with pytest.raises(ValueError, match=r"\bhole_height must"):
        P.padeye_base_moments(**{**_BASE_ARGS, "hole_height": bad})


@pytest.mark.parametrize("points,over", [(3, {"g": 0}), (3, {"multi_point_factor": 0}),
                                         (1, {"single_point_factor": False}), (3.5, {}), (True, {})])
def test_design_load_needs_physical_factors_and_point_count(points, over):
    with pytest.raises((ValueError, TypeError)):
        P.api17d_padeye_design_load(10000, points, 0, 1, **over)
    assert P.api17d_padeye_design_load(10000, 3, 0, 1) == pytest.approx(147099.75)


def test_boolean_cannot_suppress_weld_side_load():
    with pytest.raises((ValueError, TypeError)):
        P.api17d_weld_stresses(200000, 0, 6, 220, 12, 180, static_sling_load_n=False)
    weld = P.api17d_weld_stresses(200000, 0, 6, 220, 12, 180, static_sling_load_n=100000)
    assert not P.api17d_checks(250, 150, weld)["max_shear"]


def test_von_mises_promotes_before_squaring():
    import numpy as np

    assert P.combined_stress(np.int16(250), 0, 100) == pytest.approx((250**2 + 3 * 100**2)**.5)


def test_inertia_promotes_before_cubing():
    import numpy as np

    section = P.built_up_section([P.Rectangle(np.int32(500), np.int32(40), 0)])
    assert type(section.iyy) is float
    assert section.iyy == pytest.approx(40 * 500**3 / 12)


@pytest.mark.parametrize("load,threshold", [(float("nan"), 57827), (100000, float("nan"))])
def test_clearance_needs_load_and_threshold(load, threshold):
    with pytest.raises(ValueError):
        P.api17d_clearance(load, threshold)
    assert P.api17d_clearance(100000) == 25.4
