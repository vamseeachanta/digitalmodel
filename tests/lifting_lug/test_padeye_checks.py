"""Hand-worked checks of the built-up padeye and API 17D Annex K padeye functions."""
import math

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
    assert P.combined_stress(10.0, -10.0, 0.0) == pytest.approx(math.sqrt(300.0))
    assert P.combined_stress(10.0, -10.0, 0.0, abs_cross_term=True) == pytest.approx(10.0)
    assert P.combined_stress(0.0, 0.0, 1.0) == pytest.approx(math.sqrt(3.0))


def test_api17d_design_load_and_shackle_rules():
    g = 9.80665
    assert P.api17d_padeye_design_load(2000.0, 1, 0.0, 2.0) == pytest.approx(5 * 2000 * 2.0 * g)
    assert P.api17d_padeye_design_load(2000.0, 4, 60.0, 2.0) == pytest.approx(3 * 2000 / (3 * 0.5) * 2.0 * g)
    assert P.dnv_shackle_wll(9000.0, 4, 60.0) == pytest.approx(6000.0)
    assert P.dnv_shackle_wll(9000.0, 2, 0.0) == pytest.approx(4500.0)
    assert P.dnv_shackle_wll(9000.0, 1, 0.0) == 9000.0
    with pytest.raises(ValueError):
        P.api17d_padeye_design_load(2000.0, 5, 0.0, 2.0)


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
    w = P.api17d_weld_stresses(1.0e5, 0.0, 15.0, 200.0, 30.0, 70.0)
    aw = 2 * 0.707 * 15 * 230
    assert w.throat_area == pytest.approx(aw)
    assert w.shear_force == pytest.approx(5000.0)  # 5 % lateral, no sling angle
    assert w.tensile_force == pytest.approx(1.0e5)
    assert w.moment == pytest.approx(5000.0 * 70.0)
    assert w.lever == pytest.approx(115.0)
    iw = 0.707 * 15 * 200**2 * (90 + 200) / 6
    assert w.inertia == pytest.approx(iw)
    assert w.bending_stress == pytest.approx(5000 * 70 * 115 / iw)
    sd = w.bending_stress + 1.0e5 / aw
    assert w.max_shear_stress == pytest.approx(math.sqrt((sd / 2) ** 2 + (5000 / aw) ** 2))
    ok = P.api17d_checks(345.0, 100.0, w, reusable=True)
    assert all(ok.values())
    assert not P.api17d_checks(345.0, 300.0, w, reusable=True)["tearout"]  # 300 > 0.85 * 345
