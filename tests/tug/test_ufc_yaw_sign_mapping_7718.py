"""UFC 4-159-03 yaw sign mapping onto ``tug_push_alongside`` (issue 7718).

Source conventions, UFC 4-159-03 (12 March 2020), values and locators only:

- 3-5.3 and Figure 3-3: right-hand local system, X forward, Y to port, Z up,
  angle and moment positive counter-clockwise seen from above (bow to port);
- Figure 3-4: X = 0 at midships;
- 4-4.2 example (p. 64): at a wind angle of 40 deg "the wind has a longitudinal
  component on the stern", so the angle is the direction the wind blows toward;
- Eq. 4-3: the transverse force is positive (to port) for 0 < theta < 180 deg;
- 4-4.3: the wind yaw moment is taken about the centre of gravity.

The screen takes the load away from the tugs as positive and the yaw moment
about midships, bow away from the tugs positive.
"""

import math

import pytest

from digitalmodel.tug import push_alongside as pa
from digitalmodel.tug import ufc_beam_coefficients as ufc

ROW = ufc.WIND_YAW_TABLE_4_5["destroyer"]


def test_starboard_tugs_keep_the_ufc_sign_at_90_deg():
    cn = ufc.wind_yaw_coefficient(90.0, **ROW)
    got = ufc.screen_yaw_moment_coefficient(
        ufc_yaw_coefficient=cn, ufc_lateral_coefficient=0.9, tug_side="starboard",
        about="midships", cg_forward_of_midships_m=0.0, ship_length_m=150.0)
    assert got == pytest.approx(cn)


def test_port_tugs_mirror_to_the_same_screen_coefficient():
    # Load toward starboard: theta = 270 deg, Fy < 0 and the UFC moment mirrors.
    cn90 = ufc.wind_yaw_coefficient(90.0, **ROW)
    starboard = ufc.screen_yaw_moment_coefficient(
        ufc_yaw_coefficient=cn90, ufc_lateral_coefficient=0.9, tug_side="starboard",
        about="midships", cg_forward_of_midships_m=0.0, ship_length_m=150.0)
    port = ufc.screen_yaw_moment_coefficient(
        ufc_yaw_coefficient=-cn90, ufc_lateral_coefficient=-0.9, tug_side="port",
        about="midships", cg_forward_of_midships_m=0.0, ship_length_m=150.0)
    assert port == pytest.approx(starboard)


def test_moment_about_cg_transfers_to_midships():
    # M_mid = M_cg + x_g Fy  ->  Cn_mid = Cn_cg + (x_g / L) Cy.
    got = ufc.screen_yaw_moment_coefficient(
        ufc_yaw_coefficient=0.05, ufc_lateral_coefficient=0.9, tug_side="starboard",
        about="centre_of_gravity", cg_forward_of_midships_m=-5.0, ship_length_m=100.0)
    assert got == pytest.approx(0.05 - 0.05 * 0.9)


def test_lateral_load_toward_the_tugs_is_refused():
    with pytest.raises(ValueError, match="away from the tugs"):
        ufc.screen_yaw_moment_coefficient(
            ufc_yaw_coefficient=0.05, ufc_lateral_coefficient=0.9, tug_side="port",
            about="midships", cg_forward_of_midships_m=0.0, ship_length_m=100.0)


def test_stern_superstructure_loads_the_aft_tug_more():
    # Table 4-5 stern superstructure: negative moment at 90 deg (bow toward the
    # load source), so the aft position carries more of a beam wind.
    cn = ufc.wind_yaw_coefficient(90.0, **ufc.WIND_YAW_TABLE_4_5["others_stern_superstructure"])
    assert cn < 0
    cn_screen = ufc.screen_yaw_moment_coefficient(
        ufc_yaw_coefficient=cn, ufc_lateral_coefficient=0.9, tug_side="starboard",
        about="midships", cg_forward_of_midships_m=0.0, ship_length_m=150.0)
    out = pa.tug_push_alongside(
        ship_length_m=150.0, wind_speed_m_s=20.0, wind_lateral_area_m2=2000.0,
        wind_lateral_coefficient=0.9, wind_yaw_moment_coefficient=cn_screen,
        current_speed_m_s=0.0, current_lateral_area_m2=1000.0,
        current_lateral_coefficient=1.0, current_yaw_moment_coefficient=0.0,
        tug_forward_position_m=50.0, tug_aft_position_m=-50.0,
        tug_bollard_pull_tf=50.0, push_fraction_of_bollard_pull=0.8)
    assert out["positions"]["aft"]["push_required_tf"] > out["positions"]["forward"]["push_required_tf"]


def test_beam_coefficients_apply_the_cg_transfer_when_given():
    ddg = dict(superstructure_height_m=23.9, hull_height_m=6.43,
               superstructure_area_m2=1203.0, hull_area_m2=1036.1,
               longitudinal_area_m2=2239.0)
    ffg7 = dict(waterline_length_m=124.36, beam_m=11.58, draft_m=4.389,
                midship_coefficient=0.78, displaced_volume_m3=3555.7)
    common = dict(wind_ship_type="typical", wind_yaw_row="destroyer",
                  current_hull="ffg", water_depth_m=15.0, **ddg, **ffg7)
    base = ufc.beam_coefficients(**common)
    moved = ufc.beam_coefficients(cg_forward_of_midships_m=-3.0, **common)
    w0, w1 = base["wind"], moved["wind"]
    assert w1["yaw_moment_coefficient"] == pytest.approx(
        w0["yaw_moment_coefficient"] - 3.0 / 124.36 * w0["lateral_coefficient"])
    assert moved["current"]["yaw_moment_coefficient"] == pytest.approx(
        base["current"]["yaw_moment_coefficient"])
    assert any("cg_forward_of_midships_m" in g for g in base["gaps"])
    assert not any("cg_forward_of_midships_m" in g for g in moved["gaps"])
    assert math.isfinite(w1["yaw_moment_coefficient"])
