"""Published beam wind and current coefficients for the alongside screen (issue 7718).

Source: UFC 4-159-03 *Design: Moorings* (12 March 2020, superseded edition,
free from the Whole Building Design Guide). Example and table readings are
assumed pending publisher verification.

- Eq. 4-2 destroyer example (Figure 4-5): Cyw = 0.940 C, and 0.958 with C = 1.02;
- Figure 4-4 tabulated shape function fyw(theta_w);
- Figure 4-11 FFG-7: chi = 14.89, C0 = 0.8489;
- Table 4-6 FFG-7 transverse current forces at 1.5 m/s.
"""

import math

import pytest

from digitalmodel.tug import push_alongside as pa
from digitalmodel.tug import ufc_beam_coefficients as ufc

# Figure 4-5 destroyer: hs = 23.9 m, hh = 6.43 m, As = 1203 m2, AH = 1036.1 m2,
# Ay = 2239 m2.
DDG = dict(superstructure_height_m=23.9, hull_height_m=6.43,
           superstructure_area_m2=1203.0, hull_area_m2=1036.1,
           longitudinal_area_m2=2239.0)

# Figure 4-11 FFG-7.
FFG7 = dict(waterline_length_m=124.36, beam_m=11.58, draft_m=4.389,
            midship_coefficient=0.78, displaced_volume_m3=3555.7)


def test_destroyer_wind_coefficient_eq_4_2():
    assert ufc.transverse_wind_coefficient(empirical_c=1.0, **DDG) == pytest.approx(0.940, abs=5e-4)
    # The document multiplies the rounded 0.940 by 1.02 and prints 0.958; the
    # unrounded value is 0.9586.
    assert ufc.transverse_wind_coefficient(empirical_c=1.02, **DDG) == pytest.approx(0.958, abs=1e-3)


def test_table_4_2_empirical_c_by_ship_type():
    assert ufc.EMPIRICAL_C == {"hull_dominated": 0.82, "typical": 0.92, "extensive_superstructure": 1.02}


@pytest.mark.parametrize("theta,expected", [
    (0, 0.000), (5, 0.069), (10, 0.142), (30, 0.500), (45, 0.782), (50, 0.856),
    (70, 0.998), (75, 1.003), (85, 1.001), (90, 1.000),
])
def test_shape_function_figure_4_4(theta, expected):
    assert ufc.transverse_wind_shape(theta) == pytest.approx(expected, abs=5e-4)


def test_wind_yaw_coefficient_eq_4_8_zero_and_peaks():
    # Destroyer row of Table 4-5: theta_z = 68 deg, a1 = 0.02, a2 = 0.12.
    row = ufc.WIND_YAW_TABLE_4_5["destroyer"]
    assert row == {"zero_moment_angle_deg": 68.0, "a1": 0.02, "a2": 0.12}
    assert ufc.wind_yaw_coefficient(68.0, **row) == pytest.approx(0.0, abs=1e-12)
    assert ufc.wind_yaw_coefficient(34.0, **row) == pytest.approx(-0.02)
    # Positive peak at theta_z + (180 - theta_z)/2 = 124 deg.
    assert ufc.wind_yaw_coefficient(124.0, **row) == pytest.approx(0.12)
    # Beam wind, hand value 0.12 sin(22 x 180/112 deg).
    assert ufc.wind_yaw_coefficient(90.0, **row) == pytest.approx(
        0.12 * math.sin(math.radians(22.0 * 180.0 / 112.0)))


def test_ffg7_ship_parameter_and_deepwater_coefficient():
    chi = ufc.ship_parameter_chi(**FFG7)
    assert chi == pytest.approx(14.89, abs=5e-3)
    assert ufc.transverse_current_coefficient(0.0, chi=chi) == pytest.approx(0.8489, abs=5e-4)
    assert ufc.transverse_current_coefficient(1.0, chi=chi) == pytest.approx(3.2)


@pytest.mark.parametrize("t_over_d,force_kn", [
    (0.096, 547.0), (0.288, 658.0), (0.576, 1028.0), (0.72, 1303.0), (0.96, 1899.0),
])
def test_ffg7_table_4_6_current_forces(t_over_d, force_kn):
    chi = ufc.ship_parameter_chi(**FFG7)
    cyc = ufc.transverse_current_coefficient(t_over_d, chi=chi)
    # Eq. 4-9: Fyc = 0.5 rho_w Vc^2 LwL T Cyc, rho_w = 1026 kg/m3 (Table 4-1).
    f = 0.5 * ufc.SEAWATER_DENSITY_TABLE_4_1_KG_M3 * 1.5**2 * 124.36 * 4.389 * cyc
    assert f / 1000.0 == pytest.approx(force_kn, rel=5e-3)


def test_current_eccentricity_table_4_10():
    assert ufc.current_eccentricity_ratio(90.0, hull="ffg") == pytest.approx(-0.201 + 0.00221 * 90)
    assert ufc.current_eccentricity_ratio(270.0, hull="series_60") == pytest.approx(-0.291 + 0.00353 * 90)


def test_beam_inputs_feed_tug_push_alongside_and_report_spread():
    beam = ufc.beam_coefficients(
        wind_ship_type="typical", wind_yaw_row="others_midships_superstructure",
        current_hull="series_60", water_depth_m=15.0,
        **DDG, **FFG7)
    w, c = beam["wind"], beam["current"]
    hh = 1036.1 / 124.36
    cyw = .92 * (1203 * ((23.9 + hh) / 20)**(2/7) + 1036.1 * (hh / 20)**(2/7)) / 2239
    assert w["lateral_coefficient"] == pytest.approx(cyw)
    assert w["spread"]["lateral_coefficient"] == pytest.approx(
        [0.82 * w["lateral_coefficient"] / 0.92, 1.02 * w["lateral_coefficient"] / 0.92])
    assert c["lateral_area_m2"] == pytest.approx(124.36 * 4.389)
    cy = c["lateral_coefficient"]
    assert c["yaw_moment_coefficient"] == pytest.approx(cy * (-0.291 + 0.00353 * 90))
    lo, hi = c["spread"]["lateral_coefficient"]  # K = 5 and K = 2 at T/d < 1
    assert lo < cy == pytest.approx(hi)
    assert beam["references"][0].startswith("UFC 4-159-03 (12 March 2020)")
    assert "sin(5θ) assumed from Figure 4-4" in beam["references"][0]
    assert any("cg_forward_of_midships_m" in g for g in beam["gaps"])
    # The same numbers run straight through the screen.
    out = pa.tug_push_alongside(
        ship_length_m=124.36, wind_speed_m_s=20.0,
        wind_lateral_area_m2=w["lateral_area_m2"],
        wind_lateral_coefficient=w["lateral_coefficient"],
        wind_yaw_moment_coefficient=w["yaw_moment_coefficient"],
        current_speed_m_s=0.5, current_lateral_area_m2=c["lateral_area_m2"],
        current_lateral_coefficient=cy,
        current_yaw_moment_coefficient=c["yaw_moment_coefficient"],
        tug_forward_position_m=40.0, tug_aft_position_m=-40.0,
        tug_bollard_pull_tf=50.0, push_fraction_of_bollard_pull=0.8)
    assert out["wind_force_kn"] > 0 and out["current_force_kn"] > 0


@pytest.mark.parametrize("kwargs", [
    dict(t_over_d=1.2, chi=10.0), dict(t_over_d=-0.1, chi=10.0), dict(t_over_d=0.5, chi=0.0),
])
def test_current_coefficient_rejects_out_of_range(kwargs):
    with pytest.raises(ValueError):
        ufc.transverse_current_coefficient(kwargs["t_over_d"], chi=kwargs["chi"])


# Synthetic 100 m hull. AH/L = 6 m and Ay = AH + As = 1000 m².
HULL = dict(wind_ship_type="typical", wind_yaw_row="others_stern_superstructure",
            current_hull="series_60", water_depth_m=20, waterline_length_m=100,
            beam_m=20, draft_m=5, midship_coefficient=.96, displaced_volume_m3=8000,
            superstructure_height_m=16, hull_height_m=6, superstructure_area_m2=400,
            hull_area_m2=600, longitudinal_area_m2=1000, cg_forward_of_midships_m=0)


def test_wind_uses_hull_area_over_length():
    wind = ufc.beam_coefficients(**(HULL | dict(hull_height_m=3)))["wind"]
    expected = .92 * (.4 * 1.1**(2/7) + .6 * .3**(2/7))
    assert wind["lateral_coefficient"] == pytest.approx(expected)


def test_beam_wind_limit_when_forward_tug_would_need_to_pull():
    beam = ufc.beam_coefficients(**(HULL | dict(hull_height_m=3)))
    wind, current = beam["wind"], beam["current"]
    result = pa.tug_push_alongside(
        ship_length_m=beam["ship_length_m"], wind_speed_m_s=20,
        wind_lateral_area_m2=wind["lateral_area_m2"],
        wind_lateral_coefficient=wind["lateral_coefficient"],
        wind_yaw_moment_coefficient=wind["yaw_moment_coefficient"],
        current_speed_m_s=.5, current_lateral_area_m2=current["lateral_area_m2"],
        current_lateral_coefficient=current["lateral_coefficient"],
        current_yaw_moment_coefficient=current["yaw_moment_coefficient"],
        tug_forward_position_m=10, tug_aft_position_m=-10,
        tug_bollard_pull_tf=50, push_fraction_of_bollard_pull=.8,
        tugs_forward=1, tugs_aft=1)
    # At mean height 600/100 = 6 m, Cyw = 0.769491. Stern windage gives
    # Cnw = -0.106988. Current acts 2.67 m forward with Cyc = 0.705207.
    # Forward push (10 F + M)/20 = 28619.845 - 91.768638 V² N reaches
    # zero while the aft tug still has capacity.
    assert result["limiting_wind_speed_m_s"] == pytest.approx(math.sqrt(28619.845 / 91.768638))
    forward = result["positions"]["forward"]
    assert forward["push_required_tf"] == pytest.approx(-.824707, abs=1e-6)
    assert forward["status"] == "not established"
    assert result["positions"]["aft"]["status"] == "pass"


@pytest.mark.parametrize("field,value", [
    ("longitudinal_area_m2", 600), ("displaced_volume_m3", 16000),
    ("midship_coefficient", 96), ("cg_forward_of_midships_m", 80),
    ("cg_forward_of_midships_m", -80),
])
def test_impossible_hull_geometry(field, value):
    with pytest.raises(ValueError, match=field):
        ufc.beam_coefficients(**(HULL | {field: value}))


@pytest.mark.parametrize("a1,a2", [(-.02, .12), (.02, -.12)])
def test_yaw_peaks_are_magnitudes(a1, a2):
    with pytest.raises(ValueError):
        ufc.wind_yaw_coefficient(34, zero_moment_angle_deg=68, a1=a1, a2=a2)


def test_bare_hull_wind():
    cy = ufc.transverse_wind_coefficient(
        empirical_c=.82, superstructure_height_m=0, superstructure_area_m2=0,
        hull_height_m=6, hull_area_m2=600, longitudinal_area_m2=600)
    assert cy == pytest.approx(.82 * .3**(2/7))
