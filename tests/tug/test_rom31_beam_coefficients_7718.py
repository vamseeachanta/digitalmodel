"""ROM 3.1-99 beam wind and current coefficients for the alongside screen (issue 7718).

Source: Puertos del Estado, ROM 3.1-99 *Proyecto de la configuración marítima
de los puertos; canales de acceso y áreas de flotación* (free PDF,
puertos.es). ROM and UFC source readings below are assumed pending publisher verification.

- Table 4.1 (p. 127-131): wind. Simplified form R_V = (rho/2g) C_VF V^2
  (A_TV cos^2 a + A_LV sin^2 a) ≈ C_VF V^2 (...)/16000, rho = 1.225e-3 t/m3,
  g = 9.81 m/s2, C_VF 1.0 to 1.3 (1.3 without model tests); C_VT about 1.25
  at a = 90 deg; M_TV = F_TV K_ev L, L the overall length, eccentricity
  positive toward the bow; K_ev tables by superstructure position and loading.
- Table 4.2 (p. 133-135): current pressure, gamma_w = 1.03 t/m3 salt water,
  C_CT 1.00 (deep water) to 6.00 (depth/draft = 1.00), A_LC = Lpp D, K_ec = 0
  at 90 deg.
- Table 4.3 (p. 135-136): current friction F_TCF = (gamma_w/2g) C_r V^2 A_TCF
  sin^2 a, C_r 0.004 in service and 0.001 new, A_TCF = (Lpp + 2D) B.
- 5.7.3 a) (p. 163): holding a ship under climatic loads, safety
  coefficient 1.25 on the loads.
"""


import pytest

from digitalmodel.tug import push_alongside as pa
from digitalmodel.tug import rom31_beam_coefficients as rom
from digitalmodel.tug import ufc_beam_coefficients as ufc

# Same ship as the UFC tests: Figure 4-5 destroyer windage, Figure 4-11 FFG-7 hull.
A_LV = 2239.0
LPP, B, D = 124.36, 11.58, 4.389
LOA = 135.6  # generic overall length for the yaw arm
# Eq. 4-2 geometry multiplier for the Figure 4-5 windage (Cyw / C), hr = 10 m:
# (0.5 (23.9 + 6.43) / 10)^(2/7) 1203 + (0.5 x 6.43 / 10)^(2/7) 1036.1, over 2239.
EQ_4_2_DDG = 0.93978723


def _beam(**kw):
    args = dict(wind_lateral_area_m2=A_LV, ship_length_overall_m=LOA,
                superstructure="centred", loading="full_load",
                current_transverse_factor=1.0, length_between_perpendiculars_m=LPP,
                beam_m=B, draft_m=D)
    args.update(kw)
    return rom.beam_coefficients(**args)


def test_rom_constants_table_4_1_to_4_3_and_5_7_3():
    assert rom.AIR_SPECIFIC_WEIGHT_T_M3 == 1.225e-3
    assert rom.GRAVITY_M_S2 == 9.81
    assert rom.SEAWATER_SPECIFIC_WEIGHT_T_M3 == 1.03
    assert rom.FRESHWATER_SPECIFIC_WEIGHT_T_M3 == 1.00
    assert rom.WIND_FORM_FACTOR_SIMPLIFIED == {"min": 1.0, "max": 1.3, "default": 1.3}
    assert rom.WIND_TRANSVERSE_FORM_FACTOR_GENERAL == 1.25
    assert rom.CURRENT_TRANSVERSE_FACTOR_RANGE == (1.0, 6.0)
    assert rom.FRICTION_COEFFICIENT == {"in_service": 0.004, "new": 0.001}
    assert rom.HOLDING_LOAD_FACTOR == 1.25


@pytest.mark.parametrize("superstructure,loading,kev", [
    ("centred", "ballast", -0.02), ("centred", "full_load", 0.02),
    ("forward", "ballast", -0.04), ("forward", "full_load", 0.16),
    ("aft", "ballast", -0.04), ("aft", "full_load", -0.16),
])
def test_wind_eccentricity_table_4_1_at_beam(superstructure, loading, kev):
    assert rom.WIND_ECCENTRICITY_AT_BEAM[superstructure][loading] == kev


def test_wind_force_table_4_1_simplified_matches_16000_form():
    # Assume 22 m/s for the arithmetic check.
    f_exact = rom.beam_wind_force_t(wind_speed_m_s=22.0, lateral_area_m2=1000.0,
                                    form_factor=1.3)
    assert f_exact == pytest.approx(1.225e-3 / (2 * 9.81) * 1.3 * 22.0**2 * 1000.0)
    assert "≈ C_VF" in rom.__doc__
    # Table 4.1 rounds 2g/rho to 16000: 1.3 x 484 x 1000 / 16000 = 39.325 t.
    assert f_exact == pytest.approx(1.3 * 22.0**2 * 1000.0 / 16000.0, rel=1.1e-3)


def test_current_force_tables_4_2_and_4_3_at_beam():
    f = rom.beam_current_force_t(current_speed_m_s=1.0, length_between_perpendiculars_m=LPP,
                                 beam_m=B, draft_m=D, transverse_factor=1.0,
                                 friction_coefficient=0.004)
    q = 1.03 / (2 * 9.81)
    assert f["pressure_t"] == pytest.approx(q * 1.0 * LPP * D)
    assert f["friction_t"] == pytest.approx(q * 0.004 * (LPP + 2 * D) * B)
    assert f["total_t"] == pytest.approx(f["pressure_t"] + f["friction_t"])


def test_beam_coefficients_map_onto_drag_form():
    beam = _beam(cg_forward_of_midships_m=-2.0)
    w, c = beam["wind"], beam["current"]
    assert w["lateral_area_m2"] == A_LV
    assert w["lateral_coefficient"] == 1.3
    assert w["spread"]["lateral_coefficient"] == [1.0, 1.3]
    # K_ev = +0.02 (centred, full load) about the CG, then moved to midships.
    assert w["yaw_moment_coefficient"] == pytest.approx(1.3 * 0.02 + (-2.0 / LOA) * 1.3)
    assert w["spread"]["yaw_moment_coefficient"] == pytest.approx(
        [1.3 * -0.02 + (-2.0 / LOA) * 1.3, 1.3 * 0.02 + (-2.0 / LOA) * 1.3])
    assert c["lateral_area_m2"] == pytest.approx(LPP * D)
    friction = 0.004 * (LPP + 2 * D) * B / (LPP * D)
    assert c["lateral_coefficient"] == pytest.approx(1.0 + friction)
    assert c["spread"]["lateral_coefficient"] == pytest.approx(
        [1.0 + friction / 4.0, 1.0 + friction])
    # K_ec = 0 at 90 deg: no moment about the CG; only the CG transfer remains.
    assert c["yaw_moment_coefficient"] == pytest.approx((-2.0 / LOA) * c["lateral_coefficient"])
    assert beam["ship_length_m"] == LOA
    assert beam["holding_load_factor"] == 1.25
    assert beam["references"][0].startswith("Puertos del Estado ROM 3.1-99")


def test_yaw_stays_about_cg_without_cg_position_and_says_so():
    beam = _beam(superstructure="forward", loading="full_load")
    assert beam["wind"]["yaw_moment_coefficient"] == pytest.approx(1.3 * 0.16)
    assert beam["current"]["yaw_moment_coefficient"] == 0.0
    assert any("cg_forward_of_midships_m" in g for g in beam["gaps"])


def _ufc_beam(offset, wind_ship_type="typical", *, waterline_length_m=LPP):
    # An unknown offset is omitted so the wind origin stays at the centre of gravity.
    # "typical" (C = 0.92) on destroyer windage is an assumed hybrid; the
    # published destroyer case of Table 4-2 is "extensive_superstructure" (C = 1.02).
    cg = {} if offset is None else {"cg_forward_of_midships_m": offset}
    return ufc.beam_coefficients(
        wind_ship_type=wind_ship_type, wind_yaw_row="others_midships_superstructure",
        current_hull="ffg", water_depth_m=1e6,
        superstructure_height_m=23.9, hull_height_m=6.43, superstructure_area_m2=1203.0,
        hull_area_m2=1036.1, longitudinal_area_m2=A_LV,
        waterline_length_m=waterline_length_m, beam_m=B, draft_m=D, midship_coefficient=0.78,
        displaced_volume_m3=3555.7, **cg)


def test_rom_versus_ufc_spread_same_ship():
    rom_beam = _beam(cg_forward_of_midships_m=0.0)
    ufc_beam = _ufc_beam(0.0)
    spread = rom.spread_against_ufc(rom_beam, ufc_beam)
    # Eq. 4-2 with the mixed hull's mean height 1036.1 / 124.36 m gives Cyw = 0.898012.
    assert ufc_beam["wind"]["lateral_coefficient"] == pytest.approx(0.89801190, rel=1e-8)
    assert spread["wind_lateral_force_ratio"] == pytest.approx(
        1.3 / ufc_beam["wind"]["lateral_coefficient"])
    assert spread["wind_lateral_force_ratio"] == pytest.approx(1.3 / 0.898012)
    # Current in deep water: ROM 1.00 + friction against UFC C0 = 0.8489 (FFG-7).
    assert spread["current_lateral_force_ratio"] == pytest.approx(
        rom_beam["current"]["lateral_coefficient"] / ufc_beam["current"]["lateral_coefficient"])
    assert 1.15 < spread["current_lateral_force_ratio"] < 1.30
    # UFC "others, midships superstructure" (Table 4-5, zero moment at 90 deg):
    # no beam wind yaw, so no ratio.
    assert spread["wind_yaw_moment_ratio"] is None
    assert spread["density_ratio"]["air"] == pytest.approx(1.225 / 1.221)
    assert spread["density_ratio"]["water"] == pytest.approx(1030.0 / 1026.0)


def test_rom_versus_ufc_published_destroyer_case():
    # UFC 4-159-03 Table 4-2 and the Figure 4-5 example give a destroyer C = 1.02
    # ("extensive_superstructure"), so Cyw = 1.02 x 0.939787 = 0.958583 and the
    # ROM/UFC wind ratio is 1.3 / 0.958583 = 1.356, not the hybrid's 1.504.
    # Use the waterline length implied by Figure 4-5's hull area and mean
    # height for both wind cases so only the Table 4-2 coefficient changes.
    length = 1036.1 / 6.43
    rom_beam = _beam(cg_forward_of_midships_m=0.0, ship_length_overall_m=length,
                     length_between_perpendiculars_m=length)
    ufc_beam = _ufc_beam(0.0, wind_ship_type="extensive_superstructure", waterline_length_m=length)
    assert ufc_beam["wind"]["lateral_coefficient"] == pytest.approx(1.02 * EQ_4_2_DDG, rel=1e-8)
    assert ufc_beam["wind"]["lateral_coefficient"] == pytest.approx(0.958583, abs=1e-6)
    spread = rom.spread_against_ufc(rom_beam, ufc_beam)
    assert spread["wind_lateral_force_ratio"] == pytest.approx(1.356168, abs=1e-6)
    # Only the wind C changes: the current ratio equals the hybrid's.
    typical = _ufc_beam(0.0, waterline_length_m=length)
    assert typical["wind"]["lateral_coefficient"] == pytest.approx(0.92 * EQ_4_2_DDG, rel=1e-8)
    hybrid = rom.spread_against_ufc(rom_beam, typical)
    assert spread["current_lateral_force_ratio"] == hybrid["current_lateral_force_ratio"]
    assert hybrid["wind_lateral_force_ratio"] == pytest.approx(1.503578, abs=1e-6)


def test_rom_inputs_run_through_tug_push_alongside():
    beam = _beam(cg_forward_of_midships_m=0.0)
    w, c = beam["wind"], beam["current"]
    out = pa.tug_push_alongside(
        ship_length_m=beam["ship_length_m"], wind_speed_m_s=20.0,
        wind_lateral_area_m2=w["lateral_area_m2"],
        wind_lateral_coefficient=w["lateral_coefficient"],
        wind_yaw_moment_coefficient=w["yaw_moment_coefficient"],
        current_speed_m_s=0.5, current_lateral_area_m2=c["lateral_area_m2"],
        current_lateral_coefficient=c["lateral_coefficient"],
        current_yaw_moment_coefficient=c["yaw_moment_coefficient"],
        tug_forward_position_m=40.0, tug_aft_position_m=-40.0,
        tug_bollard_pull_tf=50.0, push_fraction_of_bollard_pull=0.8,
        air_density_kg_per_m3=1.225,
        water_density_kg_per_m3=1030.0)
    # ROM gives tonnes with g = 9.81; the screen uses 1 tf = 9.80665 kN.
    f_rom = rom.beam_wind_force_t(wind_speed_m_s=20.0, lateral_area_m2=A_LV, form_factor=1.3)
    assert out["wind_force_kn"] / 9.80665 == pytest.approx(f_rom * 9.81 / 9.80665, rel=1e-9)


@pytest.mark.parametrize("kw", [
    dict(current_transverse_factor=0.9), dict(current_transverse_factor=6.5),
    dict(superstructure="midships"), dict(loading="partial"),
    dict(wind_form_factor=1.4), dict(friction_coefficient=-0.001),
    dict(draft_m=True), dict(beam_m=float("nan")),
])
def test_rejects_out_of_range_inputs(kw):
    with pytest.raises(ValueError):
        _beam(**kw)


@pytest.mark.parametrize("rom_offset, ufc_offset, load", [
    (None, None, "current"), (None, -2, "wind"), (-2, None, "wind"),
])
def test_yaw_ratio_requires_common_origin(rom_offset, ufc_offset, load):
    r, u = _beam(cg_forward_of_midships_m=rom_offset), _ufc_beam(ufc_offset)
    spread = rom.spread_against_ufc(r, u)
    assert spread[f"{load}_yaw_moment_ratio"] is None
    assert any(load in note and "origin" in note for note in spread["notes"])
    assert spread[f"{load}_lateral_force_ratio"] == pytest.approx(
        r[load]["lateral_coefficient"] / u[load]["lateral_coefficient"])


def test_yaw_ratios_at_midships():
    r, u = _beam(cg_forward_of_midships_m=-2), _ufc_beam(-2)
    spread = rom.spread_against_ufc(r, u)
    for load in ("wind", "current"):
        assert r[load]["moment_origin"] == u[load]["moment_origin"] == "midships"
    # Equal areas cancel. Wind arm = 0.02 LOA - 2 m, current arm = -2 m.
    assert spread["wind_yaw_moment_ratio"] == pytest.approx(1.3 * (0.02 * LOA - 2) / (-2 * 0.898012))
    assert spread["current_yaw_moment_ratio"] == pytest.approx(-2 * 1.011299 / (LPP * 0.848928 * -0.0021))


def test_beam_source_limits():
    beam = _beam()
    assert "assumed" in beam["references"][0]
    assert "assumed" in _ufc_beam(None)["references"][0]
    assert any("ahead thrust" in gap and "not established" in gap for gap in beam["gaps"])
