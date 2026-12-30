"""Pipe wall thickness and guided-cantilever flexibility screen (#8064).

Every expected value is an independent closed-form hand check written out in
the test, not a call back into the module under test.
"""

import math

import numpy as np
import pytest

from digitalmodel.process_piping.flexibility_screen import pipe_flexibility_screen, stress_range_factor
from digitalmodel.process_piping.pressure import PressureDesign, pressure_thickness
from digitalmodel.subsea.pipeline.thermal_expansion import free_thermal_expansion

MATERIAL = {
    "allowable_stress_hot_mpa": 138.0,
    "allowable_stress_cold_mpa": 138.0,
    "elastic_modulus_mpa": 203400.0,
    "expansion_coefficient_per_c": 1.17e-5,
    "quality_factor": 1.0,
    "weld_strength_factor": 1.0,
    "y": 0.4,
}

D = 168.275  # NPS 6 outside diameter [mm]
T_NOM = 7.112  # caller wall [mm]


def screen(**overrides):
    args = dict(
        outside_diameter_mm=D,
        wall_thickness_mm=T_NOM,
        material=MATERIAL,
        design_pressure_barg=40.0,
        design_temp_c=150.0,
        install_temp_c=20.0,
        leg_lengths_m=[3.0, 3.0],
        anchor_spacing_m=30.0,
        corrosion_allowance_mm=3.0,
        mill_tolerance_fraction=0.125,
    )
    args.update(overrides)
    return pipe_flexibility_screen(**args)


def test_wall_thickness_matches_b31_3_eq_3a_hand_check():
    # t = PD/[2(SEW+PY)] = 4*168.275/[2*(138+1.6)] = 2.410816619 mm;
    # ordered minimum (t + 3)/0.875 = 6.183790421 mm.
    r = screen()
    assert r["pressure_thickness_mm"] == pytest.approx(2.410816619, abs=1e-6)
    assert r["required_nominal_thickness_mm"] == pytest.approx(6.183790421, abs=1e-6)
    assert r["wall_utilisation"] == pytest.approx(6.183790421 / T_NOM, abs=1e-6)
    assert r["wall_ok"] is True


def test_wall_thickness_agrees_with_pressure_thickness_function():
    ref = pressure_thickness(PressureDesign(
        pressure_pa=4e6, outside_diameter_m=D / 1000, allowable_stress_pa=138e6,
        quality_factor=1, weld_strength_factor=1, y=0.4, corrosion_allowance_m=0.003,
        mechanical_allowance_m=0, mill_tolerance_fraction=0.125))
    r = screen()
    assert r["required_nominal_thickness_mm"] == pytest.approx(
        ref.minimum_nominal_thickness_m * 1000, abs=1e-9)


def test_mawp_inverts_eq_3a_on_the_available_wall():
    t = T_NOM * 0.875 - 3.0
    p_mpa = 2 * 138.0 * t / (D - 2 * 0.4 * t)
    assert screen()["mawp_barg"] == pytest.approx(p_mpa * 10, abs=1e-6)


def test_thermal_growth_agrees_with_free_thermal_expansion():
    expected_m = free_thermal_expansion(30.0, 1.17e-5, 130.0)
    r = screen()
    assert r["thermal_growth_mm"] == pytest.approx(expected_m * 1000, abs=1e-12)
    assert r["thermal_growth_mm"] == pytest.approx(45.63, abs=1e-9)


def test_allowable_displacement_range_eq_1a_and_1c():
    # f = 6 N^-0.2 held to 1.0; SA = f (1.25 Sc + 0.25 Sh)
    assert screen()["allowable_displacement_stress_range_mpa"] == pytest.approx(207.0)
    f = 6.0 * 20000 ** -0.2
    r = screen(cycles=20000, cycle_edition=2020)
    assert r["stress_range_factor_f"] == pytest.approx(f, abs=1e-12)
    assert r["allowable_displacement_stress_range_mpa"] == pytest.approx(f * 207.0, abs=1e-9)


def test_guided_cantilever_leg_length_closed_form():
    # Kellogg guided cantilever: S = 3 E D delta / L^2 for one leg; n equal legs in
    # series share delta, so L_req = sqrt(3 E D delta / (n SA)).
    delta = 45.63
    l_req_mm = math.sqrt(3 * 203400.0 * D * delta / (2 * 207.0))
    r = screen()
    assert r["required_leg_length_m"] == pytest.approx(l_req_mm / 1000, abs=1e-9)
    s = 3 * 203400.0 * D * delta * 3000.0 / (2 * 3000.0 ** 3)
    assert r["leg_bending_stress_mpa"] == pytest.approx(s, abs=1e-9)
    assert r["displacement_stress_utilisation"] == pytest.approx(s / 207.0, abs=1e-12)
    assert r["flexibility_ok"] is (s <= 207.0)


def test_single_leg_takes_full_growth_us_units_kellogg_form():
    # Kellogg in US units: L[ft] = sqrt(3 E[psi] D[in] delta[in] / (144 SA[psi])).
    # The SI result must equal it after unit conversion.
    r = screen(leg_lengths_m=[6.0])
    psi_per_mpa = 1e6 / 6894.757293168
    l_ft = math.sqrt(3 * 203400.0 * psi_per_mpa * (D / 25.4) * (45.63 / 25.4)
                     / (144 * 207.0 * psi_per_mpa))
    assert r["required_leg_length_m"] == pytest.approx(l_ft * 0.3048, abs=1e-9)


def test_anchor_force_guided_cantilever_end_reaction():
    di = D - 2 * T_NOM
    inertia = math.pi / 64 * (D ** 4 - di ** 4)  # mm^4
    f_n = 12 * 203400.0 * inertia * 45.63 / (2 * 3000.0 ** 3)
    r = screen()
    assert r["anchor_force_kn"] == pytest.approx(f_n / 1000, abs=1e-9)
    area = math.pi / 4 * (D ** 2 - di ** 2)
    assert r["fully_restrained_force_kn"] == pytest.approx(
        203400.0 * area * 1.17e-5 * 130.0 / 1000, abs=1e-9)


def test_eq_16_exemption_flags_formal_analysis():
    # D y / (L - U)^2 <= K1 = 208000 SA / Ea, SI units (mm, m)
    k1 = 208000 * 207.0 / 203400.0
    lhs = D * 45.63 / (36.0 - 30.0) ** 2
    r = screen(material=dict(MATERIAL, edition_confirmed_f=1.0))
    assert r["eq16_value"] == pytest.approx(lhs, abs=1e-9)
    assert r["eq16_limit"] == pytest.approx(k1, abs=1e-9)
    assert r["formal_stress_analysis_required"] is (lhs > k1)
    long = screen(leg_lengths_m=[6.0, 6.0], material=dict(MATERIAL, edition_confirmed_f=1.0))
    assert long["eq16_value"] == pytest.approx(D * 45.63 / 144.0, abs=1e-9)
    assert long["formal_stress_analysis_required"] is False


def test_basis_notice_and_review_block():
    r = screen()
    assert "screening" in r["screening_notice"].lower()
    assert r["review"] == []
    assert any("319.4.1" in ref for ref in r["method_references"])
    assert any("304.1.2" in ref for ref in r["method_references"])
    assert r["edition_basis"]["asme_b31_3_wall"] == "2024"


def test_no_legs_flags_formal_analysis_and_reports_restrained_force():
    r = screen(leg_lengths_m=[])
    assert r["formal_stress_analysis_required"] is True
    assert r["required_leg_length_m"] == pytest.approx(
        math.sqrt(3 * 203400.0 * D * 45.63 / 207.0) / 1000, abs=1e-9)
    assert r["anchor_force_kn"] == pytest.approx(r["fully_restrained_force_kn"])


@pytest.mark.parametrize("bad", [
    {"outside_diameter_mm": 0.0},
    {"wall_thickness_mm": -1.0},
    {"design_pressure_barg": math.nan},
    {"leg_lengths_m": [3.0, -1.0]},
    {"anchor_spacing_m": True},
    {"material": {k: v for k, v in MATERIAL.items() if k != "y"}},
    {"cycles": 0},
])
def test_rejects_bad_inputs(bad):
    with pytest.raises((TypeError, ValueError)):
        screen(**bad)


def test_wall_below_required_is_flagged_and_mawp_below_design():
    r = screen(wall_thickness_mm=5.0)
    assert r["wall_ok"] is False
    assert r["mawp_barg"] < 40.0
    assert r["formal_stress_analysis_required"] is True


def test_exemption_is_withheld_where_the_legs_do_not_return_to_the_anchor_line():
    """One leg leaves the anchors off the run line, so U exceeds the run length.

    Codex review of PR #8075: with a single 6.1 m leg the screen reported
    D y/(L - U)^2 = 206.4 against K1 = 211.7 and called formal analysis
    unnecessary, taking U as the 30 m run. The anchors are then
    sqrt(30^2 + 6.1^2) = 30.614 m apart, which gives at least 255.1 and fails.
    """
    r = screen(leg_lengths_m=[6.1], material=dict(MATERIAL, edition_confirmed_f=1.0))
    assert r["eq16_value"] is None
    assert r["eq16_assessed"] is False
    assert r["formal_stress_analysis_required"] is True
    assert any("anchor line" in w for w in r["warnings"])
    # The displacement-stress check itself still stands and passes here.
    assert r["flexibility_ok"] is True
    assert r["leg_bending_stress_mpa"] == pytest.approx(125.916487776, abs=1e-6)


def test_two_unequal_legs_also_withhold_the_exemption():
    r = screen(leg_lengths_m=[3.0, 4.5], material=dict(MATERIAL, edition_confirmed_f=1.0))
    assert r["eq16_assessed"] is False
    assert r["eq16_value"] is None
    assert r["formal_stress_analysis_required"] is True


def test_a_symmetric_loop_keeps_the_eq16_exemption():
    # Two equal legs return the run to the anchor line, so U is the anchor spacing.
    k1 = 208000 * 207.0 / 203400.0
    r = screen(leg_lengths_m=[6.0, 6.0], material=dict(MATERIAL, edition_confirmed_f=1.0))
    assert r["eq16_assessed"] is True
    assert r["eq16_value"] == pytest.approx(D * 45.63 / 144.0, abs=1e-9)
    assert r["eq16_limit"] == pytest.approx(k1, abs=1e-9)
    assert r["formal_stress_analysis_required"] is False


def test_assumed_factor_cannot_exempt_a_high_cycle_loop():
    args = dict(cycles=100000, cycle_edition=2020, leg_lengths_m=[4.7, 4.7])
    r = screen(**args)
    assert r["stress_range_factor_f"] == pytest.approx(0.60)
    assert r["leg_bending_stress_mpa"] == pytest.approx(106.05, abs=0.01)
    assert r["formal_stress_analysis_required"] is True
    assert any("assumed" in w for w in r["warnings"])
    # Illustrative f from the 2022 comparison in docs/domains/fatigue/
    # asmeb31.3_stress_range_factor2022vs.2020.jpg, supplied for this case only.
    checked = screen(**args, material=dict(MATERIAL, edition_confirmed_f=0.43))
    assert checked["allowable_displacement_stress_range_mpa"] == pytest.approx(0.43 * 207)
    assert checked["flexibility_ok"] is False
    assert checked["formal_stress_analysis_required"] is True


@pytest.mark.parametrize("factor", [True, 0, 1.01, math.nan])
def test_invalid_confirmed_factor_cannot_authorize_exemption(factor):
    with pytest.raises((TypeError, ValueError), match="edition_confirmed_f"):
        screen(material=dict(MATERIAL, edition_confirmed_f=factor))


def test_displacement_cap_does_not_change_pressure_allowable():
    mat = dict(MATERIAL, allowable_stress_hot_mpa=150, allowable_stress_cold_mpa=165,
               edition_confirmed_f=1.0)
    r = screen(cycles=7776, material=mat, leg_lengths_m=[3.2, 3.2])
    assert r["pressure_thickness_mm"] == pytest.approx(4 * D / (2 * (150 + 4 * 0.4)))
    assert r["allowable_displacement_stress_range_mpa"] == pytest.approx(1.5 * 138)
    assert r["leg_bending_stress_mpa"] == pytest.approx(228.78, abs=0.01)
    assert r["flexibility_ok"] is False
    assert r["formal_stress_analysis_required"] is True


@pytest.mark.parametrize("wall,y,limit", [(12, 0.4, "D/6"), (11.5, 0.7, "0.385")])
def test_unestablished_mawp_at_inverse_limits(wall, y, limit):
    # Available wall 10.000 mm = D/6, or 9.5625 mm giving P/(SE) > 0.385.
    r = screen(outside_diameter_mm=60, wall_thickness_mm=wall,
               corrosion_allowance_mm=0.5, material=dict(MATERIAL, y=y))
    assert r["wall_ok"] is True
    assert r["mawp_barg"] is None
    assert any("MAWP" in w and limit in w for w in r["warnings"])


def test_cooling_contracts_with_the_same_stress_and_force_magnitudes():
    cold, hot = screen(design_temp_c=-10), screen(design_temp_c=50)
    assert cold["thermal_growth_mm"] == pytest.approx(-10.53)
    for key in ("leg_bending_stress_mpa", "anchor_force_kn", "fully_restrained_force_kn",
                "required_leg_length_m", "eq16_value"):
        assert cold[key] == pytest.approx(hot[key])
        assert cold[key] > 0


def test_no_legs_at_zero_growth_cannot_exempt_a_straight_run():
    r = screen(leg_lengths_m=[], design_temp_c=20, material=dict(MATERIAL, edition_confirmed_f=1.0))
    assert r["eq16_value"] is None
    assert r["eq16_assessed"] is False
    assert r["formal_stress_analysis_required"] is True


@pytest.mark.parametrize("design_temp_c", [20, 150])
def test_straight_run_has_no_eq16_denominator(design_temp_c):
    r = screen(leg_lengths_m=[], design_temp_c=design_temp_c)
    assert r["eq16_value"] is None
    assert not r["eq16_assessed"]
    assert r["formal_stress_analysis_required"]


@pytest.mark.parametrize("legs", [[3, 6, 3], [6, 6, 6, 6]])
def test_returning_runs_outside_the_assumed_loop(legs):
    assert sum(legs[::2]) == sum(legs[1::2])
    r = screen(leg_lengths_m=legs)
    assert not r["eq16_assessed"]
    assert r["formal_stress_analysis_required"]
    assert any("assumed symmetric two-leg loop" in w for w in r["warnings"])


def test_eq16_source_is_identified_as_assumed():
    refs = screen()["method_references"]
    assert any("319.4.1(c)" in ref and "assumed" in ref and "U" in ref for ref in refs)


def test_2022_high_cycle_stress_decision():
    # Paulin Research, ASME B31 Piping Updates for Stress Range Factors.
    mat = dict(MATERIAL, allowable_stress_hot_mpa=120, allowable_stress_cold_mpa=120,
               elastic_modulus_mpa=200000, expansion_coefficient_per_c=1e-5)
    r = screen(cycles=100000, material=mat, outside_diameter_mm=100, wall_thickness_mm=5,
               anchor_spacing_m=30, design_temp_c=120, install_temp_c=20, leg_lengths_m=[3, 3])
    assert r["leg_bending_stress_mpa"] == pytest.approx(100)
    assert r["allowable_displacement_stress_range_mpa"] == pytest.approx(180 * 20 * 100000**-0.333)
    assert not r["flexibility_ok"]


def test_2022_factor_floor_and_stress_decision():
    # Charles Becht, Changes to f Factor in the 2022 Edition of ASME B31.3.
    # (20 / 0.15) ** (1 / 0.333) = 2,405,455.944... cycles.
    assert stress_range_factor(2_405_456) == 0.15
    assert stress_range_factor(2_405_455) == pytest.approx(0.150000019607, abs=1e-12)
    assert stress_range_factor(10_000_000, edition=2020) > 0.15
    mat = dict(MATERIAL, allowable_stress_hot_mpa=120, allowable_stress_cold_mpa=120,
               elastic_modulus_mpa=200000, expansion_coefficient_per_c=1e-5)
    r = screen(cycles=np.int32(10_000_000), cycle_edition=np.int32(2022), material=mat,
               outside_diameter_mm=100, wall_thickness_mm=6, anchor_spacing_m=30,
               design_temp_c=120, install_temp_c=20, leg_lengths_m=[6, 6])
    # 30 mm growth split over two equal legs, 3 E D (15 mm) / (6000 mm)^2.
    assert r["leg_bending_stress_mpa"] == pytest.approx(25)
    assert r["allowable_displacement_stress_range_mpa"] == pytest.approx(27)
    assert r["flexibility_ok"]
    assert r["formal_stress_analysis_required"]


def test_cycle_curve_refuses_invalid_scalars():
    for bad in (None, True, np.bool_(True), np.ma.masked, np.nan, np.inf, "bad",
                np.timedelta64(2022, "D"), np.datetime64("2022-01-01"), 2022+0j):
        with pytest.raises((TypeError, ValueError)):
            stress_range_factor(bad)
        with pytest.raises((TypeError, ValueError)):
            stress_range_factor(100, edition=bad)
        with pytest.raises((TypeError, ValueError)):
            screen(cycles=bad)


def test_screen_refuses_time_values_in_dimensions_and_material():
    ticks = np.timedelta64(3, "D")
    for key in ("outside_diameter_mm", "wall_thickness_mm", "design_pressure_barg",
                "design_temp_c", "install_temp_c", "anchor_spacing_m",
                "corrosion_allowance_mm", "mill_tolerance_fraction"):
        with pytest.raises((TypeError, ValueError), match=key):
            screen(**{key: ticks})
    for key in (*MATERIAL, "edition_confirmed_f"):
        with pytest.raises((TypeError, ValueError), match=key):
            screen(material={**MATERIAL, key: ticks})
    for lengths in ([3, ticks], [3, np.ma.masked], [3, np.bool_(True)], [[3], [3]]):
        with pytest.raises((TypeError, ValueError), match="leg_lengths_m"):
            screen(leg_lengths_m=lengths)
