# ABOUTME: Tests for the production casing design-check layer (casing_design).
# ABOUTME: Golden numbers from Hansen (Devon) EPA HF workshop 2011 + NACE MR0175.
"""Tests for :mod:`digitalmodel.well.tubulars.casing_design`.

Golden values come from the source presentation (Hansen, Devon Energy, EPA
Hydraulic Fracturing Technical Workshop Session 2, 2011): the 5-1/2" 23# P110
Barlow worked example (14,520 psi after API rounding), the operator minimum
design factors, and the NACE MR0175 sour-service thresholds and grade
temperature windows.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.well.tubulars.casing import Casing as _Casing, casing as build_casing
from digitalmodel.well.tubulars.casing_design import (
    CONNECTION_CLASSES,
    DesignFactors,
    PPG_TO_PSI_PER_FT,
    PressureProfile,
    ProductionCasingWell,
    api_round_force_lbf,
    api_round_pressure_psi,
    axial_load_profile,
    ballooning_tension_delta_lbf,
    buoyancy_factor,
    burst_external_profile,
    check_burst,
    check_collapse,
    check_production_casing,
    check_tension,
    check_triaxial,
    connection_class,
    cooling_tension_delta_lbf,
    fluid_column_profile,
    full_evacuation_internal_profile,
    grade_sour_ok,
    h2s_partial_pressure_psia,
    injection_internal_profile,
    max_frac_surface_pressure,
    shut_in_tubing_pressure,
    sour_service_screen,
    tubing_leak_internal_profile,
)


@pytest.fixture
def p110_55_23() -> _Casing:
    """The presentation's worked-example product: 5-1/2\" 23# P110."""
    return build_casing("P110", od_in=5.5, weight_ppf=23.0)


# ---------------------------------------------------------------------------
# Golden worked example + API rounding
# ---------------------------------------------------------------------------
class TestGoldenBarlow:
    def test_worked_example_wall_and_id(self, p110_55_23):
        # ID 4.67" -> wall (5.500 - 4.670)/2 = 0.415"
        assert p110_55_23.wt_in == pytest.approx(0.415)
        assert p110_55_23.id_in == pytest.approx(4.67)

    def test_barlow_burst_rounds_to_14520_psi(self, p110_55_23):
        # P = 0.875 * (2 * 110,000 * 0.415) / 5.5 = 14,525 -> 14,520 psi
        assert p110_55_23.burst_psi == pytest.approx(14525.0, abs=1.0)
        assert api_round_pressure_psi(p110_55_23.burst_psi) == 14520.0

    def test_api_rounding_conventions(self):
        assert api_round_pressure_psi(14525.4) == 14530.0
        assert api_round_pressure_psi(14524.9) == 14520.0
        assert api_round_force_lbf(830_499.0) == 830_000.0
        assert api_round_force_lbf(830_501.0) == 831_000.0


# ---------------------------------------------------------------------------
# Pressure profiles
# ---------------------------------------------------------------------------
class TestProfiles:
    def test_fluid_column_gradient(self):
        p = fluid_column_profile(10.0, 10_000.0)
        assert float(p.at(0.0)) == 0.0
        assert float(p.at(10_000.0)) == pytest.approx(
            PPG_TO_PSI_PER_FT * 10.0 * 10_000.0)

    def test_sitp_is_reservoir_minus_gas_column(self):
        sitp = shut_in_tubing_pressure(9_000.0, 12_000.0,
                                       gas_gradient_psi_ft=0.1)
        assert sitp == pytest.approx(9_000.0 - 1_200.0)

    def test_tubing_leak_puts_sitp_on_packer_fluid(self):
        prof = tubing_leak_internal_profile(
            reservoir_pressure_psi=9_000.0, reservoir_depth_ft=12_000.0,
            packer_fluid_ppg=9.0, td_ft=12_000.0, gas_gradient_psi_ft=0.1)
        sitp = 9_000.0 - 1_200.0
        assert float(prof.at(0.0)) == pytest.approx(sitp)
        assert float(prof.at(12_000.0)) == pytest.approx(
            sitp + 0.052 * 9.0 * 12_000.0)

    def test_injection_profile_is_surface_plus_gradient(self):
        prof = injection_internal_profile(8_000.0, 8.6, 10_000.0)
        assert float(prof.at(0.0)) == 8_000.0
        assert float(prof.at(10_000.0)) == pytest.approx(
            8_000.0 + 0.052 * 8.6 * 10_000.0)

    def test_burst_external_three_segments(self):
        prof = burst_external_profile(mud_ppg=10.0, toc_ft=4_000.0,
                                      outer_shoe_ft=8_000.0, td_ft=12_000.0,
                                      mix_water_ppg=8.4, pore_ppg=9.0)
        p_toc = 0.052 * 10.0 * 4_000.0
        p_shoe = p_toc + 0.052 * 8.4 * 4_000.0
        p_td = p_shoe + 0.052 * 9.0 * 4_000.0
        assert float(prof.at(4_000.0)) == pytest.approx(p_toc)
        assert float(prof.at(8_000.0)) == pytest.approx(p_shoe)
        assert float(prof.at(12_000.0)) == pytest.approx(p_td)

    def test_burst_external_rejects_bad_ordering(self):
        with pytest.raises(ValueError):
            burst_external_profile(10.0, toc_ft=9_000.0, outer_shoe_ft=8_000.0,
                                   td_ft=12_000.0)

    def test_profile_validation(self):
        with pytest.raises(ValueError):
            PressureProfile((0.0,), (0.0,))
        with pytest.raises(ValueError):
            PressureProfile((0.0, 100.0), (0.0,))
        with pytest.raises(ValueError):
            PressureProfile((100.0, 0.0), (0.0, 0.0))


# ---------------------------------------------------------------------------
# Design factors
# ---------------------------------------------------------------------------
class TestDesignFactors:
    def test_published_operator_minimums(self):
        df = DesignFactors()
        assert df.burst == 1.25
        assert df.collapse == 1.1
        assert df.tension == 1.4
        assert df.compression == 1.2
        assert df.triaxial == 1.25

    def test_burst_relaxes_below_sicp_threshold(self):
        df = DesignFactors()
        assert df.burst_for_sicp(4_999.0) == 1.1
        assert df.burst_for_sicp(5_000.0) == 1.25


# ---------------------------------------------------------------------------
# Mode checks
# ---------------------------------------------------------------------------
class TestBurstCheck:
    def test_burst_check_governing_depth_surface_for_gas(self, p110_55_23):
        # Tubing leak with light packer fluid vs heavier backup: the net
        # differential is greatest at surface.
        td = 12_000.0
        internal = tubing_leak_internal_profile(9_000.0, td, 8.6, td)
        external = burst_external_profile(10.0, 4_000.0, 8_000.0, td)
        res = check_burst(p110_55_23, internal, external, td)
        assert res.mode == "burst"
        assert res.rating == 14_520.0
        assert res.governing_depth_ft == 0.0
        assert res.max_load == pytest.approx(float(internal.at(0.0)))
        assert res.min_design_factor == pytest.approx(
            14_520.0 / float(internal.at(0.0)))
        assert res.passes

    def test_burst_check_uses_relaxed_df_for_low_sicp(self, p110_55_23):
        td = 10_000.0
        internal = fluid_column_profile(9.0, td, surface_pressure_psi=4_000.0)
        external = fluid_column_profile(9.0, td)
        res = check_burst(p110_55_23, internal, external, td, sicp_psi=4_000.0)
        assert res.required_design_factor == 1.1

    def test_burst_check_no_load_is_infinite_df(self, p110_55_23):
        td = 10_000.0
        internal = fluid_column_profile(8.6, td)
        external = fluid_column_profile(10.0, td)
        res = check_burst(p110_55_23, internal, external, td)
        assert math.isinf(res.min_design_factor)
        assert res.passes


class TestCollapseCheck:
    def test_full_evacuation_governs_at_shoe(self, p110_55_23):
        td = 10_000.0
        external = fluid_column_profile(10.0, td)
        res = check_collapse(p110_55_23, external, td)
        assert res.mode == "collapse"
        assert res.governing_depth_ft == td
        assert res.max_load == pytest.approx(0.052 * 10.0 * td)
        expected_df = res.rating / (0.052 * 10.0 * td)
        assert res.min_design_factor == pytest.approx(expected_df)

    def test_collapse_rating_is_api_rounded(self, p110_55_23):
        td = 1_000.0
        external = fluid_column_profile(9.0, td)
        res = check_collapse(p110_55_23, external, td)
        assert res.rating == api_round_pressure_psi(p110_55_23.collapse_psi)
        assert res.rating % 10.0 == 0.0


class TestTensionCheck:
    def test_buoyancy_factor(self):
        assert buoyancy_factor(0.0) == 1.0
        assert buoyancy_factor(10.0) == pytest.approx(1.0 - 10.0 / 65.4)

    def test_axial_profile_max_at_surface(self):
        z, f = axial_load_profile(23.0, 12_000.0, 10.0)
        assert f[0] == pytest.approx(
            23.0 * 12_000.0 * buoyancy_factor(10.0))
        assert f[-1] == pytest.approx(0.0)

    def test_tension_check(self, p110_55_23):
        res = check_tension(p110_55_23, 23.0, 12_000.0, 10.0)
        assert res.mode == "tension"
        assert res.governing_depth_ft == 0.0
        assert res.rating == api_round_force_lbf(p110_55_23.body_yield_lbf)
        assert res.required_design_factor == 1.4
        assert res.passes  # 23# P110 body yield >> buoyed string weight

    def test_frac_adders_reduce_margin(self, p110_55_23):
        base = check_tension(p110_55_23, 23.0, 12_000.0, 10.0)
        loaded = check_tension(p110_55_23, 23.0, 12_000.0, 10.0,
                               extra_tension_lbf=200_000.0)
        assert loaded.min_design_factor < base.min_design_factor

    def test_ballooning_adder_positive_and_scales(self, p110_55_23):
        d1 = ballooning_tension_delta_lbf(1_000.0, p110_55_23)
        d2 = ballooning_tension_delta_lbf(2_000.0, p110_55_23)
        a_i = math.pi / 4.0 * 4.67 ** 2
        assert d1 == pytest.approx(2.0 * 0.30 * 1_000.0 * a_i)
        assert d2 == pytest.approx(2.0 * d1)

    def test_cooling_adder_matches_thermal_formula(self, p110_55_23):
        dt = 50.0
        expected = 30.0e6 * 6.9e-6 * dt * p110_55_23.metal_area_in2
        assert cooling_tension_delta_lbf(dt, p110_55_23) == pytest.approx(
            expected)


class TestTriaxialCheck:
    def test_triaxial_df_positive_and_mode_labelled(self, p110_55_23):
        td = 12_000.0
        internal = tubing_leak_internal_profile(9_000.0, td, 8.6, td)
        external = burst_external_profile(10.0, 4_000.0, 8_000.0, td)
        res = check_triaxial(p110_55_23, internal, external, 23.0, td, 10.0)
        assert res.mode == "triaxial"
        assert res.rating == 110_000.0
        assert 0.0 < res.max_load < 110_000.0
        assert res.min_design_factor > 1.0
        assert res.required_design_factor == 1.25


# ---------------------------------------------------------------------------
# Frac surface pressure
# ---------------------------------------------------------------------------
class TestMaxFracSurfacePressure:
    def test_round_trip_at_limit_df(self, p110_55_23):
        td = 10_000.0
        external = burst_external_profile(10.0, 3_000.0, 7_000.0, td)
        p_max = max_frac_surface_pressure(p110_55_23, 8.6, external, td)
        # Applying exactly p_max must give a burst DF equal to the minimum.
        internal = injection_internal_profile(p_max, 8.6, td)
        res = check_burst(p110_55_23, internal, external, td)
        assert res.min_design_factor == pytest.approx(1.25, rel=1e-6)

    def test_higher_df_means_lower_allowable(self, p110_55_23):
        td = 10_000.0
        external = burst_external_profile(10.0, 3_000.0, 7_000.0, td)
        p_125 = max_frac_surface_pressure(p110_55_23, 8.6, external, td,
                                          design_factor=1.25)
        p_110 = max_frac_surface_pressure(p110_55_23, 8.6, external, td,
                                          design_factor=1.10)
        assert p_110 > p_125


# ---------------------------------------------------------------------------
# Sour service (NACE MR0175 / ISO 15156)
# ---------------------------------------------------------------------------
class TestSourService:
    def test_partial_pressure_formula(self):
        # 100 ppm at 10,000 psia -> 1.0 psia
        assert h2s_partial_pressure_psia(100.0, 10_000.0) == pytest.approx(1.0)

    def test_sour_when_both_thresholds_exceeded(self):
        res = sour_service_screen(100.0, 10_000.0, "gas")
        assert res.is_sour

    def test_not_sour_below_partial_pressure_threshold(self):
        # 1 ppm at 1,000 psia -> 0.001 psia < 0.05 psia
        res = sour_service_screen(1.0, 1_000.0, "gas")
        assert not res.is_sour

    def test_not_sour_below_total_pressure_gas(self):
        # Very high ppm but only 60 psia total (< 65 psia gas threshold).
        res = sour_service_screen(10_000.0, 60.0, "gas")
        assert not res.is_sour

    def test_gas_at_exactly_65_psia_is_sour_6050(self):
        # MR0175-97 cl. 1.3.1.1: gas at 65 psia total *or greater* is in
        # scope.  10,000 ppm at 65 psia -> pH2S 0.65 psia > 0.05 psia.
        res = sour_service_screen(10_000.0, 65.0, "gas")
        assert res.h2s_partial_psia == pytest.approx(0.65)
        assert res.is_sour

    def test_gas_boundary_accepts_numpy_types_6050(self):
        np = pytest.importorskip("numpy")
        assert sour_service_screen(np.int32(10_000), np.int32(65), "gas").is_sour
        assert sour_service_screen(np.float64(10_000.0), np.float64(65.0),
                                   "gas").is_sour

    def test_gas_just_below_65_psia_not_sour_6050(self):
        assert not sour_service_screen(10_000.0, 64.999, "gas").is_sour

    def test_oil_at_exactly_265_psia_exempt_only_when_qualified_6050(self):
        # MR0175-97 cl. 1.3.1.2 sour-crude exemption: total <= 265 psia,
        # pH2S <= 10 psia, H2S <= 15 mol %, GOR <= 5,000 scf/bbl, all at once.
        # 10,000 ppm at 265 psia -> pH2S 2.65 psia; GOR 1,000 -> exempt.
        res = sour_service_screen(10_000.0, 265.0, "oil",
                                  gas_oil_ratio_scf_bbl=1_000.0,
                                  sour_crude_service_confirmed=True)
        assert res.h2s_partial_psia == pytest.approx(2.65)
        assert not res.is_sour
        assert not res.review_required
        assert not res.exemption_provisional
        assert "P110" in res.acceptable_grades
        # 265.001 psia exceeds the 265 psia cap: 2.65001 psia > 0.05 -> sour.
        assert sour_service_screen(10_000.0, 265.001, "oil",
                                   gas_oil_ratio_scf_bbl=1_000.0).is_sour

    def test_oil_265_psia_with_13p25_psia_h2s_is_sour_review2(self):
        # Second reader's counterexample: 5 mol % H2S at 265 psia ->
        # 0.05 * 265 = 13.25 psia > 10 psia cap, so no exemption.
        r = sour_service_screen(50_000.0, 265.0, "oil", service_temp_f=100.0)
        assert r.h2s_partial_psia == pytest.approx(13.25)
        assert r.is_sour
        assert "P110" not in r.acceptable_grades   # P110 needs >= 175 degF
        assert "L80" in r.acceptable_grades
        # Same answer whatever the GOR.
        for gor in (100.0, 5_000.0, 6_000.0):
            assert sour_service_screen(50_000.0, 265.0, "oil",
                                       gas_oil_ratio_scf_bbl=gor).is_sour

    def test_oil_ph2s_cap_is_inclusive_at_10_psia_review2(self):
        # 40,000 ppm at 250 psia -> 40,000 * 250 / 1e6 = 10.0 psia exactly.
        ok = sour_service_screen(40_000.0, 250.0, "oil",
                                 gas_oil_ratio_scf_bbl=1_000.0)
        assert ok.h2s_partial_psia == 10.0
        assert not ok.is_sour
        # 40,001 ppm -> 10.00025 psia > 10 -> sour.
        assert sour_service_screen(40_001.0, 250.0, "oil",
                                   gas_oil_ratio_scf_bbl=1_000.0).is_sour

    def test_oil_h2s_fraction_cap_15_mol_pct_review2(self):
        # 150,000 ppm (15 mol %) at 50 psia -> 7.5 psia: exempt.
        assert not sour_service_screen(150_000.0, 50.0, "oil",
                                       gas_oil_ratio_scf_bbl=1_000.0).is_sour
        # 200,000 ppm (20 mol %) at 40 psia -> 8.0 psia <= 10, but 20 % > 15 %.
        assert sour_service_screen(200_000.0, 40.0, "oil",
                                   gas_oil_ratio_scf_bbl=1_000.0).is_sour

    def test_oil_high_gor_uses_gas_criteria_review2(self):
        # GOR 5,000 exempt; above it the system is screened as sour gas:
        # 10,000 ppm at 200 psia -> 2.0 psia > 0.05 and 200 >= 65 -> sour.
        assert not sour_service_screen(10_000.0, 200.0, "oil",
                                       gas_oil_ratio_scf_bbl=5_000.0).is_sour
        assert sour_service_screen(10_000.0, 200.0, "oil",
                                   gas_oil_ratio_scf_bbl=5_000.001).is_sour
        # Below 65 psia the gas criteria do not apply: 60 psia -> not sour.
        assert not sour_service_screen(10_000.0, 60.0, "oil",
                                       gas_oil_ratio_scf_bbl=6_000.0).is_sour

    def test_oil_without_gor_is_restricted_and_flagged_review2(self):
        # Exemption not established without the GOR: apply the stricter of
        # the two figures and flag the case for review.
        r = sour_service_screen(10_000.0, 265.0, "oil", service_temp_f=100.0)
        assert r.is_sour
        assert r.review_required
        assert "P110" not in r.acceptable_grades
        assert any("gas_oil_ratio" in n for n in r.notes)
        # Below the 0.05 psia threshold no GOR is needed: 1 ppm at 200 psia.
        low = sour_service_screen(1.0, 200.0, "oil")
        assert not low.is_sour and not low.review_required

    def test_oil_numerical_exemption_is_provisional_review3(self):
        # Second reader, round 3: a new wet crude system, no service history.
        # 10,000 * 265 / 1e6 = 2.65 psia; all four numbers within limits.
        r = sour_service_screen(10_000, 265, "oil", 100, 1_000)
        assert r.h2s_partial_psia == pytest.approx(2.65)
        assert not r.is_sour
        assert r.exemption_provisional
        assert r.review_required
        assert any("ordinary equipment" in n for n in r.notes)
        # Unrestricted grades withheld: at 100 degF P110/N80 (175) drop out.
        assert "P110" not in r.acceptable_grades
        assert "N80" not in r.acceptable_grades
        assert "L80" in r.acceptable_grades
        # Without a temperature only the all-temperature grades remain.
        r0 = sour_service_screen(10_000, 265, "oil", None, 1_000)
        assert "P110" not in r0.acceptable_grades and "L80" in r0.acceptable_grades

    def test_provisional_not_raised_when_no_exemption_needed_review3(self):
        # pH2S <= 0.05: 1 ppm * 200 / 1e6 = 0.0002 psia.  No restriction.
        r = sour_service_screen(1.0, 200.0, "oil", gas_oil_ratio_scf_bbl=1_000.0)
        assert not r.exemption_provisional and "P110" in r.acceptable_grades
        # GOR 6,000 > 5,000 at 60 psia: gas criteria, 60 < 65, not sour and
        # no exemption relied on.
        r = sour_service_screen(10_000.0, 60.0, "oil",
                                gas_oil_ratio_scf_bbl=6_000.0)
        assert not r.is_sour and not r.exemption_provisional
        # Gas wells never use the crude exemption.
        assert not sour_service_screen(10_000.0, 60.0, "gas").exemption_provisional
        # NumPy int32 inputs reach the same provisional result.
        np = pytest.importorskip("numpy")
        r = sour_service_screen(np.int32(10_000), np.int32(265), "oil",
                                np.int32(100), np.int32(1_000))
        assert r.exemption_provisional and "P110" not in r.acceptable_grades

    def test_reference_is_legacy_not_iso_review3(self):
        ref = sour_service_screen(100.0, 10_000.0, "gas").reference
        assert ref.startswith("NACE MR0175-97") and "legacy" in ref
        assert "not an ISO 15156" in ref

    @pytest.mark.parametrize("gor", [math.nan, math.inf, -1.0])
    def test_oil_bad_gor_refused_review2(self, gor):
        with pytest.raises(ValueError):
            sour_service_screen(10_000.0, 200.0, "oil",
                                gas_oil_ratio_scf_bbl=gor)

    def test_oil_numpy_gor_accepted_review2(self):
        np = pytest.importorskip("numpy")
        assert not sour_service_screen(
            np.int32(10_000), np.int32(265), "oil",
            gas_oil_ratio_scf_bbl=np.int32(1_000)).is_sour

    def test_partial_pressure_no_int32_overflow_review2(self):
        np = pytest.importorskip("numpy")
        # 100,000 * 30,000 = 3e9 overflows int32 (max 2,147,483,647);
        # the answer must be 3e9 / 1e6 = 3,000 psia.
        assert h2s_partial_pressure_psia(np.int32(100_000),
                                         np.int32(30_000)) == 3_000.0

    def test_partial_pressure_at_exactly_0p05_not_sour_6050(self):
        # "greater than 0.05 psia": 500 ppm at 100 psia -> exactly 0.05 psia.
        assert not sour_service_screen(500.0, 100.0, "gas").is_sour

    @pytest.mark.parametrize("args", [(math.nan, 65.0), (10_000.0, math.nan)])
    def test_nan_inputs_refused_6050(self, args):
        with pytest.raises(ValueError):
            sour_service_screen(*args, "gas")

    def test_oil_total_pressure_threshold_is_265(self):
        # Qualified oil (GOR given): 2.0 psia pH2S <= 10, 1 mol % <= 15.
        res_oil = sour_service_screen(10_000.0, 200.0, "oil",
                                      gas_oil_ratio_scf_bbl=1_000.0)
        res_gas = sour_service_screen(10_000.0, 200.0, "gas")
        assert not res_oil.is_sour
        assert res_gas.is_sour

    def test_grade_temperature_windows(self):
        # All-temperature grades.
        for g in ("H40", "J55", "K55", "M65", "L80", "C90", "T95"):
            assert grade_sour_ok(g, 40.0)
        # 150F window.
        assert not grade_sour_ok("C95", 149.0)
        assert grade_sour_ok("C95", 150.0)
        assert grade_sour_ok("N80Q", 150.0)
        # 175F window.
        assert not grade_sour_ok("P110", 174.0)
        assert grade_sour_ok("P110", 175.0)
        assert not grade_sour_ok("N80", 150.0)
        # Q125: the 225F entry covers only Q&T Cr-Mo types 1 and 2 (max
        # yield 150 ksi).  The catalog has no type, so it is never admitted.
        assert not grade_sour_ok("Q125", 200.0)
        assert not grade_sour_ok("Q125", 225.0)
        assert not grade_sour_ok("Q125", 400.0)

    def test_sour_screen_filters_grades_by_temperature(self):
        res = sour_service_screen(100.0, 10_000.0, "gas", service_temp_f=80.0)
        assert res.is_sour
        assert "P110" not in res.acceptable_grades
        assert "L80" in res.acceptable_grades
        hot = sour_service_screen(100.0, 10_000.0, "gas", service_temp_f=250.0)
        assert "P110" in hot.acceptable_grades
        assert "Q125" not in hot.acceptable_grades

    def test_unknown_grade_raises(self):
        with pytest.raises(KeyError):
            grade_sour_ok("X999", 100.0)


class TestSourScreenReview4:
    """Second reader, round 4: confirmation type, Q125 type, 0 sentinel."""

    @pytest.mark.parametrize("bad", ["false", "true", "False", 1, 0, 1.0,
                                     "yes", [True]])
    def test_non_boolean_confirmation_is_rejected(self, bad):
        # bool("false") is True: a quoted value must not confirm service.
        with pytest.raises(TypeError):
            sour_service_screen(10_000.0, 265.0, "oil", 100.0, 1_000.0,
                                sour_crude_service_confirmed=bad)

    def test_only_boolean_true_confirms_service(self):
        np = pytest.importorskip("numpy")
        for yes in (True, np.bool_(True)):
            r = sour_service_screen(10_000.0, 265.0, "oil", 100.0, 1_000.0,
                                    sour_crude_service_confirmed=yes)
            assert not r.exemption_provisional and not r.review_required
            assert "N80" in r.acceptable_grades
        for no in (False, np.bool_(False), None):
            r = sour_service_screen(10_000.0, 265.0, "oil", 100.0, 1_000.0,
                                    sour_crude_service_confirmed=no)
            assert r.exemption_provisional and r.review_required
            assert "N80" not in r.acceptable_grades

    @pytest.mark.parametrize("temp", [225.0, 250.0, 400.0])
    def test_q125_withheld_pending_type_qualification(self, temp):
        # 100 ppm * 8,500 / 1e6 = 0.85 psia > 0.05 at >= 65 psia: sour gas.
        r = sour_service_screen(100.0, 8_500.0, "gas", service_temp_f=temp)
        assert r.is_sour
        assert "Q125" not in r.acceptable_grades
        assert "P110" in r.acceptable_grades       # 175 F window met
        assert r.review_required
        assert any("Q125" in n for n in r.notes)

    def test_q125_note_only_when_temperature_window_met(self):
        r = sour_service_screen(100.0, 8_500.0, "gas", service_temp_f=180.0)
        assert not r.review_required
        assert not any("Q125" in n for n in r.notes)

    def test_q125_unrestricted_when_not_sour(self):
        # 1 ppm * 200 / 1e6 = 0.0002 psia <= 0.05: no SSC restriction.
        r = sour_service_screen(1.0, 200.0, "gas", service_temp_f=250.0)
        assert "Q125" in r.acceptable_grades and not r.review_required

    @pytest.mark.parametrize("temp", [0.0, -1.0, -40.0, -459.0])
    def test_all_temperature_grades_below_0f(self, temp):
        # 10,000 ppm * 65 / 1e6 = 0.65 psia > 0.05 at 65 psia: sour gas.
        r = sour_service_screen(10_000.0, 65.0, "gas", service_temp_f=temp)
        assert r.is_sour
        for g in ("H40", "J55", "K55", "M65", "L80", "C90", "T95"):
            assert g in r.acceptable_grades
            assert grade_sour_ok(g, temp)
        for g in ("N80Q", "C95", "N80", "P110", "Q125"):
            assert g not in r.acceptable_grades
            assert not grade_sour_ok(g, temp)

    def test_numpy_integer_temperature(self):
        np = pytest.importorskip("numpy")
        r = sour_service_screen(np.int32(10_000), np.int32(65), "gas",
                                service_temp_f=np.int32(-1))
        assert "L80" in r.acceptable_grades
        assert grade_sour_ok("L80", np.int32(-1))
        assert grade_sour_ok("P110", np.int32(175))

    @pytest.mark.parametrize("bad", [float("nan"), float("inf"),
                                     float("-inf")])
    def test_non_finite_temperature_rejected(self, bad):
        with pytest.raises(ValueError):
            sour_service_screen(10_000.0, 65.0, "gas", service_temp_f=bad)
        with pytest.raises(ValueError):
            grade_sour_ok("L80", bad)


# ---------------------------------------------------------------------------
# Connections
# ---------------------------------------------------------------------------
class TestConnections:
    def test_classes_present(self):
        assert set(CONNECTION_CLASSES) == {"STC", "LTC", "BTC", "MTC", "IJ",
                                           "FJ"}

    def test_api_connections_ultimate_basis(self):
        for name in ("STC", "LTC", "BTC"):
            assert connection_class(name).strength_basis == "ultimate"
        for name in ("MTC", "IJ", "FJ"):
            assert connection_class(name).strength_basis == "yield"

    def test_efficiency_ordering(self, p110_55_23):
        # MTC = pipe body; IJ 70-80%; FJ 45-60% (source presentation).
        mtc = connection_class("MTC").joint_strength_lbf(p110_55_23)
        ij = connection_class("IJ").joint_strength_lbf(p110_55_23)
        fj = connection_class("FJ").joint_strength_lbf(p110_55_23)
        assert mtc == pytest.approx(p110_55_23.body_yield_lbf)
        assert ij == pytest.approx(0.70 * p110_55_23.body_yield_lbf)
        assert fj == pytest.approx(0.45 * p110_55_23.body_yield_lbf)
        assert mtc > ij > fj

    def test_thread_counts(self):
        assert connection_class("STC").threads_per_inch == 8
        assert connection_class("LTC").threads_per_inch == 8
        assert connection_class("BTC").threads_per_inch == 5

    def test_unknown_connection_raises(self):
        with pytest.raises(KeyError):
            connection_class("XYZ")


# ---------------------------------------------------------------------------
# Orchestrated check
# ---------------------------------------------------------------------------
class TestCheckProductionCasing:
    def test_full_check_modes_and_pass(self, p110_55_23):
        well = ProductionCasingWell(
            td_ft=12_000.0, mud_ppg=10.0, toc_ft=4_000.0,
            outer_shoe_ft=8_000.0, reservoir_pressure_psi=8_500.0,
            packer_fluid_ppg=9.0, frac_surface_pressure_psi=9_000.0,
            frac_fluid_ppg=8.6)
        results = check_production_casing(p110_55_23, 23.0, well)
        assert set(results) == {"burst", "collapse", "tension", "triaxial"}
        for mode, res in results.items():
            assert res.min_design_factor > 0.0, mode
        assert results["collapse"].governing_depth_ft == well.td_ft
        assert results["tension"].governing_depth_ft == 0.0

    def test_frac_case_can_govern_burst(self, p110_55_23):
        base = ProductionCasingWell(
            td_ft=12_000.0, mud_ppg=10.0, toc_ft=4_000.0,
            outer_shoe_ft=8_000.0, reservoir_pressure_psi=6_000.0,
            packer_fluid_ppg=9.0, frac_surface_pressure_psi=0.0)
        frac = ProductionCasingWell(
            td_ft=12_000.0, mud_ppg=10.0, toc_ft=4_000.0,
            outer_shoe_ft=8_000.0, reservoir_pressure_psi=6_000.0,
            packer_fluid_ppg=9.0, frac_surface_pressure_psi=11_000.0)
        df_base = check_production_casing(p110_55_23, 23.0, base)
        df_frac = check_production_casing(p110_55_23, 23.0, frac)
        assert (df_frac["burst"].min_design_factor
                < df_base["burst"].min_design_factor)

    def test_undersized_string_fails(self):
        weak = build_casing("J55", od_in=5.5, weight_ppf=14.0)
        well = ProductionCasingWell(
            td_ft=12_000.0, mud_ppg=10.0, toc_ft=4_000.0,
            outer_shoe_ft=8_000.0, reservoir_pressure_psi=9_500.0,
            packer_fluid_ppg=9.0, frac_surface_pressure_psi=9_000.0)
        results = check_production_casing(weak, 14.0, well)
        assert not results["burst"].passes


# ---------------------------------------------------------------------------
# Biaxial collapse derating under axial tension (API 5C3 reduced yield, #1311)
# ---------------------------------------------------------------------------
from digitalmodel.well.tubulars.casing_design import (  # noqa: E402
    collapse_pressure_under_tension,
    reduced_yield_under_tension,
)


class TestBiaxialCollapseDerating:
    def test_zero_and_compressive_tension_no_derating(self):
        assert reduced_yield_under_tension(110_000.0, 0.0) == 110_000.0
        assert reduced_yield_under_tension(110_000.0, -20_000.0) == 110_000.0

    def test_reduced_yield_golden_at_half_ratio(self):
        # sa/Yp = 0.5 -> sqrt(1 - 0.75*0.25) - 0.25 = 0.6513878...
        ypa = reduced_yield_under_tension(100_000.0, 50_000.0)
        assert ypa == pytest.approx(65_138.78, rel=1e-6)

    def test_yield_exhausted_at_and_beyond_ratio_one(self):
        assert reduced_yield_under_tension(100_000.0, 100_000.0) == 0.0
        assert reduced_yield_under_tension(100_000.0, 150_000.0) == 0.0
        p, regime = collapse_pressure_under_tension(5.5, 0.415, 100_000.0,
                                                    100_000.0)
        assert p == 0.0
        assert regime == "yield-exhausted"

    def test_zero_tension_reproduces_uniaxial_rating(self, p110_55_23):
        p, regime = collapse_pressure_under_tension(
            p110_55_23.od_in, p110_55_23.wt_in,
            p110_55_23.grade.min_yield_psi, 0.0)
        assert p == pytest.approx(p110_55_23.collapse_psi)
        assert regime == p110_55_23.collapse_regime

    def test_derating_is_monotonic_in_tension(self, p110_55_23):
        args = (p110_55_23.od_in, p110_55_23.wt_in,
                p110_55_23.grade.min_yield_psi)
        p0 = collapse_pressure_under_tension(*args, 0.0)[0]
        p1 = collapse_pressure_under_tension(*args, 20_000.0)[0]
        p2 = collapse_pressure_under_tension(*args, 60_000.0)[0]
        assert p0 > p1 > p2 > 0.0

    def test_check_collapse_with_tension_derates_df(self, p110_55_23):
        td = 12_000.0
        external = fluid_column_profile(10.0, td)
        base = check_collapse(p110_55_23, external, td)
        derated = check_collapse(p110_55_23, external, td, weight_ppf=23.0,
                                 mud_ppg_for_buoyancy=10.0)
        assert derated.min_design_factor <= base.min_design_factor
        assert "tension-derated" in derated.load_case
        # At TD the tension is zero, so the derated rating there equals the
        # uniaxial one; any DF reduction must come from shallower depths.
        assert derated.min_design_factor > 0.0

    def test_check_collapse_without_weight_unchanged(self, p110_55_23):
        td = 10_000.0
        external = fluid_column_profile(10.0, td)
        res = check_collapse(p110_55_23, external, td)
        assert res.rating == api_round_pressure_psi(p110_55_23.collapse_psi)
        assert res.governing_depth_ft == td
