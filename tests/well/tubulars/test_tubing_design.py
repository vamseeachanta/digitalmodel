# ABOUTME: Tests for the production tubing design-check layer (tubing_design)
# ABOUTME: and the API 5CT tubing catalog. Golden: 2-7/8" 6.5# N80 ratings.
"""Tests for :mod:`digitalmodel.well.tubulars.tubing_design` + tubing catalog.

Golden values are the published API ratings for 2-7/8" 6.5# N80 tubing
(API 5C3 / standard vendor tubing tables): internal yield (burst) 10,570 psi,
pipe-body yield 145,000 lbf, collapse ~11,160 psi (see the collapse test for
the 10-psi API-rounding delta).  Tubing dimensions per API 5CT.
"""
from __future__ import annotations

import math
from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.well.tubulars.casing import (
    TUBING_SIZES,
    Casing as _Casing,
    list_tubing_sizes,
    tubing as build_tubing,
    tubing_wall_for_size,
)
from digitalmodel.well.tubulars.casing_design import (
    DesignFactors,
    PPG_TO_PSI_PER_FT,
    PressureProfile,
    check_collapse,
    api_round_force_lbf,
    api_round_pressure_psi,
    shut_in_tubing_pressure,
)
from digitalmodel.well.tubulars.tubing_design import (
    TubingWell,
    check_production_tubing,
    packer_fluid_annulus_profile,
    shut_in_piston_force_lbf,
    shut_in_tubing_profile,
)


@pytest.fixture
def n80_278_65() -> _Casing:
    """The golden product: 2-7/8\" 6.5# N80 tubing."""
    return build_tubing("N80", od_in=2.875, weight_ppf=6.5)


# ---------------------------------------------------------------------------
# Tubing catalog (API 5CT)
# ---------------------------------------------------------------------------
class TestTubingCatalog:
    def test_published_api_5ct_walls(self):
        # API 5CT tubing dimension tables (wall in inches).
        assert TUBING_SIZES[(2.375, 4.70)] == 0.190   # ID 1.995"
        assert TUBING_SIZES[(2.375, 5.95)] == 0.254   # ID 1.867"
        assert TUBING_SIZES[(2.875, 6.50)] == 0.217   # ID 2.441"
        assert TUBING_SIZES[(2.875, 8.70)] == 0.308   # ID 2.259"
        assert TUBING_SIZES[(3.5, 9.30)] == 0.254     # ID 2.992"
        assert TUBING_SIZES[(3.5, 12.95)] == 0.375    # ID 2.750"
        assert TUBING_SIZES[(4.0, 11.00)] == 0.262    # ID 3.476"
        assert TUBING_SIZES[(4.5, 12.75)] == 0.271    # ID 3.958"

    def test_list_tubing_sizes_sorted_and_complete(self):
        sizes = list_tubing_sizes()
        assert sizes == sorted(TUBING_SIZES)
        assert len(sizes) == 8
        assert {od for od, _ in sizes} == {2.375, 2.875, 3.5, 4.0, 4.5}

    def test_wall_lookup_and_unknown_size_raises(self):
        assert tubing_wall_for_size(2.875, 6.5) == 0.217
        with pytest.raises(KeyError):
            tubing_wall_for_size(2.875, 99.0)

    def test_builder_returns_casing_product(self, n80_278_65):
        assert isinstance(n80_278_65, _Casing)
        assert n80_278_65.grade.name == "N80"
        assert n80_278_65.od_in == 2.875
        assert n80_278_65.weight_ppf == 6.5

    def test_builder_explicit_wall(self):
        t = build_tubing("L80", od_in=2.875, wt_in=0.217)
        assert t.wt_in == 0.217

    def test_builder_error_paths(self):
        with pytest.raises(ValueError):
            build_tubing("N80", od_in=2.875, weight_ppf=6.5, wt_in=0.217)
        with pytest.raises(ValueError):
            build_tubing("N80", od_in=2.875)
        with pytest.raises(KeyError):
            build_tubing("X999", od_in=2.875, weight_ppf=6.5)


# ---------------------------------------------------------------------------
# Golden published ratings: 2-7/8" 6.5# N80
# ---------------------------------------------------------------------------
class TestGoldenN80Tubing:
    def test_wall_and_id(self, n80_278_65):
        assert n80_278_65.wt_in == pytest.approx(0.217)
        assert n80_278_65.id_in == pytest.approx(2.441)

    def test_burst_rounds_to_published_10570_psi(self, n80_278_65):
        # Barlow: 0.875 * 2 * 80,000 * 0.217 / 2.875 = 10,567 psi
        assert n80_278_65.burst_psi == pytest.approx(10_566.96, abs=0.1)
        assert api_round_pressure_psi(n80_278_65.burst_psi) == 10_570.0

    def test_body_yield_rounds_to_published_145000_lbf(self, n80_278_65):
        # A = pi/4 * (2.875^2 - 2.441^2) = 1.812 in^2; * 80,000 = 144,962 lbf
        assert n80_278_65.body_yield_lbf == pytest.approx(144_962.1, abs=1.0)
        assert api_round_force_lbf(n80_278_65.body_yield_lbf) == 145_000.0

    def test_collapse_near_published_11160_psi(self, n80_278_65):
        # Published API rating is 11,160 psi.  The code's 4-regime API 5C3
        # collapse gives 11,165.0 psi (D/t = 13.25 falls in the YIELD regime,
        # boundary at 13.38 for 80 ksi), which API-rounds to 11,170 psi —
        # a 10 psi (0.09%) delta from the published table value, attributable
        # to rounding conventions in the legacy tables.  Assert the code's
        # own value and its closeness to the published number.
        assert n80_278_65.collapse_regime == "yield"
        assert n80_278_65.collapse_psi == pytest.approx(11_165.0, abs=0.1)
        assert api_round_pressure_psi(n80_278_65.collapse_psi) == 11_170.0
        assert n80_278_65.collapse_psi == pytest.approx(11_160.0, rel=0.01)


# ---------------------------------------------------------------------------
# Load-case profile builders
# ---------------------------------------------------------------------------
class TestProfileBuilders:
    def test_shut_in_tubing_profile_is_sitp_plus_gas_gradient(self):
        prof = shut_in_tubing_profile(3_200.0, 8_000.0,
                                      gas_gradient_psi_ft=0.1)
        assert float(prof.at(0.0)) == pytest.approx(3_200.0)
        assert float(prof.at(8_000.0)) == pytest.approx(3_200.0 + 800.0)
        assert "shut-in" in prof.label

    def test_shut_in_profile_rejects_nonpositive_td(self):
        with pytest.raises(ValueError):
            shut_in_tubing_profile(3_200.0, 0.0)

    def test_packer_fluid_annulus_gradient_and_surface_pressure(self):
        prof = packer_fluid_annulus_profile(9.0, 8_000.0,
                                            surface_pressure_psi=500.0)
        assert float(prof.at(0.0)) == pytest.approx(500.0)
        assert float(prof.at(8_000.0)) == pytest.approx(
            500.0 + PPG_TO_PSI_PER_FT * 9.0 * 8_000.0)
        assert prof.label == "packer-fluid annulus"


# ---------------------------------------------------------------------------
# Packer piston force
# ---------------------------------------------------------------------------
class TestPistonForce:
    def test_free_seal_piston_formula(self, n80_278_65):
        # F = (Ap - Ao) * P_ann - (Ap - Ai) * P_tbg
        bore = 3.25
        ap = math.pi / 4.0 * bore ** 2
        ai = math.pi / 4.0 * 2.441 ** 2
        ao = math.pi / 4.0 * 2.875 ** 2
        expected = (ap - ao) * 1_000.0 - (ap - ai) * 5_000.0
        got = shut_in_piston_force_lbf(bore, n80_278_65, 5_000.0, 1_000.0)
        assert got == pytest.approx(expected)

    def test_bore_equal_to_od_reduces_to_dp_on_wall_area(self, n80_278_65):
        # Ap = Ao -> F = -(Ao - Ai) * P_tbg (the metal-area dP term).
        got = shut_in_piston_force_lbf(2.875, n80_278_65, 4_000.0, 3_744.0)
        assert got == pytest.approx(-n80_278_65.metal_area_in2 * 4_000.0)

    def test_zero_pressures_zero_force(self, n80_278_65):
        assert shut_in_piston_force_lbf(3.25, n80_278_65, 0.0, 0.0) == 0.0

    def test_nonpositive_bore_raises(self, n80_278_65):
        with pytest.raises(ValueError):
            shut_in_piston_force_lbf(0.0, n80_278_65, 1_000.0)


# ---------------------------------------------------------------------------
# Orchestrated check
# ---------------------------------------------------------------------------
def test_tubing_rejects_packer_fluid_at_steel_density(n80_278_65):
    well = TubingWell(td_ft=8_000.0, packer_fluid_ppg=65.4, reservoir_pressure_psi=5_000.0)
    with pytest.raises(ValueError, match="mud_ppg"):
        check_production_tubing(n80_278_65, 6.5, well)


class TestCheckProductionTubing:
    @pytest.fixture
    def moderate_well(self) -> TubingWell:
        return TubingWell(td_ft=8_000.0, packer_fluid_ppg=9.0,
                          reservoir_pressure_psi=4_000.0)

    def test_modes_present_and_n80_passes(self, n80_278_65, moderate_well):
        results = check_production_tubing(n80_278_65, 6.5, moderate_well)
        assert set(results) == {"burst", "collapse", "tension"}
        for mode, res in results.items():
            assert res.passes, mode
            assert res.min_design_factor > 0.0, mode

    def test_burst_governs_at_surface_with_sitp(self, n80_278_65,
                                                moderate_well):
        results = check_production_tubing(n80_278_65, 6.5, moderate_well)
        res = results["burst"]
        sitp = shut_in_tubing_pressure(4_000.0, 8_000.0)
        assert res.rating == 10_570.0
        # Gas inside vs packer fluid outside: net differential is greatest
        # at surface, where the backup is zero.
        assert res.governing_depth_ft == 0.0
        assert res.max_load == pytest.approx(sitp)
        # SITP does not establish a casing pressure exception.
        assert res.required_design_factor == 1.25

    def test_collapse_evacuated_governs_at_packer(self, n80_278_65,
                                                  moderate_well):
        results = check_production_tubing(n80_278_65, 6.5, moderate_well)
        res = results["collapse"]
        assert res.governing_depth_ft == moderate_well.td_ft
        assert res.max_load == pytest.approx(
            PPG_TO_PSI_PER_FT * 9.0 * 8_000.0)
        assert res.rating == pytest.approx(n80_278_65.collapse_psi)

    def test_surface_casing_pressure_reduces_collapse_margin(
            self, n80_278_65, moderate_well):
        pressurized = TubingWell(td_ft=8_000.0, packer_fluid_ppg=9.0,
                                 reservoir_pressure_psi=4_000.0,
                                 surface_casing_pressure_psi=1_500.0)
        base = check_production_tubing(n80_278_65, 6.5, moderate_well)
        loaded = check_production_tubing(n80_278_65, 6.5, pressurized)
        assert (loaded["collapse"].min_design_factor
                < base["collapse"].min_design_factor)
        assert loaded["collapse"].max_load == pytest.approx(
            1_500.0 + PPG_TO_PSI_PER_FT * 9.0 * 8_000.0)

    def test_tension_includes_air_weight_plus_piston(self, n80_278_65,
                                                        moderate_well):
        results = check_production_tubing(n80_278_65, 6.5, moderate_well)
        res = results["tension"]
        assert res.rating == 145_000.0
        assert res.governing_depth_ft == 0.0
        air_weight = 6.5 * 8_000.0
        # At OD the annulus term vanishes. Evacuation removes shut-in relief.
        assert res.max_load == pytest.approx(air_weight)
        assert "evacuated" in res.load_case
        assert res.passes

    def test_explicit_packer_bore_changes_tension_load(self, n80_278_65,
                                                       moderate_well):
        big_bore = TubingWell(td_ft=8_000.0, packer_fluid_ppg=9.0,
                              reservoir_pressure_psi=4_000.0,
                              packer_bore_in=3.25)
        base = check_production_tubing(n80_278_65, 6.5, moderate_well)
        wide = check_production_tubing(n80_278_65, 6.5, big_bore)
        assert (wide["tension"].max_load
                != pytest.approx(base["tension"].max_load))

    def test_heavy_annulus_increases_hook_load(self, n80_278_65):
        well = TubingWell(td_ft=8_000.0, packer_fluid_ppg=15.0,
                          reservoir_pressure_psi=1_500.0,
                          surface_casing_pressure_psi=2_000.0,
                          packer_bore_in=4.0)
        p_ann = 2_000.0 + PPG_TO_PSI_PER_FT * 15.0 * 8_000.0
        end = math.pi / 4 * (4**2 - 2.875**2) * p_ann
        res = check_production_tubing(n80_278_65, 6.5, well)["tension"]
        assert res.max_load == pytest.approx(6.5 * 8_000.0 + end)

    def test_undersized_string_fails_burst(self):
        weak = build_tubing("J55", od_in=2.375, weight_ppf=4.7)
        hot = TubingWell(td_ft=12_000.0, packer_fluid_ppg=9.0,
                         reservoir_pressure_psi=11_000.0)
        results = check_production_tubing(weak, 4.7, hot)
        # J55 burst = 0.875 * 2 * 55,000 * 0.190 / 2.375 = 7,700 psi vs
        # SITP = 11,000 - 1,200 = 9,800 psi.
        assert results["burst"].rating == 7_700.0
        assert not results["burst"].passes

    def test_custom_design_factors_flow_through(self, n80_278_65,
                                                moderate_well):
        strict = DesignFactors(collapse=5.0)
        results = check_production_tubing(n80_278_65, 6.5, moderate_well,
                                          factors=strict)
        assert results["collapse"].required_design_factor == 5.0
        assert not results["collapse"].passes


def test_free_seal_hook_load(n80_278_65):
    # Southwestern Petroleum Short Course (1975), paper 008, p. 46.
    result = check_production_tubing(n80_278_65, 6.5, TubingWell(15000, 9, 4000, 0, 4))
    force = math.pi / 4 * (16 - 2.875**2) * 7020
    assert result["tension"].max_load == pytest.approx(97500 + force)
    assert not result["tension"].passes
    # Evacuated collapse: 97,500 + 6.0745 in2 * 7,020 psi = 140,143 lbf on
    # 1.812027 in2 -> 77,341 psi, equivalent yield 5,077 psi, below the
    # API TR 5C3 minimum of 24,000 psi. Collapse is not established.
    collapse = result["collapse"]
    assert math.isnan(collapse.rating) and math.isnan(collapse.min_design_factor)
    assert not collapse.passes
    assert "not established" in collapse.load_case
    assert collapse.max_load == pytest.approx(7020)


def j55_yield_collapse_under_air_weight(surface_tension_lbf):
    """Hand oracle: API TR 5C3 equivalent yield, then yield-regime collapse."""
    area = math.pi / 4 * (3.5**2 - 2.75**2)  # 3.681554 in2, wall 0.375 in
    ratio = surface_tension_lbf / area / 55_000
    ypa = 55_000 * (math.sqrt(1 - 0.75 * ratio**2) - 0.5 * ratio)
    dt = 3.5 / 0.375
    return 2 * ypa * (dt - 1) / dt**2


def test_evacuated_collapse_uses_air_weight_free_seal_balance():
    # Seal bore = OD and zero tubing pressure: both end-force terms vanish,
    # so surface tension is the air weight 12.95 * 11,000 = 142,450 lbf.
    # 142,450 / 3.681554 = 38,692.9 psi -> Ypa 24,267.1 psi -> 4,642.95 psi
    # against 4,400 psi surface casing pressure: DF 1.0552 < 1.10, FAIL.
    product = build_tubing("J55", od_in=3.5, weight_ppf=12.95)
    result = check_production_tubing(
        product, 12.95, TubingWell(11000, 8, 5000, 4400, 3.5))["collapse"]
    resistance = j55_yield_collapse_under_air_weight(142_450)
    assert resistance == pytest.approx(4_642.95, abs=0.01)
    assert result.governing_depth_ft == 0.0
    assert result.rating == pytest.approx(resistance, rel=1e-9)
    assert result.min_design_factor == pytest.approx(resistance / 4_400, rel=1e-9)
    assert result.min_design_factor == pytest.approx(1.0552, abs=0.0001)
    assert not result.passes


def test_evacuated_end_force_adds_to_collapse_tension(n80_278_65):
    # Bore 4 in > OD: annulus pressure on (Ap - Ao) pulls the free seal down.
    well = TubingWell(8000, 9, 4000, 0, 4.0)
    end = math.pi / 4 * (16 - 2.875**2) * PPG_TO_PSI_PER_FT * 9 * 8000
    assert end == pytest.approx(22_743.2, abs=0.1)  # 6.0745 in2 * 3,744 psi
    with_end = check_production_tubing(n80_278_65, 6.5, well)["collapse"]
    expected = check_collapse(
        n80_278_65, packer_fluid_annulus_profile(9, 8000), 8000,
        weight_ppf=6.5, axial_end_force_lbf=end)
    assert with_end.min_design_factor == pytest.approx(expected.min_design_factor)
    air_only = check_collapse(
        n80_278_65, packer_fluid_annulus_profile(9, 8000), 8000, weight_ppf=6.5)
    assert with_end.min_design_factor < air_only.min_design_factor


@pytest.mark.parametrize("end", [math.nan, math.inf, None, True, 1j, "1", np.bool_(True), np.timedelta64(1, "s"), np.float64("nan")])
def test_collapse_end_force_domain(n80_278_65, end):
    with pytest.raises((TypeError, ValueError)):
        check_collapse(n80_278_65, packer_fluid_annulus_profile(9, 8000), 8000,
                       weight_ppf=6.5, axial_end_force_lbf=end)


def test_collapse_end_force_needs_weight(n80_278_65):
    with pytest.raises(ValueError):
        check_collapse(n80_278_65, packer_fluid_annulus_profile(9, 8000), 8000,
                       axial_end_force_lbf=1000.0)


@pytest.mark.parametrize("well", [
    TubingWell(12000, 7, 1400, 5000),
    TubingWell(np.int32(12000), 8, 5000, 3400, 3.5),
])
def test_j55_below_combined_yield_limit(well):
    # API TR 5C3 Addendum §8.4.6, Eq. 42. The seal bore equals OD, so
    # 155,400 lbf / 3.681554 in² gives 42,210.44 psi axial stress.
    stress = 12.95 * 12000 / (math.pi * .375 * (3.5 - .375))
    equivalent = math.sqrt(55_000**2 - .75 * stress**2) - .5 * stress
    assert equivalent == pytest.approx(19_988.69, abs=.01)
    product = build_tubing("J55", od_in=3.5, weight_ppf=12.95)
    result = check_production_tubing(product, 12.95, well)
    collapse = result["collapse"]
    assert not collapse.passes
    assert math.isnan(collapse.rating) and math.isnan(collapse.min_design_factor)
    assert "not established" in collapse.load_case and "24,000" in collapse.load_case
    assert collapse.max_load == pytest.approx(
        well.surface_casing_pressure_psi + .052 * well.packer_fluid_ppg * 12000)
    if well.surface_casing_pressure_psi == 3400:
        assert result["burst"].passes and not result["tension"].passes
        assert result["tension"].max_load == pytest.approx(155_400)


def test_combined_yield_limit_is_inclusive():
    # Solve Eq. 42 for the stress at 24,000 psi. Zero end force at OD.
    product = build_tubing("C90", od_in=2.875, weight_ppf=6.5)
    stress = math.sqrt(90_000**2 - .75 * 24_000**2) - .5 * 24_000
    depth = stress * product.metal_area_in2 / 6.5
    at_limit = check_production_tubing(product, 6.5, TubingWell(depth, 8, 5000))
    assert math.isfinite(at_limit["collapse"].rating)
    deeper = check_production_tubing(product, 6.5, TubingWell(depth + .001, 8, 5000))
    assert math.isnan(deeper["collapse"].rating)


def test_exhausted_surface_yield_preserves_other_modes(n80_278_65):
    pressure = .052 * 10.5 * 15000
    evacuated = 6.5 * 15000 + math.pi / 4 * (4**2 - 2.875**2) * pressure
    assert evacuated / n80_278_65.metal_area_in2 == pytest.approx(81_262.98, abs=.01)
    result = check_production_tubing(n80_278_65, 6.5, TubingWell(15000, 10.5, 4000, 0, 4))
    collapse = result["collapse"]
    assert not collapse.passes and math.isnan(collapse.rating)
    assert math.isnan(collapse.min_design_factor)
    assert "not established" in collapse.load_case and "exhausted" in collapse.load_case
    assert collapse.max_load == pytest.approx(pressure)
    assert result["burst"].passes
    assert result["burst"].min_design_factor == pytest.approx(10_570 / 2500)
    assert not result["tension"].passes
    assert result["tension"].min_design_factor == pytest.approx(145_000 / evacuated)


def test_j55_burst_limit():
    product = build_tubing("J55", od_in=4.5, weight_ppf=12.75)
    result = check_production_tubing(product, 12.75, TubingWell(6000, 9, 5500, 5000))["burst"]
    assert result.min_design_factor == pytest.approx(5800 / 4900)
    assert result.required_design_factor == 1.25
    assert not result.passes


@pytest.mark.parametrize("weight,factors", [
    (0, DesignFactors()), (6.5, DesignFactors(burst=0)),
    (6.5, DesignFactors(collapse=math.inf)), (6.5, DesignFactors(tension=True)),
])
def test_invalid_weight_or_factor(n80_278_65, weight, factors):
    with pytest.raises((TypeError, ValueError)):
        check_production_tubing(n80_278_65, weight, TubingWell(12000, 9, 12000), factors)


@pytest.mark.parametrize("bore,inside,outside", [(True, 9000, 0), (3.25, False, 1000), (4, 0, True)])
def test_invalid_piston_inputs(n80_278_65, bore, inside, outside):
    with pytest.raises(TypeError):
        shut_in_piston_force_lbf(bore, n80_278_65, inside, outside)


def test_collapse_end_force_accepts_numpy_integer(n80_278_65):
    profile = packer_fluid_annulus_profile(9, 8000)
    a = check_collapse(n80_278_65, profile, 8000, weight_ppf=6.5,
                       axial_end_force_lbf=np.int32(5000))
    b = check_collapse(n80_278_65, profile, 8000, weight_ppf=6.5,
                       axial_end_force_lbf=5000.0)
    assert a.min_design_factor == b.min_design_factor


def test_evacuation_can_fail_tension_alone(n80_278_65):
    # King (1975), p. 46. Annulus pressure acts on the bore less the OD.
    well = TubingWell(np.int32(12000), 9, 9300, 0, np.int32(4))
    result = check_production_tubing(n80_278_65, 6.5, well)
    evacuated = 6.5 * 12000 + math.pi / 4 * (4**2 - 2.875**2) * (.052 * 9 * 12000)
    assert result["burst"].passes and result["collapse"].passes
    tension = result["tension"]
    assert tension.max_load == pytest.approx(evacuated)
    assert tension.min_design_factor == pytest.approx(145_000 / evacuated)
    assert not tension.passes and "evacuated" in tension.load_case


def test_shut_in_governs_below_tubing_id(n80_278_65):
    well = TubingWell(8000, 9, 4000, 0, 2)
    tension = check_production_tubing(n80_278_65, 6.5, well)["tension"]
    end = math.pi / 4 * ((2**2 - 2.875**2) * 3744 - (2**2 - 2.441**2) * 4000)
    assert tension.max_load == pytest.approx(52_000 + end)
    assert "shut-in" in tension.load_case


@pytest.mark.parametrize("bore,state", [(2.475, "evacuated"), (np.int32(2), "shut-in")])
def test_surface_casing_pressure_cannot_relieve_tension(n80_278_65, bore, state):
    # King (1975), p. 46. Below OD, the annulus pushes up. At 2.475 in,
    # 117,000 lbf less the hydrostatic lift gives 103,627.94 lbf.
    hydrostatic = .052 * 8.5 * 18_000
    end = math.pi / 4 * (bore**2 - 2.875**2) * hydrostatic
    if state == "shut-in":
        end += math.pi / 4 * (2.441**2 - bore**2) * 8_100
    load = 6.5 * 18_000 + end
    for scp in (0, np.int32(500)):
        well = TubingWell(18_000, 8.5, 8_100, scp, bore)
        result = check_production_tubing(n80_278_65, 6.5, well)
        tension = result["tension"]
        assert tension.max_load == pytest.approx(load)
        assert tension.min_design_factor == pytest.approx(145_000 / load)
        assert state in tension.load_case
        if state == "evacuated":
            assert not tension.passes
        assert result["burst"].passes and result["collapse"].passes
        assert result["collapse"].max_load == pytest.approx(hydrostatic + scp)


@pytest.mark.parametrize("od,diameter,weight,depth,bore,scp", [
    (2.875, 2.441, 6.5, 10_920, 2.855, np.int32(250)),
    (3.5, 2.992, 9.3, 10_900, 3.48, 500),
])
def test_surface_casing_pressure_cannot_hide_collapse_limit(
        od, diameter, weight, depth, bore, scp):
    # King (1975), Table 1, tension positive. At bleed-off the annulus
    # gives less lift. API TR 5C3 Addendum §8.4.6, Eq. 42 then falls
    # below the validity limit even though the applied pressure clears it.
    product = build_tubing("J55", od_in=od, weight_ppf=weight)
    area = math.pi / 4 * (od**2 - diameter**2)
    seal = math.pi / 4 * (bore**2 - od**2)
    hydrostatic = .052 * 8.5 * depth
    stress = (weight * depth + seal * hydrostatic) / area
    loaded = stress + scp * seal / area
    equivalent = math.sqrt(55_000**2 - .75 * stress**2) - .5 * stress
    assert equivalent < 24_000 < math.sqrt(55_000**2 - .75 * loaded**2) - .5 * loaded
    for pressure in (0, scp):
        well = TubingWell(depth, 8.5, 6552, pressure, bore)
        result = check_production_tubing(product, weight, well)
        assert result["burst"].passes and result["tension"].passes
        collapse = result["collapse"]
        assert not collapse.passes
        assert math.isnan(collapse.rating) and math.isnan(collapse.min_design_factor)
        assert f"equivalent yield {equivalent:,.2f} psi" in collapse.load_case
        assert collapse.max_load == pytest.approx(hydrostatic + pressure)


def test_tubing_rejects_missing_or_non_real_inputs(n80_278_65):
    well = TubingWell(18_000, 8.5, 8_100, 500, 2.475)
    for bad in (True, np.bool_(True), np.ma.masked, math.nan, math.inf, 1j, "bad",
                np.datetime64("2026-01-01"), np.timedelta64(1, "s"),
                np.full((3, 1), np.nan), None):
        with pytest.raises((TypeError, ValueError)):
            check_production_tubing(n80_278_65, bad, well)
        for mode in ("burst", "collapse", "tension"):
            with pytest.raises((TypeError, ValueError)):
                check_production_tubing(n80_278_65, 6.5, well, DesignFactors(**{mode: bad}))
        for field in ("td_ft", "packer_fluid_ppg", "reservoir_pressure_psi",
                      "surface_casing_pressure_psi", "gas_gradient_psi_ft", "packer_bore_in"):
            with pytest.raises((TypeError, ValueError)):
                check_production_tubing(n80_278_65, 6.5, replace(well, **{field: bad}))


def test_direct_collapse_below_combined_yield_limit():
    # API TR 5C3 Addendum §8.4.6, Eq. 42. Air weight plus free-seal load.
    product = build_tubing("J55", od_in=3.5, weight_ppf=12.95)
    profile = packer_fluid_annulus_profile(8, 10000, 3400)
    end = math.pi / 4 * (4**2 - 3.5**2) * 7560
    stress = (129500 + end) / (math.pi * .375 * (3.5 - .375))
    equivalent = math.sqrt(55000**2 - .75 * stress**2) - .5 * stress
    assert equivalent == pytest.approx(21227.00, abs=.01)
    result = check_collapse(product, profile, 10000, weight_ppf=12.95,
                            axial_end_force_lbf=end)
    assert not result.passes and math.isnan(result.rating)
    assert math.isnan(result.min_design_factor) and result.max_load == 7560
    assert "21,227.00" in result.load_case and "not established" in result.load_case


def test_direct_collapse_exhausted_before_regime_search(n80_278_65):
    profile = packer_fluid_annulus_profile(10.5, 15000)
    end = math.pi / 4 * (4**2 - 2.875**2) * 8190
    result = check_collapse(n80_278_65, profile, 15000, weight_ppf=6.5,
                            axial_end_force_lbf=end)
    assert not result.passes and math.isnan(result.rating)
    assert "exhausted" in result.load_case


def test_internal_pressure_peak_can_limit_combined_yield(n80_278_65):
    # Eq. 42 gives 22,973.21 psi at the peak, between regular grid points.
    inside = PressureProfile((0, 1234, 8000), (0, 66000, 0))
    outside = PressureProfile((0, 8000), (70000, 70000))
    result = check_collapse(n80_278_65, outside, 8000, internal=inside)
    assert not result.passes and math.isnan(result.rating)
    assert result.governing_depth_ft == 1234
    assert result.governing_load == 4000 and result.max_load == 70000


def test_direct_collapse_rejects_invalid_pressures_and_factors(n80_278_65):
    profile = packer_fluid_annulus_profile(9, 8000)
    for bad in (True, np.bool_(True), np.ma.masked, math.nan, None, 1j,
                np.datetime64("2026-01-01"), np.timedelta64(1, "s"), "bad"):
        invalid = PressureProfile((0, 8000), (bad, bad))
        for values in (dict(external=invalid), dict(external=profile, internal=invalid),
                       dict(external=profile, factors=DesignFactors(collapse=bad))):
            with pytest.raises((TypeError, ValueError)):
                check_collapse(n80_278_65, td_ft=8000, **values)
