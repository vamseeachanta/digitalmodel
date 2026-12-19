"""Tests for anode sizing calculator per DNV-RP-B401.

TDD: These tests were written BEFORE the implementation.
"""


import math

import pytest

from digitalmodel.cathodic_protection.anode_sizing import (
    AnodeType,
    AnodeSizingInput,
    AnodeSizingResult,
    calculate_current_demand,
    calculate_anode_mass,
    calculate_anode_resistance,
    design_cp_system,
)


# ────────────────────────────────────────────────
# Test calculate_current_demand
# ────────────────────────────────────────────────

class TestCalculateCurrentDemand:
    """Tests for current demand calculation per DNV-RP-B401 §7.4.1."""

    def test_basic_current_demand(self):
        """100 m² surface, 100 mA/m² density, 5% breakdown → 0.5 A."""
        result = calculate_current_demand(
            surface_area_m2=100.0,
            coating_breakdown_factor=0.05,
            current_density_mA_m2=100.0,
        )
        # I = 100 * 0.05 * 100 / 1000 = 0.5 A
        assert result == pytest.approx(0.5, rel=1e-6)

    def test_bare_steel_full_demand(self):
        """Bare steel (breakdown=1.0) → full current density applies."""
        result = calculate_current_demand(
            surface_area_m2=500.0,
            coating_breakdown_factor=1.0,
            current_density_mA_m2=150.0,
        )
        # I = 500 * 1.0 * 150 / 1000 = 75 A
        assert result == pytest.approx(75.0, rel=1e-6)

    def test_zero_breakdown_zero_demand(self):
        """Perfect coating (breakdown=0.0) → zero current demand."""
        result = calculate_current_demand(
            surface_area_m2=1000.0,
            coating_breakdown_factor=0.0,
            current_density_mA_m2=200.0,
        )
        assert result == pytest.approx(0.0, abs=1e-10)

    def test_large_structure(self):
        """Large offshore jacket: 5000 m², 3% breakdown, 100 mA/m²."""
        result = calculate_current_demand(
            surface_area_m2=5000.0,
            coating_breakdown_factor=0.03,
            current_density_mA_m2=100.0,
        )
        # I = 5000 * 0.03 * 100 / 1000 = 15 A
        assert result == pytest.approx(15.0, rel=1e-6)


# ────────────────────────────────────────────────
# Test calculate_anode_mass
# ────────────────────────────────────────────────

class TestCalculateAnodeMass:
    """Tests for anode mass requirement per DNV-RP-B401 §7.7.1."""

    def test_basic_mass_requirement(self):
        """10 A mean demand, 25-year life, Al-Zn-In anode, 0.90 utilization."""
        result = calculate_anode_mass(
            current_demand_A=10.0,
            design_life_years=25.0,
            utilization_factor=0.90,
            anode_capacity_Ah_kg=2000.0,
        )
        # M = (10 * 25 * 8760) / (2000 * 0.90) = 2190000 / 1800 = 1216.67 kg
        assert result == pytest.approx(1216.67, rel=0.01)

    def test_zinc_anode_heavier(self):
        """Zinc anodes (780 A-h/kg) require more mass than Al-Zn-In."""
        alzn_mass = calculate_anode_mass(
            current_demand_A=5.0,
            design_life_years=20.0,
            anode_capacity_Ah_kg=2000.0,
        )
        zn_mass = calculate_anode_mass(
            current_demand_A=5.0,
            design_life_years=20.0,
            anode_capacity_Ah_kg=780.0,
        )
        assert zn_mass > alzn_mass * 2.0

    def test_bracelet_utilization(self):
        """Bracelet anodes with 0.80 utilization need more mass than stand-off."""
        bracelet = calculate_anode_mass(
            current_demand_A=10.0,
            design_life_years=25.0,
            utilization_factor=0.80,
        )
        standoff = calculate_anode_mass(
            current_demand_A=10.0,
            design_life_years=25.0,
            utilization_factor=0.90,
        )
        assert bracelet > standoff


# ────────────────────────────────────────────────
# Test calculate_anode_resistance
# ────────────────────────────────────────────────

class TestCalculateAnodeResistance:
    """Anode resistance by geometry per DNV-RP-B401 Table 10-7."""

    def test_b401_long_standoff_logarithmic_resistance(self):
        result = calculate_anode_resistance(
            anode_type=AnodeType.STAND_OFF,
            length_m=1.0,
            radius_m=0.08,
            resistivity_ohm_m=0.30,
        )
        # At L = 1 m and r = 0.08 m, the logarithm argument 4L/r is 50.
        expected_ohm = 0.30 * (math.log(50.0) - 1.0) / (2.0 * math.pi)
        assert result == pytest.approx(expected_ohm, rel=1e-12)

    def test_b401_bracelet_resistance_from_cylindrical_area(self):
        result = calculate_anode_resistance(
            anode_type=AnodeType.BRACELET,
            length_m=0.3,
            radius_m=0.20,
            resistivity_ohm_m=0.30,
        )
        area_m2 = 2.0 * math.pi * 0.20 * 0.30
        expected_ohm = 0.315 * 0.30 / math.sqrt(area_m2)
        assert result == pytest.approx(expected_ohm, rel=1e-12)

    def test_flush_mount_higher_resistance(self):
        """Flush-mount anodes have higher resistance (half-space radiation)."""
        flush = calculate_anode_resistance(
            anode_type=AnodeType.FLUSH_MOUNT,
            length_m=1.0,
            radius_m=0.08,
            resistivity_ohm_m=0.30,
        )
        standoff = calculate_anode_resistance(
            anode_type=AnodeType.STAND_OFF,
            length_m=1.0,
            radius_m=0.08,
            resistivity_ohm_m=0.30,
        )
        # Flush mount radiates into half-space → ~2x resistance
        assert flush > standoff

    def test_higher_resistivity_higher_resistance(self):
        """Higher electrolyte resistivity → higher anode resistance."""
        low_rho = calculate_anode_resistance(
            anode_type=AnodeType.STAND_OFF,
            length_m=1.0,
            radius_m=0.08,
            resistivity_ohm_m=0.15,
        )
        high_rho = calculate_anode_resistance(
            anode_type=AnodeType.STAND_OFF,
            length_m=1.0,
            radius_m=0.08,
            resistivity_ohm_m=0.50,
        )
        assert high_rho > low_rho


# ────────────────────────────────────────────────
# Test design_cp_system (end-to-end)
# ────────────────────────────────────────────────

class TestDesignCPSystem:
    """Tests for full CP system design workflow."""

    def test_basic_design(self):
        """Standard offshore jacket CP design with stand-off anodes."""
        inp = AnodeSizingInput(
            surface_area_m2=3000.0,
            coating_breakdown_factor=0.05,
            current_density_mA_m2=100.0,
            design_life_years=25.0,
            anode_type=AnodeType.STAND_OFF,
            anode_length_m=1.0,
            anode_radius_m=0.08,
            anode_net_mass_kg=200.0,
            resistivity_ohm_m=0.30,
            anode_capacity_Ah_kg=2000.0,
            utilization_factor=0.90,
        )
        result = design_cp_system(inp)

        assert isinstance(result, AnodeSizingResult)
        assert result.current_demand_A > 0
        assert result.total_anode_mass_kg > 0
        assert result.number_of_anodes >= 1
        assert result.anode_resistance_ohm > 0
        assert result.anode_current_output_A > 0

    def test_bracelet_pipeline_design(self):
        """Pipeline with bracelet anodes."""
        inp = AnodeSizingInput(
            surface_area_m2=9577.0,  # ~10 km, 12-inch pipeline
            coating_breakdown_factor=0.03,
            current_density_mA_m2=100.0,
            design_life_years=30.0,
            anode_type=AnodeType.BRACELET,
            anode_length_m=0.30,
            anode_radius_m=0.20,
            anode_net_mass_kg=150.0,
            resistivity_ohm_m=0.25,
            anode_capacity_Ah_kg=2000.0,
            utilization_factor=0.80,
        )
        result = design_cp_system(inp)

        # Pipeline: I = 9577 * 0.03 * 100 / 1000 = 28.73 A
        assert result.current_demand_A == pytest.approx(28.73, rel=0.01)
        assert result.number_of_anodes > 0

    def test_flush_mount_hull_design(self):
        """Ship hull with flush-mount anodes."""
        inp = AnodeSizingInput(
            surface_area_m2=5000.0,
            coating_breakdown_factor=0.02,
            current_density_mA_m2=150.0,
            design_life_years=5.0,  # drydock interval
            anode_type=AnodeType.FLUSH_MOUNT,
            anode_length_m=0.80,
            anode_radius_m=0.06,
            anode_net_mass_kg=50.0,
            resistivity_ohm_m=0.25,
            anode_capacity_Ah_kg=2000.0,
            utilization_factor=0.85,
        )
        result = design_cp_system(inp)

        # Current demand = 5000 * 0.02 * 150 / 1000 = 15 A
        assert result.current_demand_A == pytest.approx(15.0, rel=1e-6)
        assert result.number_of_anodes >= 1

    def test_driving_voltage_in_result(self):
        """Result should include driving voltage calculation."""
        inp = AnodeSizingInput(
            surface_area_m2=1000.0,
            coating_breakdown_factor=0.05,
            current_density_mA_m2=100.0,
            design_life_years=25.0,
            anode_type=AnodeType.STAND_OFF,
            anode_length_m=1.0,
            anode_radius_m=0.08,
            anode_net_mass_kg=200.0,
            resistivity_ohm_m=0.30,
        )
        result = design_cp_system(inp)

        # Driving voltage = |E_cathode - E_anode| = |(-0.800) - (-1.050)| = 0.25 V
        assert result.driving_voltage_V == pytest.approx(0.25, rel=0.01)

    def test_full_b401_loop_reproduces_review_a2(self):
        """design_cp_system runs N = max(N_mass, N_initial, N_final) (#2211).

        Review Appendix A2: 8000 m2 bare, mean 100 / initial 200 / final
        130 mA/m2, 25 yr, 200 kg anodes L = 2.0 m (r_eq = 0.1076 m),
        rho = 0.30: N_mass 487, N_initial 506 (R_a 0.0790 ohm, I_a 3.16 A).
        Final, DNV-RP-B401 (2010) 7.9.4 (recomputed by hand for this change):
        L_f = 0.9 x 2.0 = 1.8 m, r_f = sqrt(20 / (pi 1.8 2750)) = 0.035862 m,
        R_f = 0.30 / (2 pi 1.8) (ln(7.2 / 0.035862) - 1) = 0.114118 ohm,
        I_f = 0.25 / 0.114118 = 2.1907 A, N_final = ceil(1040 / 2.1907) = 475
        (443 under the earlier full-length rule); governing 'initial'.
        """
        from digitalmodel.cathodic_protection._kernels import equivalent_radius_from_mass

        inp = AnodeSizingInput(
            surface_area_m2=8000.0,
            coating_breakdown_factor=1.0,
            current_density_mA_m2=100.0,
            initial_current_density_mA_m2=200.0,
            final_current_density_mA_m2=130.0,
            design_life_years=25.0,
            anode_type=AnodeType.STAND_OFF,
            anode_length_m=2.0,
            anode_radius_m=equivalent_radius_from_mass(200.0, 2.0, 2750.0),
            anode_net_mass_kg=200.0,
            resistivity_ohm_m=0.30,
            anode_capacity_Ah_kg=2000.0,
            utilization_factor=0.90,
        )
        result = design_cp_system(inp, edition="2010")
        assert result.current_demand_A == pytest.approx(800.0)
        assert result.initial_current_demand_A == pytest.approx(1600.0)
        assert result.final_current_demand_A == pytest.approx(1040.0)
        assert result.total_anode_mass_kg == pytest.approx(97333.33, abs=0.01)
        assert result.anode_resistance_ohm == pytest.approx(0.0790, abs=1e-4)
        assert result.anode_current_output_A == pytest.approx(3.165, abs=1e-3)
        assert result.final_anode_resistance_ohm == pytest.approx(0.114118, abs=1e-6)
        assert result.final_anode_current_output_A == pytest.approx(2.1907, abs=1e-4)
        assert (
            result.number_of_anodes_mass,
            result.number_of_anodes_initial,
            result.number_of_anodes_final,
        ) == (487, 506, 475)
        assert result.number_of_anodes == 506
        assert result.governing_case == "initial"
        assert result.mass_check_ok

    @pytest.mark.parametrize("edition", ["2005", "2010", "2017", "2021"])
    @pytest.mark.parametrize("kind", list(AnodeType))
    def test_depleted_geometry_retains_full_length_cylinder(self, edition, kind):
        """Pin the existing approximation independently of fresh face overrides."""
        inp = AnodeSizingInput(
            surface_area_m2=8000.0,
            coating_breakdown_factor=1.0,
            current_density_mA_m2=100.0,
            design_life_years=25.0,
            anode_type=kind,
            anode_length_m=2.0,
            anode_radius_m=0.12,
            anode_width_m=0.2,
            anode_thickness_m=0.1,
            anode_exposed_area_m2=0.5,
            anode_net_mass_kg=200.0,
            utilization_factor=0.85,
            resistivity_ohm_m=0.30,
        )
        remaining_mass = inp.anode_net_mass_kg * (1 - inp.utilization_factor)
        radius = math.sqrt(
            remaining_mass / (math.pi * inp.anode_length_m * inp.anode_density_kg_m3)
        )
        expected = calculate_anode_resistance(
            kind, inp.anode_length_m, radius, inp.resistivity_ohm_m
        )
        result = design_cp_system(inp, edition=edition)
        assert result.final_anode_resistance_ohm == round(expected, 6)

    def test_short_standoff_anode_uses_short_form(self):
        """L < 4r selects the Table 10-7 short slender stand-off formula."""
        from digitalmodel.cathodic_protection._kernels import short_slender_standoff

        r = calculate_anode_resistance(AnodeType.STAND_OFF, 0.30, 0.10, 0.30)
        assert r == pytest.approx(short_slender_standoff(0.30, 0.30, 0.10), rel=1e-12)

    def test_flush_and_bracelet_are_table_10_7(self):
        """Flush long form rho/(2S) and bracelet 0.315 rho / sqrt(2 pi r L)."""
        # L = 1.0 m, width = 2 r = 0.16 m -> long flush: S = 0.58, R = 0.30 / 1.16
        flush = calculate_anode_resistance(AnodeType.FLUSH_MOUNT, 1.0, 0.08, 0.30)
        assert flush == pytest.approx(0.30 / (2.0 * 0.58), rel=1e-12)
        # short flush when L < 4 width: 0.315 rho / sqrt(L * width)
        short = calculate_anode_resistance(AnodeType.FLUSH_MOUNT, 0.5, 0.08, 0.30)
        assert short == pytest.approx(0.315 * 0.30 / math.sqrt(0.5 * 0.16), rel=1e-12)
        # bracelet: exposed area 2 pi r L
        bracelet = calculate_anode_resistance(AnodeType.BRACELET, 0.3, 0.20, 0.30)
        assert bracelet == pytest.approx(
            0.315 * 0.30 / math.sqrt(2.0 * math.pi * 0.20 * 0.3), rel=1e-12
        )
        # explicit exposed area overrides the default
        assert calculate_anode_resistance(
            AnodeType.BRACELET, 0.3, 0.20, 0.30, exposed_area_m2=0.5
        ) == pytest.approx(0.315 * 0.30 / math.sqrt(0.5), rel=1e-12)
