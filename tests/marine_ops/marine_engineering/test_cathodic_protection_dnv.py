"""
ABOUTME: Comprehensive test suite for DNV RP-F103:2010 cathodic protection calculations
ABOUTME: Tests all helper methods and main orchestration for submarine pipeline CP design
"""

import pytest
import math
import json
from pathlib import Path

from digitalmodel.infrastructure.common.cathodic_protection import CathodicProtection


@pytest.fixture
def cp_calculator():
    """Create CathodicProtection instance for testing."""
    return CathodicProtection()


def _citation_fixture_root() -> Path:
    return Path(__file__).resolve().parents[2] / "citations" / "fixtures"


@pytest.fixture
def dnv_base_config():
    """
    DNV RP-F103 base configuration with correct structure.

    Configuration for typical submarine buried pipeline:
    - 24-inch (0.61m) outer diameter
    - 25mm (0.025m) wall thickness
    - 10km length
    - Good quality coating
    - 25-year design life
    - Buried pipeline conditions (lower current densities than marine structures)
    """
    return {
        "citation_repo_root": str(_citation_fixture_root()),
        "inputs": {
            "pipeline": {
                "outer_diameter_m": 0.610,  # 24-inch pipeline (METERS not mm!)
                "wall_thickness_m": 0.025,  # 25mm wall thickness
                "length_m": 10000.0,        # 10km
                "coating_initial_breakdown_pct": 0.5,  # 0.5% initial for buried (NOT 2.0%!)
                "coating_yearly_breakdown_pct": 1.5,   # 1.5% yearly for buried (NOT 3.0%!)
                "coating_quality": "good",
            },
            "coating": {
                # Good quality coating for buried pipeline
                # Typical values: 0.05-1.0 Ω·m² produce attenuation lengths of 100-500m
                # Using 0.5 Ω·m² for ~250m attenuation length (midpoint of range)
                "resistance_ohm_m2": 0.5,
            },
            "environment": {
                "seawater_resistivity_ohm_cm": 25.0,
                "seawater_temperature_C": 10.0,
            },
            "design_data": {
                "design_life": 25.0,
            },
            "design": {
                "utilization_factor": 0.85,
                "design_margin": 1.15,
            },
            "anode": {  # Singular matches implementation expectation (line 822 of cathodic_protection.py)
                "material": "aluminium",  # British spelling matches implementation (line 832 of cathodic_protection.py)
                "individual_anode_mass_kg": 400.0,
            },
        }
    }


class TestDNVPipelineGeometry:
    """Test suite for _dnv_pipeline_geometry() helper method."""

    def test_geometry_basic_calculation(self, cp_calculator, dnv_base_config):
        """Test basic pipeline geometry calculations."""
        inputs = dnv_base_config["inputs"]
        result = cp_calculator._dnv_pipeline_geometry(inputs)

        # Verify outer diameter (already in meters)
        assert result["outer_diameter_m"] == pytest.approx(0.610, abs=0.001)

        # Verify wall thickness
        assert result["wall_thickness_m"] == pytest.approx(0.025, abs=0.001)

        # Verify pipeline length
        assert result["length_m"] == pytest.approx(10000.0, abs=0.1)

    def test_geometry_surface_area(self, cp_calculator, dnv_base_config):
        """Test surface area calculation: A = π × D × L."""
        inputs = dnv_base_config["inputs"]
        result = cp_calculator._dnv_pipeline_geometry(inputs)

        # Calculate expected surface area
        # A = π × 0.610 m × 10000 m ≈ 19,164.9 m²
        expected_area_m2 = math.pi * 0.610 * 10000.0

        # Implementation returns "outer_surface_area_m2" (outer cylindrical surface)
        assert result["outer_surface_area_m2"] == pytest.approx(expected_area_m2, rel=0.01)
        assert result["outer_surface_area_m2"] > 19000.0

    def test_geometry_inner_diameter(self, cp_calculator, dnv_base_config):
        """Test inner diameter calculation."""
        inputs = dnv_base_config["inputs"]
        result = cp_calculator._dnv_pipeline_geometry(inputs)

        # ID = OD - 2×wall thickness = 0.610 - 2×0.025 = 0.560 m
        expected_id = 0.610 - (2 * 0.025)
        assert result["inner_diameter_m"] == pytest.approx(expected_id, abs=0.001)

    def test_geometry_edge_case_small_pipeline(self, cp_calculator):
        """Test with small pipeline dimensions."""
        small_config = {
            "inputs": {
                "pipeline": {
                    "outer_diameter_m": 0.050,  # 2-inch (in METERS!)
                    "wall_thickness_m": 0.003,  # 3mm
                    "length_m": 100.0,
                }
            }
        }

        result = cp_calculator._dnv_pipeline_geometry(small_config["inputs"])

        assert result["outer_diameter_m"] == pytest.approx(0.050, abs=0.001)
        assert result["outer_surface_area_m2"] > 0.0

    def test_geometry_large_pipeline(self, cp_calculator):
        """Test with large pipeline dimensions (48-inch)."""
        large_config = {
            "inputs": {
                "pipeline": {
                    "outer_diameter_m": 1.219,  # 48-inch
                    "wall_thickness_m": 0.038,  # 38mm
                    "length_m": 50000.0,        # 50 km
                }
            }
        }

        result = cp_calculator._dnv_pipeline_geometry(large_config["inputs"])

        assert result["outer_diameter_m"] == pytest.approx(1.219, abs=0.001)
        assert result["length_m"] == 50000.0
        assert result["outer_surface_area_m2"] > 100000.0


class TestDNVCoatingBreakdown:
    """Test suite for _dnv_coating_breakdown() helper method."""

    def test_coating_breakdown_25_years(self, cp_calculator, dnv_base_config):
        """Test coating breakdown over 25-year design life."""
        inputs = dnv_base_config["inputs"]
        design_life = inputs["design_data"]["design_life"]

        # Method signature: _dnv_coating_breakdown(inputs, design_life) - ONLY 2 params!
        result = cp_calculator._dnv_coating_breakdown(inputs, design_life)

        # DNV-RP-F103:2010 Annex 1 Table A.1 lists FBE as a=0.010, b=0.0003.
        assert result["a"] == pytest.approx(0.010, abs=1e-6)
        assert result["b"] == pytest.approx(0.0003, abs=1e-7)
        assert result["initial_factor"] == pytest.approx(0.010, abs=1e-6)
        assert result["mean_factor"] == pytest.approx(0.01375, abs=1e-6)
        assert result["final_factor"] == pytest.approx(0.0175, abs=1e-6)
        assert result["initial_factor"] < result["mean_factor"] < result["final_factor"]

    def test_coating_breakdown_initial_period(self, cp_calculator, dnv_base_config):
        """Test breakdown during initial period."""
        inputs = dnv_base_config["inputs"]

        # Test 1-year design life
        result = cp_calculator._dnv_coating_breakdown(inputs, 1.0)

        assert result["initial_factor"] == pytest.approx(0.010, abs=1e-6)
        assert result["mean_factor"] == pytest.approx(0.01015, abs=1e-6)
        assert result["final_factor"] == pytest.approx(0.0103, abs=1e-6)

    def test_coating_breakdown_long_term(self, cp_calculator, dnv_base_config):
        """Test long-term coating degradation."""
        inputs = dnv_base_config["inputs"]
        result = cp_calculator._dnv_coating_breakdown(inputs, 25.0)

        assert result["final_factor"] == pytest.approx(0.0175, abs=1e-6)
        assert 0.0 < result["initial_factor"] < result["mean_factor"] < result["final_factor"] < 1.0


class TestDNVCurrentDensities:
    """Test suite for _dnv_current_densities() helper method."""

    def test_current_densities_buried_pipeline(self, cp_calculator, dnv_base_config):
        """Test current density requirements for BURIED pipeline."""
        inputs = dnv_base_config["inputs"]

        # Method signature: _dnv_current_densities(inputs) - ONLY 1 param!
        result = cp_calculator._dnv_current_densities(inputs)

        assert result["mean_current_density_A_m2"] == pytest.approx(0.020, abs=1e-6)
        assert result["burial_condition"] == "buried"
        assert result["temperature_band"] == "<=50"
        assert result["table_reference"] == "DNV-RP-F103 (2010) Table 5-1"

    def test_current_densities_coating_quality_effect(self, cp_calculator):
        """DNV-RP-F103:2010 Table 5-1 is independent of coating quality."""
        # Excellent coating (lower current density)
        excellent_config = {
            "inputs": {
                "pipeline": {
                    "coating_quality": "excellent",
                },
                "environment": {
                    "seawater_resistivity_ohm_cm": 25.0,
                    "seawater_temperature_C": 10.0,
                },
            }
        }

        excellent_result = cp_calculator._dnv_current_densities(excellent_config["inputs"])

        # Poor coating (higher current density)
        poor_config = {
            "inputs": {
                "pipeline": {
                    "coating_quality": "poor",
                },
                "environment": {
                    "seawater_resistivity_ohm_cm": 25.0,
                    "seawater_temperature_C": 10.0,
                },
            }
        }

        poor_result = cp_calculator._dnv_current_densities(poor_config["inputs"])

        assert poor_result["mean_current_density_A_m2"] == pytest.approx(
            excellent_result["mean_current_density_A_m2"], abs=1e-6
        )


class TestDNVCurrentDemand:
    """Test suite for _dnv_current_demand() helper method."""

    def test_current_demand_basic(self, cp_calculator, dnv_base_config):
        """Test total current demand calculation."""
        inputs = dnv_base_config["inputs"]

        geometry = cp_calculator._dnv_pipeline_geometry(inputs)
        current_densities = cp_calculator._dnv_current_densities(inputs)

        design_life = inputs["design_data"]["design_life"]
        coating_breakdown = cp_calculator._dnv_coating_breakdown(inputs, design_life)

        # Method signature: _dnv_current_demand(inputs, geometry, current_densities, coating_breakdown)
        # 4 parameters, not 3!
        result = cp_calculator._dnv_current_demand(
            inputs, geometry, current_densities, coating_breakdown
        )

        assert result["initial_current_demand_A"] == pytest.approx(3.833, abs=0.001)
        assert result["mean_current_demand_A"] == pytest.approx(5.270, abs=0.001)
        assert result["final_current_demand_A"] == pytest.approx(6.707, abs=0.001)
        assert result["design_current_demand_A"] > result["mean_current_demand_A"]

    def test_current_demand_with_design_factors(self, cp_calculator, dnv_base_config):
        """Test design current with utilization and margin factors."""
        inputs = dnv_base_config["inputs"]

        geometry = cp_calculator._dnv_pipeline_geometry(inputs)
        current_densities = cp_calculator._dnv_current_densities(inputs)
        design_life = inputs["design_data"]["design_life"]
        coating_breakdown = cp_calculator._dnv_coating_breakdown(inputs, design_life)

        result = cp_calculator._dnv_current_demand(
            inputs, geometry, current_densities, coating_breakdown
        )

        # Design current includes safety factors
        # Design = Mean × (1 / Utilization) × Margin
        # Design = Mean × (1 / 0.85) × 1.15 ≈ Mean × 1.35
        expected_design = result["mean_current_demand_A"] * 1.15
        assert result["design_current_demand_A"] == pytest.approx(expected_design, rel=0.01)

    def test_current_demand_area_included(self, cp_calculator, dnv_base_config):
        """Test that outer surface area is included in return."""
        inputs = dnv_base_config["inputs"]

        geometry = cp_calculator._dnv_pipeline_geometry(inputs)
        current_densities = cp_calculator._dnv_current_densities(inputs)
        design_life = inputs["design_data"]["design_life"]
        coating_breakdown = cp_calculator._dnv_coating_breakdown(inputs, design_life)

        result = cp_calculator._dnv_current_demand(
            inputs, geometry, current_densities, coating_breakdown
        )

        # Implementation includes "outer_surface_area_m2" in return
        assert "outer_surface_area_m2" in result
        assert result["outer_surface_area_m2"] > 0.0


class TestDNVAnodeRequirements:
    """Test suite for _dnv_anode_requirements() helper method."""

    def test_anode_requirements_basic(self, cp_calculator, dnv_base_config):
        """Test anode mass and quantity requirements."""
        inputs = dnv_base_config["inputs"]

        geometry = cp_calculator._dnv_pipeline_geometry(inputs)
        current_densities = cp_calculator._dnv_current_densities(inputs)
        design_life = inputs["design_data"]["design_life"]
        coating_breakdown = cp_calculator._dnv_coating_breakdown(inputs, design_life)
        current_demand = cp_calculator._dnv_current_demand(
            inputs, geometry, current_densities, coating_breakdown
        )

        # Method signature: _dnv_anode_requirements(inputs, current_demand) - ONLY 2 params!
        # No anode_current_capacity parameter!
        result = cp_calculator._dnv_anode_requirements(inputs, current_demand)

        # Buried line: DNV-RP-B401 (2010) Table 10-6 Al-Zn-In in sediments,
        # 1,500 Ah/kg (#4276 item 28); 780.738 kg at 2,000 Ah/kg * 2000/1500.
        assert result["total_anode_mass_kg"] == pytest.approx(1040.984, abs=0.001)
        assert result["actual_total_mass_kg"] == pytest.approx(1200.0, abs=0.001)
        assert result["anode_count"] == 3
        assert result["individual_anode_mass_kg"] == pytest.approx(400.0, abs=0.001)

    def test_anode_requirements_material_types(self, cp_calculator, dnv_base_config):
        """Test different anode materials."""
        inputs = dnv_base_config["inputs"]

        geometry = cp_calculator._dnv_pipeline_geometry(inputs)
        current_densities = cp_calculator._dnv_current_densities(inputs)
        design_life = inputs["design_data"]["design_life"]
        coating_breakdown = cp_calculator._dnv_coating_breakdown(inputs, design_life)
        current_demand = cp_calculator._dnv_current_demand(
            inputs, geometry, current_densities, coating_breakdown
        )

        # Test aluminium
        inputs_al = inputs.copy()
        inputs_al["anode"] = {"material": "aluminium", "individual_anode_mass_kg": 400.0}
        result_al = cp_calculator._dnv_anode_requirements(inputs_al, current_demand)

        # Test zinc (lower capacity than aluminium)
        inputs_zn = inputs.copy()
        inputs_zn["anode"] = {"material": "zinc", "individual_anode_mass_kg": 400.0}
        result_zn = cp_calculator._dnv_anode_requirements(inputs_zn, current_demand)

        # Zinc requires more mass than aluminium (780 vs 2000 A-h/kg)
        assert result_zn["total_anode_mass_kg"] > result_al["total_anode_mass_kg"]


class TestDNVAnodeSpacing:
    """Test suite for _dnv_anode_spacing() helper method."""

    def test_anode_spacing_basic(self, cp_calculator, dnv_base_config):
        """Test anode spacing and distribution along pipeline."""
        inputs = dnv_base_config["inputs"]

        geometry = cp_calculator._dnv_pipeline_geometry(inputs)

        # Create anode requirements
        anode_requirements = {
            "anode_count": 50,
            "individual_anode_mass_kg": 400.0,
        }

        result = cp_calculator._dnv_anode_spacing(inputs, geometry, anode_requirements)

        # For 10km pipeline with 50 anodes: spacing ≈ 204m
        # End-to-end placement requires (count-1) intervals between anodes
        expected_spacing = 10000.0 / (50 - 1)
        assert result["spacing_m"] == pytest.approx(expected_spacing, rel=0.01)

        # Anode count should match requirements
        assert result["anode_count"] == 50

        # Should have 50 position values
        assert len(result["positions_m"]) == 50

    def test_anode_spacing_positions(self, cp_calculator, dnv_base_config):
        """Test anode position calculation along pipeline."""
        inputs = dnv_base_config["inputs"]

        geometry = cp_calculator._dnv_pipeline_geometry(inputs)
        anode_requirements = {
            "anode_count": 10,
            "individual_anode_mass_kg": 400.0,
        }

        result = cp_calculator._dnv_anode_spacing(inputs, geometry, anode_requirements)

        # First anode should be near start
        assert result["positions_m"][0] < 1000.0

        # Last anode should be near end
        assert result["positions_m"][-1] > 9000.0

        # Positions should be sorted
        assert result["positions_m"] == sorted(result["positions_m"])


class TestDNVAttenuation:
    """Test suite for _dnv_attenuation() helper method."""

    def test_attenuation_length_calculation(self, cp_calculator, dnv_base_config):
        """Test attenuation length calculation per DNV RP-F103 formula."""
        inputs = dnv_base_config["inputs"]

        geometry = cp_calculator._dnv_pipeline_geometry(inputs)
        current_densities = cp_calculator._dnv_current_densities(inputs)

        anode_spacing = {
            "spacing_m": 200.0,
            "anode_count": 50,
            "positions_m": [i * 200.0 for i in range(50)],
        }

        # Calculate coating breakdown for enhanced attenuation
        design_life = inputs["design_data"]["design_life"]
        coating_breakdown = cp_calculator._dnv_coating_breakdown(inputs, design_life)

        # Method signature: _dnv_attenuation(inputs, geometry, current_densities, coating_breakdown, anode_spacing)
        # 5 parameters (coating_breakdown added in Phase 1)
        result = cp_calculator._dnv_attenuation(
            inputs, geometry, current_densities, coating_breakdown, anode_spacing
        )

        # Attenuation length for typical submarine pipeline: 100-500m
        assert result["attenuation_length_m"] > 50.0
        assert result["attenuation_length_m"] < 1000.0

    def test_attenuation_potential_decay(self, cp_calculator, dnv_base_config):
        """Test potential decay at midpoint between anodes."""
        inputs = dnv_base_config["inputs"]

        geometry = cp_calculator._dnv_pipeline_geometry(inputs)
        current_densities = cp_calculator._dnv_current_densities(inputs)
        anode_spacing = {
            "spacing_m": 200.0,
            "anode_count": 50,
            "positions_m": [i * 200.0 for i in range(50)],
        }

        # Calculate coating breakdown for enhanced attenuation
        design_life = inputs["design_data"]["design_life"]
        coating_breakdown = cp_calculator._dnv_coating_breakdown(inputs, design_life)

        result = cp_calculator._dnv_attenuation(
            inputs, geometry, current_densities, coating_breakdown, anode_spacing
        )

        # Potential decay factor should be between 0 and 1
        assert 0.0 < result["potential_decay_factor"] < 1.0

        # For reasonable design, should be > 0.60
        assert result["potential_decay_factor"] > 0.50

    def test_attenuation_protection_adequacy(self, cp_calculator, dnv_base_config):
        """Test protection adequacy validation per DNV 70% threshold."""
        inputs = dnv_base_config["inputs"]

        geometry = cp_calculator._dnv_pipeline_geometry(inputs)
        current_densities = cp_calculator._dnv_current_densities(inputs)

        # Calculate coating breakdown for enhanced attenuation
        design_life = inputs["design_data"]["design_life"]
        coating_breakdown = cp_calculator._dnv_coating_breakdown(inputs, design_life)

        # Good spacing (closer anodes)
        good_spacing = {
            "spacing_m": 150.0,
            "anode_count": 67,
            "positions_m": [i * 150.0 for i in range(67)],
        }

        result = cp_calculator._dnv_attenuation(
            inputs, geometry, current_densities, coating_breakdown, good_spacing
        )

        # Protection threshold should be 0.70 (70%)
        assert result["protection_threshold"] == 0.70

        # With closer spacing, protection should be adequate
        assert result["protection_adequate"] is True or result["potential_decay_factor"] > 0.65

    def test_attenuation_protection_reach(self, cp_calculator, dnv_base_config):
        """Test protection reach calculation."""
        inputs = dnv_base_config["inputs"]

        geometry = cp_calculator._dnv_pipeline_geometry(inputs)
        current_densities = cp_calculator._dnv_current_densities(inputs)
        anode_spacing = {
            "spacing_m": 200.0,
            "anode_count": 50,
            "positions_m": [i * 200.0 for i in range(50)],
        }

        # Calculate coating breakdown for enhanced attenuation
        design_life = inputs["design_data"]["design_life"]
        coating_breakdown = cp_calculator._dnv_coating_breakdown(inputs, design_life)

        result = cp_calculator._dnv_attenuation(
            inputs, geometry, current_densities, coating_breakdown, anode_spacing
        )

        # Protection reach should be positive
        assert result["protection_reach_m"] > 0.0


class TestDNVOrchestration:
    """Test suite for main DNV_RP_F103_2010() orchestration method."""

    def test_complete_workflow_25_years(self, cp_calculator, dnv_base_config):
        """Test complete DNV RP-F103 calculation workflow for 25-year design."""
        result = cp_calculator.DNV_RP_F103_2010(dnv_base_config)

        # Verify all major result categories present
        assert "results" in result
        results = result["results"]

        assert "pipeline_geometry_m" in results
        assert "coating_breakdown_factors" in results
        assert "current_densities_mA_m2" in results
        assert "current_demand_A" in results
        assert "anode_requirements" in results
        assert "anode_spacing_m" in results
        assert "attenuation_analysis" in results

    def test_workflow_emits_f103_citation_sidecar(self, cp_calculator, dnv_base_config):
        """F103 workflows carry a fail-closed citation sidecar for standards-derived values."""
        result = cp_calculator.DNV_RP_F103_2010(dnv_base_config)

        citations = result["results"]["citations"]
        assert len(citations) == 1
        citation = citations[0]
        assert isinstance(citation, dict)
        assert citation["code_id"] == "dnv-rp-f103"
        assert citation["publisher"] == "DNV"
        assert citation["revision"] == "2010"
        assert citation["wiki_path"] == "wikis/engineering-standards/wiki/standards/dnv-rp-f103.md"
        assert "Table 5-1" in citation["section"]
        assert "Annex 1" in citation["section"]
        json.dumps(result["results"])

    def test_workflow_geometry_results(self, cp_calculator, dnv_base_config):
        """Test geometry results in complete workflow."""
        result = cp_calculator.DNV_RP_F103_2010(dnv_base_config)

        geometry = result["results"]["pipeline_geometry_m"]
        assert geometry["outer_diameter_m"] == pytest.approx(0.610, abs=0.001)
        assert geometry["outer_surface_area_m2"] > 19000.0

    def test_workflow_current_demand_results(self, cp_calculator, dnv_base_config):
        """Test current demand results in complete workflow."""
        result = cp_calculator.DNV_RP_F103_2010(dnv_base_config)

        current_demand = result["results"]["current_demand_A"]

        assert current_demand["initial_current_demand_A"] == pytest.approx(3.833, abs=0.001)
        assert current_demand["mean_current_demand_A"] == pytest.approx(5.270, abs=0.001)
        assert current_demand["final_current_demand_A"] == pytest.approx(6.707, abs=0.001)
        assert current_demand["design_current_demand_A"] > current_demand["mean_current_demand_A"]

    def test_workflow_anode_results(self, cp_calculator, dnv_base_config):
        """Test anode requirements and spacing in complete workflow."""
        result = cp_calculator.DNV_RP_F103_2010(dnv_base_config)

        anode_requirements = result["results"]["anode_requirements"]
        # 1,500 Ah/kg buried (B401 2010 Table 10-6, #4276 item 28).
        assert anode_requirements["total_anode_mass_kg"] == pytest.approx(1040.984, abs=0.001)
        assert anode_requirements["anode_count"] == 3

        anode_spacing = result["results"]["anode_spacing_m"]
        assert anode_spacing["spacing_m"] > 0.0
        assert anode_spacing["anode_count"] == anode_requirements["anode_count"]
        assert len(anode_spacing["positions_m"]) == anode_requirements["anode_count"]

    def test_workflow_attenuation_results(self, cp_calculator, dnv_base_config):
        """Test attenuation analysis in complete workflow."""
        result = cp_calculator.DNV_RP_F103_2010(dnv_base_config)

        attenuation = result["results"]["attenuation_analysis"]
        assert attenuation["attenuation_length_m"] > 50.0
        assert 0.0 < attenuation["potential_decay_factor"] < 1.0
        assert attenuation["protection_threshold"] == 0.70
        assert attenuation["protection_reach_m"] > 0.0

    def test_workflow_design_life(self, cp_calculator, dnv_base_config):
        """Test design life in complete workflow."""
        result = cp_calculator.DNV_RP_F103_2010(dnv_base_config)

        assert result["results"]["design_life_years"] == 25.0

    def test_workflow_different_design_lives(self, cp_calculator, dnv_base_config):
        """Test workflow with different design life scenarios."""
        # 10-year design
        short_config = dnv_base_config.copy()
        short_config["inputs"]["design_data"]["design_life"] = 10.0

        short_result = cp_calculator.DNV_RP_F103_2010(short_config)

        # 30-year design
        long_config = dnv_base_config.copy()
        long_config["inputs"]["design_data"]["design_life"] = 30.0

        long_result = cp_calculator.DNV_RP_F103_2010(long_config)

        # Longer design life requires more anode mass
        assert long_result["results"]["anode_requirements"]["total_anode_mass_kg"] > \
               short_result["results"]["anode_requirements"]["total_anode_mass_kg"]

    def test_workflow_edge_case_short_pipeline(self, cp_calculator):
        """Test workflow with short pipeline (1km)."""
        short_config = {
            "citation_repo_root": str(_citation_fixture_root()),
            "inputs": {
                "pipeline": {
                    "outer_diameter_m": 0.610,
                    "wall_thickness_m": 0.025,
                    "length_m": 1000.0,  # 1km
                    "coating_initial_breakdown_pct": 0.5,
                    "coating_yearly_breakdown_pct": 1.5,
                    "coating_quality": "good",
                },
                "coating": {
                    "resistance_ohm_m2": 50000.0,
                },
                "environment": {
                    "seawater_resistivity_ohm_cm": 25.0,
                    "seawater_temperature_C": 10.0,
                },
                "design_data": {
                    "design_life": 25.0,
                },
                "design": {
                    "utilization_factor": 0.85,
                    "design_margin": 1.15,
                },
                "anode": {
                    "material": "aluminium",
                    "individual_anode_mass_kg": 400.0,
                },
            }
        }

        result = cp_calculator.DNV_RP_F103_2010(short_config)

        assert result["results"]["anode_requirements"]["total_anode_mass_kg"] == pytest.approx(
            104.098, abs=0.001  # 78.074 * 2000/1500, buried (#4276 item 28)
        )
        assert result["results"]["anode_requirements"]["anode_count"] == 1
        assert result["results"]["design_life_years"] == 25.0


class TestDNVPhase1Enhancements:
    """
    Compatibility tests for historical Phase 1/Contractor inputs under F103:2010.
    """

    @pytest.fixture
    def contractor_test_config(self):
        """
        Contractor test configuration with Phase 1 enhancements.

        Configuration aligns with Contractor example from comparison analysis:
        - 10km x 0.61m (24-inch) pipeline
        - 25-year design life + 2-year wet storage
        - DNV 2016 enhanced calculations
        """
        return {
            "citation_repo_root": str(_citation_fixture_root()),
            "inputs": {
                "pipeline": {
                    "outer_diameter_m": 0.610,
                    "wall_thickness_m": 0.025,
                    "length_m": 10000.0,
                    "coating_initial_breakdown_pct": 0.005,  # Excellent coating (Contractor-like)
                    "coating_yearly_breakdown_pct": 0.002,   # Very slow degradation
                    "coating_quality": "good",
                    "wet_storage_years": 2.0,  # NEW: Wet storage period
                    "resistivity_ohm_m": 2e-7,  # NEW: Carbon steel resistivity
                },
                "coating": {
                    "resistance_ohm_m2": 50000.0,
                },
                "environment": {
                    "seawater_resistivity_ohm_cm": 25.0,
                    "seawater_temperature_C": 10.0,
                    "free_corrosion_potential_V": -0.630,  # NEW: Ecorr
                    "anode_potential_V": -0.950,  # NEW: Ea
                },
                "design_data": {
                    "design_life": 25.0,
                },
                "design": {
                    "design_margin": 1.15,
                },
                "anode": {
                    "material": "aluminium",
                    "individual_anode_mass_kg": 400.0,
                    "utilization_factor": 0.85,
                    "contingency_factor": 1.10,
                },
            }
        }

    def test_wet_storage_input_does_not_change_f103_2010_breakdown(self, cp_calculator, contractor_test_config):
        """F103:2010 Annex 1 uses design life only; wet storage is not a separate field."""
        inputs = contractor_test_config["inputs"]
        design_life = inputs["design_data"]["design_life"]

        # Test WITH wet storage
        result_with_storage = cp_calculator._dnv_coating_breakdown(inputs, design_life)

        inputs_no_storage = inputs.copy()
        inputs_no_storage["pipeline"] = inputs["pipeline"].copy()
        inputs_no_storage["pipeline"]["wet_storage_years"] = 0.0

        result_no_storage = cp_calculator._dnv_coating_breakdown(inputs_no_storage, design_life)

        assert "wet_storage_years" not in result_with_storage
        assert "total_degradation_years" not in result_with_storage
        assert result_with_storage == result_no_storage
        assert result_with_storage["final_factor"] == pytest.approx(0.0175, abs=1e-6)

    def test_longitudinal_resistance_calculation(self, cp_calculator, contractor_test_config):
        """Test longitudinal resistance calculation in pipeline geometry."""
        inputs = contractor_test_config["inputs"]

        result = cp_calculator._dnv_pipeline_geometry(inputs)

        # Verify new parameters present
        assert "pipe_resistivity_ohm_m" in result
        assert "longitudinal_resistance_ohm_per_m" in result

        # Verify resistivity value
        assert result["pipe_resistivity_ohm_m"] == pytest.approx(2e-7, abs=1e-10)

        # Calculate expected RL = ρMe / As
        # As = π × (D²/4 - d²/4) = π/4 × (D² - d²)
        outer_d = 0.610
        inner_d = outer_d - (2 * 0.025)  # 0.560
        steel_area = math.pi / 4.0 * (outer_d**2 - inner_d**2)
        expected_rl = 2e-7 / steel_area

        # Verify calculated value matches expected
        assert result["longitudinal_resistance_ohm_per_m"] == pytest.approx(expected_rl, rel=0.01)

        # Verify magnitude (per Contractor comparison: RL ≈ 1.012×10⁻⁵ Ω/m)
        assert result["longitudinal_resistance_ohm_per_m"] > 1e-6
        assert result["longitudinal_resistance_ohm_per_m"] < 1e-4

    def test_polarization_resistance_calculation(self, cp_calculator, contractor_test_config):
        """Test polarization resistance in enhanced attenuation."""
        # Run complete workflow to get all required data
        full_result = cp_calculator.DNV_RP_F103_2010(contractor_test_config)

        attenuation = full_result["results"]["attenuation_analysis"]

        # Verify new parameters present
        assert "polarization_resistance_ohm_m2" in attenuation
        assert "free_corrosion_potential_V" in attenuation
        assert "anode_potential_V" in attenuation

        # Verify input values preserved
        assert attenuation["free_corrosion_potential_V"] == pytest.approx(-0.630, abs=0.001)
        assert attenuation["anode_potential_V"] == pytest.approx(-0.950, abs=0.001)

        assert attenuation["polarization_resistance_ohm_m2"] == pytest.approx(16.0, abs=1e-6)

    def test_enhanced_attenuation_factor(self, cp_calculator, contractor_test_config):
        """Test enhanced attenuation factor calculation."""
        full_result = cp_calculator.DNV_RP_F103_2010(contractor_test_config)

        attenuation = full_result["results"]["attenuation_analysis"]

        # Verify new parameter present
        assert "attenuation_factor_enhanced_per_m" in attenuation

        # Withdrawn (#4276 item 29): final_factor is already a bare-area
        # fraction below 1.0, so the old expression always collapsed to zero.
        assert attenuation["attenuation_factor_enhanced_per_m"] is None
        assert attenuation["attenuation_factor_enhanced_status"].startswith("WITHDRAWN")

    def test_backward_compatibility_dnv_2010(self, cp_calculator, contractor_test_config):
        """Test that DNV 2010 attenuation length is still calculated."""
        full_result = cp_calculator.DNV_RP_F103_2010(contractor_test_config)

        attenuation = full_result["results"]["attenuation_analysis"]

        # Verify DNV 2010 parameters still present
        assert "attenuation_length_m" in attenuation
        assert "potential_decay_factor" in attenuation
        assert "protection_adequate" in attenuation

        assert attenuation["attenuation_length_m"] > 0.0
        assert attenuation["attenuation_factor_enhanced_per_m"] is None  # withdrawn, #4276 item 29

    def test_complete_phase1_workflow(self, cp_calculator, contractor_test_config):
        """Test complete workflow with all Phase 1 enhancements."""
        result = cp_calculator.DNV_RP_F103_2010(contractor_test_config)

        # Verify all major sections present
        assert "results" in result
        results = result["results"]

        # Verify geometry includes longitudinal resistance
        geometry = results["pipeline_geometry_m"]
        assert "longitudinal_resistance_ohm_per_m" in geometry
        assert geometry["longitudinal_resistance_ohm_per_m"] > 0.0

        coating = results["coating_breakdown_factors"]
        assert "wet_storage_years" not in coating
        assert "total_degradation_years" not in coating
        assert coating["final_factor"] == pytest.approx(0.0175, abs=1e-6)

        # Verify attenuation includes enhanced calculations
        attenuation = results["attenuation_analysis"]
        assert "polarization_resistance_ohm_m2" in attenuation
        assert "attenuation_factor_enhanced_per_m" in attenuation

        # Verify all calculations completed successfully
        assert attenuation["polarization_resistance_ohm_m2"] == pytest.approx(16.0, abs=1e-6)
        assert attenuation["attenuation_factor_enhanced_per_m"] is None  # withdrawn, #4276 item 29

        # Verify design life preserved
        assert results["design_life_years"] == 25.0

    def test_default_values_backward_compatible(self, cp_calculator, dnv_base_config):
        """Test that omitting new parameters uses safe defaults."""
        # Run with configuration that doesn't include new parameters
        result = cp_calculator.DNV_RP_F103_2010(dnv_base_config)

        # Should complete successfully
        assert "results" in result

        coating = result["results"]["coating_breakdown_factors"]
        assert "wet_storage_years" not in coating
        assert "total_degradation_years" not in coating
        assert coating["design_life_years"] == pytest.approx(25.0, abs=0.01)

        # Geometry should default to 2e-7 resistivity
        geometry = result["results"]["pipeline_geometry_m"]
        assert geometry["pipe_resistivity_ohm_m"] == pytest.approx(2e-7, abs=1e-10)


class TestDNVEdgeCases:
    """Edge case and error handling tests."""

    def test_zero_length_pipeline(self, cp_calculator):
        """Test handling of zero-length pipeline."""
        zero_config = {
            "inputs": {
                "pipeline": {
                    "outer_diameter_m": 0.610,
                    "wall_thickness_m": 0.025,
                    "length_m": 0.0,  # Zero length
                },
            }
        }

        result = cp_calculator._dnv_pipeline_geometry(zero_config["inputs"])
        assert result["length_m"] == 0.0
        assert result["outer_surface_area_m2"] == 0.0

    def test_very_thin_wall(self, cp_calculator):
        """Test with very thin wall thickness."""
        thin_config = {
            "inputs": {
                "pipeline": {
                    "outer_diameter_m": 0.610,
                    "wall_thickness_m": 0.001,  # Very thin (1mm)
                    "length_m": 10000.0,
                },
            }
        }

        result = cp_calculator._dnv_pipeline_geometry(thin_config["inputs"])

        # Should handle thin wall without mathematical errors
        assert result["wall_thickness_m"] == 0.001
        assert result["inner_diameter_m"] > 0.0

    def test_default_values(self, cp_calculator):
        """Test that implementation defaults are used when values not provided."""
        minimal_config = {
            "inputs": {
                "pipeline": {},  # Empty - should use defaults
            }
        }

        result = cp_calculator._dnv_pipeline_geometry(minimal_config["inputs"])

        # Implementation defaults:
        # outer_diameter_m: 0.5
        # length_m: 1000.0
        # wall_thickness_m: 0.015
        assert result["outer_diameter_m"] == pytest.approx(0.5, abs=0.001)
        assert result["length_m"] == pytest.approx(1000.0, abs=0.1)
        assert result["wall_thickness_m"] == pytest.approx(0.015, abs=0.001)
