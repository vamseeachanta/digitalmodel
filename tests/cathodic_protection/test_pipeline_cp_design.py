"""Tests for pipeline CP design extensions per API RP 1169 / ISO 15589-1.

TDD: These tests were written BEFORE the implementation.
Extends the existing pipeline_cp module with potential criteria checks,
soil resistivity corrections, and end-to-end design workflow.
"""

import math
from enum import Enum

import numpy as np
import pytest

from digitalmodel.cathodic_protection.pipeline_cp import (
    PipelineEnvironment,
    PipelineCPInput,
    CriteriaResult,
    PipelineDesignResult,
    calculate_pipeline_current_demand,
    calculate_anode_spacing,
    check_potential_criteria,
    design_pipeline_cp,
    soil_resistivity_correction,
)


# ────────────────────────────────────────────────
# Test calculate_pipeline_current_demand
# ────────────────────────────────────────────────

class TestCalculatePipelineCurrentDemand:
    """Tests for pipeline current demand with bare vs coated distinction."""

    def test_coated_pipeline_demand(self):
        """Coated 24-inch pipeline, 50 km, buried soil, 3% breakdown."""
        params = PipelineCPInput(
            outer_diameter_m=0.6096,  # 24 inch
            wall_thickness_m=0.01905,  # 0.75 inch
            length_m=50000.0,
            environment=PipelineEnvironment.BURIED_SOIL,
            coating_breakdown_factor=0.03,
            soil_resistivity_ohm_m=50.0,
        )
        result = calculate_pipeline_current_demand(params)
        # Area = pi * 0.6096 * 50000 = ~95,756 m²
        # Effective bare = 95756 * 0.03 = ~2873 m²
        # Current = 2873 * 10 / 1000 = ~28.73 A
        assert result > 0
        assert result == pytest.approx(28.73, rel=0.05)

    def test_bare_pipe_higher_demand(self):
        """Bare pipe (breakdown=1.0) has much higher demand than coated."""
        params_coated = PipelineCPInput(
            outer_diameter_m=0.3048,
            wall_thickness_m=0.0127,
            length_m=1000.0,
            environment=PipelineEnvironment.BURIED_SOIL,
            coating_breakdown_factor=0.03,
        )
        params_bare = PipelineCPInput(
            outer_diameter_m=0.3048,
            wall_thickness_m=0.0127,
            length_m=1000.0,
            environment=PipelineEnvironment.BURIED_SOIL,
            coating_breakdown_factor=1.0,
        )
        coated = calculate_pipeline_current_demand(params_coated)
        bare = calculate_pipeline_current_demand(params_bare)
        assert bare > coated * 10  # 1.0/0.03 ≈ 33x


# ────────────────────────────────────────────────
# Test calculate_anode_spacing
# ────────────────────────────────────────────────

class TestCalculateAnodeSpacing:
    """Tests for anode spacing calculation on long pipelines."""

    def test_basic_spacing(self):
        """10 km pipeline, 3 A demand, 0.5 A per anode → 6 anodes, ~1667 m spacing."""
        spacing_m, n_anodes = calculate_anode_spacing(
            pipeline_length_m=10000.0,
            total_current_demand_A=3.0,
            anode_output_A=0.5,
        )
        assert n_anodes == 6  # ceil(3.0 / 0.5)
        assert spacing_m == pytest.approx(10000.0 / 6.0, rel=0.01)

    def test_low_demand_max_spacing(self):
        """Very low demand → spacing capped at max_spacing_m."""
        spacing_m, n_anodes = calculate_anode_spacing(
            pipeline_length_m=100000.0,
            total_current_demand_A=0.01,
            anode_output_A=0.5,
            max_spacing_m=3000.0,
        )
        assert spacing_m <= 3000.0

    def test_capped_spacing_is_pitch_of_reported_count(self):
        """100 km at a 3000 m cap needs 34 anodes at 100000/34 m, not 3000 m."""
        spacing_m, n_anodes = calculate_anode_spacing(
            pipeline_length_m=100000.0,
            total_current_demand_A=1.0,
            anode_output_A=1.0,
            max_spacing_m=3000.0,
        )
        assert n_anodes == 34  # ceil(100000 / 3000)
        assert spacing_m == pytest.approx(2941.176470588, rel=1e-12)
        assert spacing_m * n_anodes == pytest.approx(100000.0, rel=1e-12)

    @pytest.mark.parametrize(
        ("length_m", "demand_A", "cap_m", "expected_count"),
        [
            (964.0, 1.0, math.nextafter(192.8, 0.0), 6),
            (964.0, 1.0, 192.8, 5),
            (19.0, 5.0, 3.8, 5),  # Five decimal pitches cover the length exactly.
        ],
    )
    def test_spacing_at_five_anode_boundary(
        self, length_m, demand_A, cap_m, expected_count
    ):
        spacing_m, n_anodes = calculate_anode_spacing(
            pipeline_length_m=length_m,
            total_current_demand_A=demand_A,
            anode_output_A=1.0,
            max_spacing_m=cap_m,
        )
        assert n_anodes == expected_count
        assert spacing_m == length_m / expected_count
        assert spacing_m <= cap_m

    @pytest.mark.parametrize(
        ("demand_A", "output_A", "expected_count"),
        [
            (1.1, 0.1, 11),
            (2.1, 0.3, 7),
            (math.nextafter(1.1, math.inf), 0.1, 12),
        ],
    )
    def test_current_count_uses_round_trip_decimal_values(
        self, demand_A, output_A, expected_count
    ):
        spacing_m, count = calculate_anode_spacing(100.0, demand_A, output_A, 100.0)
        assert count == expected_count
        assert spacing_m == 100.0 / count

    @pytest.mark.parametrize(
        ("length_m", "cap_m", "expected_count"),
        [
            (np.float32(19.0), 3.0, 7),
            (19.0, np.float32(3.0), 7),
            (np.int64(100000), 19.2, 5209),
        ],
    )
    def test_numpy_scalar_spacing(self, length_m, cap_m, expected_count):
        spacing_m, count = calculate_anode_spacing(length_m, 1.0, 1.0, cap_m)
        assert count == expected_count
        assert spacing_m <= float(cap_m)
        assert spacing_m * count == pytest.approx(float(length_m), rel=1e-12)
        assert type(count) is int
        assert type(spacing_m) is float

    @pytest.mark.parametrize(
        ("length_m", "expected_count"), [(100000.0, 34), (2000.0, 1)]
    )
    def test_zero_demand_retains_uniform_capped_spacing(self, length_m, expected_count):
        spacing_m, count = calculate_anode_spacing(length_m, 0.0, 1.0, 3000.0)
        assert count == expected_count
        assert spacing_m == length_m / count
        assert spacing_m <= 3000.0
        assert spacing_m * count == pytest.approx(length_m, rel=1e-12)

    @pytest.mark.parametrize("value", [0.0, -1.0, math.nan, math.inf, -math.inf])
    @pytest.mark.parametrize("name", ["pipeline_length_m", "max_spacing_m", "anode_output_A"])
    def test_positive_inputs_require_finite_positive_values(self, name, value):
        inputs = dict(
            pipeline_length_m=100.0,
            total_current_demand_A=1.0,
            anode_output_A=1.0,
            max_spacing_m=20.0,
        )
        inputs[name] = value
        with pytest.raises(ValueError, match=rf"{name} must be finite and positive"):
            calculate_anode_spacing(**inputs)

    @pytest.mark.parametrize("value", [-1.0, math.nan, math.inf, -math.inf])
    def test_demand_requires_finite_nonnegative_value(self, value):
        with pytest.raises(
            ValueError, match="total_current_demand_A must be finite and non-negative"
        ):
            calculate_anode_spacing(100.0, value, 1.0, 20.0)


# ────────────────────────────────────────────────
# Test soil_resistivity_correction
# ────────────────────────────────────────────────

class TestSoilResistivityCorrection:
    """Tests for soil resistivity correction factors."""

    def test_low_resistivity_correction(self):
        """Low resistivity (< 10 ohm-m) → correction factor > 1."""
        factor = soil_resistivity_correction(5.0)
        assert factor > 1.0

    def test_moderate_resistivity_baseline(self):
        """Moderate resistivity (50 ohm-m) → correction factor near 1."""
        factor = soil_resistivity_correction(50.0)
        assert factor == pytest.approx(1.0, abs=0.2)

    def test_high_resistivity_correction(self):
        """High resistivity (> 200 ohm-m) → correction factor < 1."""
        factor = soil_resistivity_correction(500.0)
        assert factor < 1.0


class TestSoilCorrectionBasisAndDomain:
    """#4276 U5: the (50/rho)^0.3 factor is a project assumption, not ISO 15589-1."""

    def test_basis_is_a_project_assumption(self):
        from digitalmodel.cathodic_protection.pipeline_cp import (
            SOIL_RESISTIVITY_CORRECTION_BASIS,
        )
        assert SOIL_RESISTIVITY_CORRECTION_BASIS.startswith("project assumption")
        doc = soil_resistivity_correction.__doc__
        assert "project assumption" in doc
        assert "per ISO 15589-1" not in doc

    def test_design_result_reports_the_basis(self):
        from digitalmodel.cathodic_protection.pipeline_cp import (
            SOIL_RESISTIVITY_CORRECTION_BASIS,
        )
        params = PipelineCPInput(
            outer_diameter_m=0.6096, wall_thickness_m=0.01905,
            length_m=1000.0, environment=PipelineEnvironment.BURIED_SOIL,
            soil_resistivity_ohm_m=5.0,
        )
        result = design_pipeline_cp(params)
        assert result.soil_resistivity_correction_basis == SOIL_RESISTIVITY_CORRECTION_BASIS
        # Hand value: (50 / 5)^0.3 = 10^0.3 = 1.995262
        assert result.soil_resistivity_correction_factor == pytest.approx(1.9953, abs=1e-12)

    @pytest.mark.parametrize(
        "rho, expected",
        [
            (5.0, 1.9952623149688795),       # 10^0.3, the audit case
            (10 * 5.0, 1.0),                 # on the reference, built by a caller
            (np.int32(50), 1.0),             # NumPy integer on the reference
            (np.float64(500.0), 0.5011872336272722),  # 0.1^0.3
        ],
    )
    def test_values_and_reference_edge(self, rho, expected):
        assert soil_resistivity_correction(rho) == pytest.approx(expected, rel=1e-12)

    def test_reference_as_numpy_integer(self):
        assert soil_resistivity_correction(5.0, np.int32(50)) == pytest.approx(
            10 ** 0.3, rel=1e-12
        )

    @pytest.mark.parametrize(
        "bad",
        [
            0.0, -50.0, float("nan"), float("inf"), True, np.True_, None,
            1 + 0j, "50", np.ma.masked,
        ],
        ids=repr,
    )
    @pytest.mark.parametrize("arg", ["resistivity_ohm_m", "reference_ohm_m"])
    def test_refuses_bad_inputs(self, bad, arg):
        kwargs = {"resistivity_ohm_m": 5.0, "reference_ohm_m": 50.0, arg: bad}
        with pytest.raises((TypeError, ValueError), match=arg):
            soil_resistivity_correction(**kwargs)

    @pytest.mark.parametrize("arg", ["resistivity_ohm_m", "reference_ohm_m"])
    def test_refuses_time_values(self, arg):
        import datetime as dt
        for bad in (dt.timedelta(days=1), dt.datetime(2026, 1, 1)):
            kwargs = {"resistivity_ohm_m": 5.0, "reference_ohm_m": 50.0, arg: bad}
            with pytest.raises((TypeError, ValueError), match=arg):
                soil_resistivity_correction(**kwargs)


# ────────────────────────────────────────────────
# Test check_potential_criteria
# ────────────────────────────────────────────────

class TestCheckPotentialCriteria:
    """Tests for CP potential criteria per NACE SP0169 §6.2."""

    def test_adequate_protection_aerobic(self):
        """Potential of -0.900 V CSE in aerobic soil → protected."""
        result = check_potential_criteria(
            measured_potential_V_CSE=-0.900,
            environment="aerobic",
        )
        assert isinstance(result, CriteriaResult)
        assert result.is_protected is True
        assert result.criterion_V == pytest.approx(-0.850, abs=0.001)

    def test_inadequate_protection_aerobic(self):
        """Potential of -0.750 V CSE in aerobic soil → NOT protected."""
        result = check_potential_criteria(
            measured_potential_V_CSE=-0.750,
            environment="aerobic",
        )
        assert result.is_protected is False

    def test_anaerobic_stricter_criterion(self):
        """Anaerobic (SRB) environment requires -0.950 V CSE."""
        result = check_potential_criteria(
            measured_potential_V_CSE=-0.900,
            environment="anaerobic",
        )
        # -0.900 is more positive than -0.950 → NOT protected
        assert result.is_protected is False
        assert result.criterion_V == pytest.approx(-0.950, abs=0.001)

    def test_anaerobic_adequate(self):
        """Potential of -1.000 V CSE in anaerobic soil → protected."""
        result = check_potential_criteria(
            measured_potential_V_CSE=-1.000,
            environment="anaerobic",
        )
        assert result.is_protected is True

    def test_overprotection_warning(self):
        """Very negative potential (< -1.2 V) should flag overprotection."""
        result = check_potential_criteria(
            measured_potential_V_CSE=-1.300,
            environment="aerobic",
        )
        assert result.is_protected is True
        assert result.is_overprotected is True

    def test_anaerobic_selector_ignores_case_and_whitespace(self):
        """Issue #4276 item 35: 'anaerobic ' must not select the aerobic -0.850 V."""
        result = check_potential_criteria(
            measured_potential_V_CSE=-0.900,
            environment=" Anaerobic ",
        )
        assert result.criterion_V == pytest.approx(-0.950, abs=0.001)
        assert result.is_protected is False
        assert result.environment == "anaerobic"

    def test_string_enum_selects_anaerobic_criterion(self):
        class Soil(str, Enum):
            ANAEROBIC = "anaerobic"

        result = check_potential_criteria(-0.900, environment=Soil.ANAEROBIC)
        assert result == check_potential_criteria(-0.900, environment="anaerobic")
        assert result.is_protected is False

    @pytest.mark.parametrize("environment", ["", "anaerobc", "seawater", None])
    def test_unknown_environment_rejected(self, environment):
        """Issue #4276 item 35: an unknown environment cannot select a criterion."""
        with pytest.raises(ValueError, match="aerobic"):
            check_potential_criteria(
                measured_potential_V_CSE=-0.900,
                environment=environment,
            )


# ────────────────────────────────────────────────
# Test design_pipeline_cp (end-to-end)
# ────────────────────────────────────────────────

class TestDesignPipelineCP:
    """End-to-end pipeline CP design."""

    def test_basic_design(self):
        """Standard buried soil pipeline design."""
        params = PipelineCPInput(
            outer_diameter_m=0.3048,
            wall_thickness_m=0.0127,
            length_m=10000.0,
            environment=PipelineEnvironment.BURIED_SOIL,
            coating_breakdown_factor=0.03,
            soil_resistivity_ohm_m=50.0,
            design_life_years=25.0,
        )
        result = design_pipeline_cp(
            input_params=params,
            anode_output_A=0.5,
        )
        assert isinstance(result, PipelineDesignResult)
        assert result.current_demand_A > 0
        assert result.number_of_anodes >= 1
        assert result.anode_spacing_m > 0
        assert result.protection_criteria.is_protected is True

    def test_anode_count_is_current_only_and_life_charge_not_evaluated(self):
        """Issue #4276 item 34: the count does not establish design-life charge.

        1,000 m2 (D = 1/pi m, L = 1,000 m) in seawater at 100 mA/m2 and
        f_c = 0.10 gives 10 A; 0.5 A per anode gives 20 anodes at 50 m for any
        life. The charge I * 8,760 * T is 87,600 Ah at 1 year and 2,190,000 Ah
        at 25 years; no alloy mass or capacity is an input, so the life check
        is reported as not evaluated.
        """
        results = {}
        for life in (1.0, 25.0):
            params = PipelineCPInput(
                outer_diameter_m=1.0 / math.pi,
                wall_thickness_m=0.0127,
                length_m=1000.0,
                environment=PipelineEnvironment.SUBMERGED_SEAWATER,
                coating_breakdown_factor=0.10,
                soil_resistivity_ohm_m=50.0,
                design_life_years=life,
            )
            results[life] = design_pipeline_cp(input_params=params, anode_output_A=0.5)

        for life, expected_Ah in ((1.0, 87_600.0), (25.0, 2_190_000.0)):
            result = results[life]
            assert result.current_demand_A == pytest.approx(10.0)
            assert result.number_of_anodes == 20
            assert result.anode_spacing_m == pytest.approx(50.0)
            assert result.design_life_years == pytest.approx(life)
            assert result.required_charge_Ah == pytest.approx(expected_Ah)
            assert result.design_life_charge_check == "NOT_EVALUATED"
