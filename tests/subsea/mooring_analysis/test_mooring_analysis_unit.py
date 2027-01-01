#!/usr/bin/env python3
"""
Unit Tests for Mooring Analysis Module

Tests core functionality including:
- Catenary analysis
- Mooring design verification
- Environmental load calculations
- OrcaFlex model generation
"""

import math

import pytest
import numpy as np
from dataclasses import replace
from pathlib import Path

from digitalmodel.mooring_analysis import (
    # Models
    MooringLineProperties,
    AnchorProperties,
    MooringLine,
    EnvironmentalConditions,
    VesselParticulars,
    MooringSystem,
    DesignLoadCase,
    MooringType,
    LineType,
    ConditionType,

    # Analyzers
    CatenaryAnalyzer,
    MooringDesigner,
    OrcaFlexModelGenerator,

    # Material library
    CHAIN_R3_84MM,
    POLYESTER_140MM,
    get_material,
)


class TestMooringLineProperties:
    """Test mooring line properties and material library"""

    def test_create_chain_segment(self):
        """Test creating chain line segment"""
        chain = MooringLineProperties(
            line_type=LineType.CHAIN,
            length=400.0,
            diameter=84.0,
            mbl=8500.0,
            weight_water=145.0,
            ea=850000.0
        )

        assert chain.line_type == LineType.CHAIN
        assert chain.length == 400.0
        assert chain.mbl == 8500.0

    def test_create_polyester_segment(self):
        """Test creating polyester line segment"""
        polyester = MooringLineProperties(
            line_type=LineType.POLYESTER,
            length=200.0,
            diameter=140.0,
            mbl=7200.0,
            weight_water=-8.0,  # Buoyant
            ea=180000.0
        )

        assert polyester.line_type == LineType.POLYESTER
        assert polyester.weight_water < 0  # Buoyant

    def test_material_library(self):
        """Test accessing material library"""
        chain = get_material('chain_r3_84')
        assert chain.diameter == 84.0
        # Grade formula 0.0223 x 84^2 x (44 - 0.08 x 84) (#5434); was 8500.
        assert chain.mbl == pytest.approx(0.0223 * 84**2 * (44 - 0.08 * 84), abs=1e-3)

        polyester = get_material('polyester_140')
        assert polyester.diameter == 140.0


class TestMooringLine:
    """Test mooring line configuration"""

    @pytest.fixture
    def sample_line(self):
        """Create sample mooring line"""
        chain = replace(CHAIN_R3_84MM, length=400.0)

        anchor = AnchorProperties(
            anchor_type="suction_pile",
            holding_capacity=5000.0,
            location=(400.0, 0.0, -100.0)
        )

        return MooringLine(
            line_id="ML1",
            segments=[chain],
            anchor=anchor,
            fairlead_location=(20.0, 0.0, -10.0),
            pretension=500.0
        )

    def test_create_mooring_line(self, sample_line):
        """Test creating mooring line"""
        assert sample_line.line_id == "ML1"
        assert len(sample_line.segments) == 1
        assert sample_line.pretension == 500.0

    def test_total_length(self, sample_line):
        """Test total line length calculation"""
        assert sample_line.total_length == 400.0

    def test_min_mbl(self, sample_line):
        """Test minimum breaking load"""
        assert sample_line.min_mbl == pytest.approx(0.0223 * 84**2 * (44 - 0.08 * 84), abs=1e-3)


class TestCatenaryAnalyzer:
    """Test catenary analysis"""

    @pytest.fixture
    def analyzer(self):
        """Create catenary analyzer"""
        return CatenaryAnalyzer(water_depth=100.0)

    @pytest.fixture
    def chain_segment(self):
        """Create chain segment"""
        chain = replace(CHAIN_R3_84MM, length=500.0)
        return chain

    def test_solve_catenary_basic(self, analyzer, chain_segment):
        """Test basic catenary solution"""
        result = analyzer.solve_catenary(
            chain_segment,
            horizontal_tension=1000.0,
            vertical_height=100.0
        )

        assert result.horizontal_tension == 1000.0
        assert result.fairlead_tension > result.horizontal_tension
        assert result.touchdown_tension == result.horizontal_tension
        assert result.arc_length > 0
        assert result.horizontal_distance > 0

    def test_catenary_angle_positive(self, analyzer, chain_segment):
        """Test fairlead angle is positive"""
        result = analyzer.solve_catenary(
            chain_segment,
            horizontal_tension=1000.0
        )

        assert result.fairlead_angle > 0
        assert result.fairlead_angle < 90

    def test_catenary_tension_relationship(self, analyzer, chain_segment):
        """Test tension relationships"""
        result = analyzer.solve_catenary(
            chain_segment,
            horizontal_tension=1000.0
        )

        # Fairlead tension > horizontal tension (due to weight)
        assert result.fairlead_tension > result.horizontal_tension
        # Touchdown tension = horizontal tension
        assert abs(result.touchdown_tension - result.horizontal_tension) < 0.1

    def test_grounded_length(self, analyzer, chain_segment):
        """Test grounded length calculation"""
        result = analyzer.solve_catenary(
            chain_segment,
            horizontal_tension=500.0  # Lower tension = more grounded
        )

        # Some line should be on seabed
        assert result.grounded_length >= 0
        assert result.arc_length + result.grounded_length <= chain_segment.length + 1.0

    def test_solve_for_target_tension(self, analyzer, chain_segment):
        """Test solving for target fairlead tension"""
        # #4278 item 5: the target was 2000 kN, which needs a suspended arc
        # s = 520.773 m on this 500 m line, so the line lifts off and the test
        # passed only through that defect. At 1500 kN, w = 1.42245 kN/m and
        # z = 100 m give H = 1357.755 kN, a = 954.519 m and
        # s = sqrt(z*(z + 2a)) = 448.223 m < 500 m, so the line stays grounded.
        target_tension = 1500.0

        result = analyzer.solve_for_horizontal_tension(
            chain_segment,
            target_fairlead_tension=target_tension,
            tolerance=1.0
        )

        assert abs(result.fairlead_tension - target_tension) < 5.0
        assert result.arc_length == pytest.approx(448.223, abs=1e-3)

    def test_solve_for_target_tension_lifted_off_rejected(self, analyzer, chain_segment):
        """#4278 item 5: 2000 kN needs s = 520.773 m on a 500 m line."""
        with pytest.raises(ValueError, match="exceeds the available line length"):
            analyzer.solve_for_horizontal_tension(
                chain_segment,
                target_fairlead_tension=2000.0,
                tolerance=1.0
            )

        # The same suspended arc fits a 550 m line.
        result = analyzer.solve_for_horizontal_tension(
            replace(chain_segment, length=550.0), target_fairlead_tension=2000.0
        )
        assert result.fairlead_tension == pytest.approx(2000.0)
        assert result.arc_length == pytest.approx(520.773, abs=1e-3)

    def test_catenary_stiffness(self, analyzer, chain_segment):
        """Test stiffness calculation"""
        result = analyzer.solve_catenary(
            chain_segment,
            horizontal_tension=1000.0
        )

        stiffness = analyzer.calculate_stiffness(chain_segment, result)

        # #4278 item 54: hand values, not positivity. w = 145 kg/m x 9.81 =
        # 1.42245 kN/m, z = 100 m, H = 1000 kN: a = H/w, s = sqrt(z^2 + 2az).
        # Grounded reach x = L - s + a acosh(1 + z/a) at fixed z and L gives
        # dH/dX = w / [acosh(1 + z/a) - 2z/s] (item 6 audit derivation).
        w = 145.0 * 9.81 / 1000.0
        a = 1000.0 / w
        s = math.sqrt(100.0**2 + 2.0 * a * 100.0)
        k_geom = w / (math.acosh(1.0 + 100.0 / a) - 2.0 * 100.0 / s)
        k_elastic = 850000.0 / chain_segment.length
        assert stiffness.geometric_stiffness == pytest.approx(k_geom, rel=1e-9)
        assert stiffness.elastic_stiffness == pytest.approx(k_elastic, rel=1e-9)
        assert stiffness.horizontal_stiffness == pytest.approx(
            1.0 / (1.0 / k_geom + 1.0 / k_elastic), rel=1e-9
        )
        assert stiffness.vertical_stiffness > 0

    def test_touchdown_check(self, analyzer, chain_segment):
        """Lift-off boundary, #4278 items 4 and 54.

        L = 500 m, z = 100 m: a = (L^2 - z^2)/(2z) = 1200 m, lift-off tension
        a w = 1706.94 kN, reach a acosh(1 + z/a) = 486.558 m.
        """
        w = 145.0 * 9.81 / 1000.0
        a = (500.0**2 - 100.0**2) / (2.0 * 100.0)
        reach = a * math.acosh(1.0 + 100.0 / a)
        assert reach == pytest.approx(486.558, abs=5e-4)

        check = analyzer.check_touchdown(chain_segment, horizontal_distance=300.0)
        assert check['has_touchdown'] is True
        assert check['min_horizontal_tension'] == pytest.approx(a * w, rel=1e-12)
        assert check['max_horizontal_reach'] == pytest.approx(reach, rel=1e-12)
        beyond = analyzer.check_touchdown(chain_segment, horizontal_distance=490.0)
        assert beyond['has_touchdown'] is False


class TestEnvironmentalLoads:
    """Test environmental load calculations"""

    @pytest.fixture
    def vessel(self):
        """Create sample vessel"""
        return VesselParticulars(
            vessel_type="tanker",
            length=280.0,
            beam=46.0,
            draft=17.5,
            displacement=150000.0,
            windage_area=6000.0
        )

    @pytest.fixture
    def environment(self):
        """Create environmental conditions"""
        return EnvironmentalConditions(
            wave_hs=8.0,
            wave_tp=12.0,
            wave_direction=0.0,
            current_speed=1.0,
            current_direction=0.0,
            wind_speed=20.0,
            wind_direction=0.0,
            return_period=100
        )

    @pytest.fixture
    def designer(self, vessel):
        """Designer whose system carries the test vessel; no lines are needed."""
        return MooringDesigner(MooringSystem(
            system_type=MooringType.SPREAD,
            water_depth=100.0,
            lines=[],
            vessel=vessel
        ))

    # #4278 item 54: these tests call the force calculation. Expected values
    # use the designer's stated formulas with rho_water = 1025 kg/m3,
    # rho_air = 1.225 kg/m3, g = 9.81 m/s2 and unit drag coefficients.

    def test_wave_drift_force(self, designer, environment):
        """Wave drift F = rho g Hs² B R² / 16 (#4864); doubling Hs quadruples it."""
        loads = designer.calculate_environmental_loads(environment)
        # 1025 * 9.81 * 8.0**2 * 46.0 * 1.0**2 / 16 / 1000
        assert loads.wave_drift_force == pytest.approx(1850.166, rel=1e-9)

        doubled = designer.calculate_environmental_loads(
            replace(environment, wave_hs=16.0))
        assert doubled.wave_drift_force == pytest.approx(
            4 * loads.wave_drift_force, rel=1e-12)

    def test_wave_drift_force_is_the_full_reflection_bound_4864(
            self, designer, environment):
        """Issue #4864 case: Hs 14.5 m on a 42 m beam gives 5.6 MN, not 44 MN."""
        vessel = replace(designer.system.vessel, beam=42.0)
        loads = designer.calculate_environmental_loads(
            replace(environment, wave_hs=14.5), vessel)
        # 1025 * 9.81 * 14.5**2 * 42 / 16 / 1000 = 5549.555 kN
        assert loads.wave_drift_force == pytest.approx(5549.555, rel=1e-6)
        old_form = 0.5 * 1025 * 9.81 * 14.5**2 * 42.0 / 1000
        assert old_form / loads.wave_drift_force == pytest.approx(8.0, rel=1e-12)

    def test_wave_drift_force_scales_with_reflection_squared(
            self, designer, environment):
        full = designer.calculate_environmental_loads(environment)
        half = designer.calculate_environmental_loads(
            environment, wave_drift_reflection=0.5)
        none = designer.calculate_environmental_loads(
            environment, wave_drift_reflection=0.0)
        assert half.wave_drift_force == pytest.approx(
            0.25 * full.wave_drift_force, rel=1e-12)
        assert none.wave_drift_force == 0.0

    @pytest.mark.parametrize("bad", [-0.1, 1.1, float("nan")])
    def test_wave_drift_reflection_outside_unit_interval_raises(
            self, designer, environment, bad):
        with pytest.raises(ValueError, match="wave_drift_reflection"):
            designer.calculate_environmental_loads(
                environment, wave_drift_reflection=bad)

    def test_current_force(self, designer, environment):
        """Current F = 0.5 rho Cd (L T) V²; doubling V quadruples it."""
        loads = designer.calculate_environmental_loads(environment)
        # 0.5 * 1025 * 1.0 * (280.0 * 17.5) * 1.0**2 / 1000
        assert loads.current_force == pytest.approx(2511.25, rel=1e-9)

        doubled = designer.calculate_environmental_loads(
            replace(environment, current_speed=2.0))
        assert doubled.current_force == pytest.approx(
            4 * loads.current_force, rel=1e-12)

    def test_wind_force(self, designer, environment):
        """Wind F = 0.5 rho_air Cd A V²; doubling V quadruples it."""
        loads = designer.calculate_environmental_loads(environment)
        # 0.5 * 1.225 * 1.0 * 6000.0 * 20.0**2 / 1000
        assert loads.wind_force == pytest.approx(1470.0, rel=1e-9)

        doubled = designer.calculate_environmental_loads(
            replace(environment, wind_speed=40.0))
        assert doubled.wind_force == pytest.approx(
            4 * loads.wind_force, rel=1e-12)


class TestMooringDesigner:
    """Test mooring design and verification"""

    @pytest.fixture
    def simple_system(self):
        """Create simple 4-line mooring system"""
        chain = replace(CHAIN_R3_84MM, length=500.0)

        vessel = VesselParticulars(
            vessel_type="fpso",
            length=250.0,
            beam=42.0,
            draft=16.0,
            displacement=120000.0,
            windage_area=5000.0
        )

        lines = []
        for i in range(4):
            angle = i * 90.0
            angle_rad = np.radians(angle)
            # #4278 item 10 (desk ruling): reach 430 m. The 500 m line with a
            # 90 m rise has a grounded range of L - z = 410 m (H -> 0) to
            # 489.13 m at lift-off (a = 1343.889 m). The former 400 m anchor
            # radius gave 380 m, a slack line that passed only via a fallback.
            anchor_r = 450.0
            fairlead_r = 20.0

            anchor = AnchorProperties(
                anchor_type="drag",
                holding_capacity=4000.0,
                location=(anchor_r * np.cos(angle_rad), anchor_r * np.sin(angle_rad), -100.0)
            )

            line = MooringLine(
                line_id=f"ML{i+1}",
                segments=[chain],
                anchor=anchor,
                fairlead_location=(fairlead_r * np.cos(angle_rad), fairlead_r * np.sin(angle_rad), -10.0),
                pretension=500.0
            )
            lines.append(line)

        return MooringSystem(
            system_type=MooringType.SPREAD,
            water_depth=100.0,
            lines=lines,
            vessel=vessel
        )

    @pytest.fixture
    def environment(self):
        """Create environmental conditions"""
        return EnvironmentalConditions(
            wave_hs=6.0,
            wave_tp=11.0,
            wave_direction=0.0,
            current_speed=0.8,
            current_direction=0.0,
            wind_speed=15.0,
            wind_direction=0.0
        )

    def test_create_designer(self, simple_system):
        """Test creating mooring designer"""
        designer = MooringDesigner(simple_system)
        assert designer.system == simple_system
        assert designer.analyzer.water_depth == 100.0

    def test_environmental_loads(self, simple_system, environment):
        """Test environmental load calculation"""
        designer = MooringDesigner(simple_system)
        loads = designer.calculate_environmental_loads(environment)

        assert loads.wave_drift_force > 0
        assert loads.current_force > 0
        assert loads.wind_force > 0
        assert loads.total_force > 0
        assert loads.total_force >= max(loads.wave_drift_force, loads.current_force, loads.wind_force)

    def test_analyze_intact_condition(self, simple_system, environment):
        """Test intact condition analysis"""
        designer = MooringDesigner(simple_system)

        load_case = DesignLoadCase(
            name="intact_test",
            condition=ConditionType.INTACT,
            environment=environment
        )

        results = designer.analyze_intact_condition(load_case)

        assert len(results) == 4  # 4 lines
        for result in results:
            assert result.max_tension > 0
            assert result.safety_factor > 0
            assert result.utilization > 0
            assert isinstance(result.passes, bool)

    @pytest.mark.parametrize(
        "entry_point, condition",
        [
            ("analyze_line_tension", ConditionType.INTACT),
            ("analyze_intact_condition", ConditionType.INTACT),
            ("analyze_damaged_condition", ConditionType.DAMAGED),
            ("analyze_all_conditions", ConditionType.INTACT),
            ("analyze_all_conditions", ConditionType.DAMAGED),
            ("analyze_all_conditions", ConditionType.TRANSIENT),
        ],
    )
    def test_buoyant_line_rejection_reaches_public_api(
        self, simple_system, environment, entry_point, condition,
    ):
        """The synthetic 500 m buoyant line must never yield a passing design.

        Pretension is 500 kN, vertical span 90 m, and horizontal separation
        380 m. The unsupported touchdown model must raise through every entry
        point, including a damaged case where the buoyant line survives.
        """
        buoyant_line = simple_system.lines[1]
        buoyant_line.segments = [replace(POLYESTER_140MM, length=500.0, weight_water=-8.0)]
        designer = MooringDesigner(simple_system)
        load_case = DesignLoadCase(
            name="buoyant_touchdown", condition=condition,
            environment=environment, damaged_line_id="ML1",
        )

        message = (
            "peak tension" if condition == ConditionType.TRANSIENT
            else "positive submerged weight"
        )
        with pytest.raises(ValueError, match=message):
            if entry_point == "analyze_line_tension":
                designer.analyze_line_tension(buoyant_line, (0.0, 0.0, 0.0))
            elif entry_point == "analyze_all_conditions":
                designer.analyze_all_conditions([load_case])
            else:
                getattr(designer, entry_point)(load_case)

    def test_analyze_damaged_condition(self, simple_system, environment):
        """Test damaged condition analysis"""
        designer = MooringDesigner(simple_system)

        load_case = DesignLoadCase(
            name="damaged_test",
            condition=ConditionType.DAMAGED,
            environment=environment,
            damaged_line_id="ML1"
        )

        results = designer.analyze_damaged_condition(load_case)

        assert [result.line_id for result in results] == ["ML2", "ML3", "ML4"]
        for result in results:
            assert result.max_tension > 0
            # Damaged condition has lower SF requirement
            assert result.details['condition'] == 'damaged'

    @pytest.mark.parametrize("matches", [0, 2])
    def test_damaged_case_requires_one_matching_line(self, simple_system, environment, matches):
        for line in simple_system.lines[:matches]:
            line.line_id = "failed"
        case = DesignLoadCase(
            "damage", ConditionType.DAMAGED, environment, damaged_line_id="failed"
        )

        with pytest.raises(ValueError, match="failed.*exactly one"):
            MooringDesigner(simple_system).analyze_all_conditions([case])

    def test_transient_requires_applicable_strength_criterion(self, simple_system, environment, monkeypatch):
        designer = MooringDesigner(simple_system)
        for line in simple_system.lines:
            line.segments = [replace(line.segments[0], mbl=120.0)]
        monkeypatch.setattr(
            designer, "analyze_line_tension", lambda line, offset, factor: 50.0 * factor
        )
        intact = DesignLoadCase("intact", ConditionType.INTACT, environment)
        transient = DesignLoadCase("transient", ConditionType.TRANSIENT, environment)

        rows = designer.analyze_all_conditions([intact], dynamic_factor=2.0)
        assert [row.line_id for row in rows] == [line.line_id for line in simple_system.lines]
        for row in rows:
            assert row.details["condition"] == "intact"
            assert row.details["dynamic_factor"] == 2.0
            assert row.max_tension == 100.0
            assert row.min_mbl_required == pytest.approx(167.0)
            assert row.passes is False

        with pytest.raises(ValueError, match="transient strength criterion"):
            designer.analyze_all_conditions([intact, transient], dynamic_factor=2.0)

    @pytest.mark.parametrize(
        "entry_point",
        ["analyze_all_conditions", "analyze_intact_condition", "analyze_damaged_condition"],
    )
    def test_line_break_transient_requires_survivor_peaks(
        self, simple_system, environment, monkeypatch, entry_point,
    ):
        designer = MooringDesigner(simple_system)
        case = DesignLoadCase("line loss", ConditionType.TRANSIENT, environment, damaged_line_id="ML1")

        def reject_static_estimate(*args):
            pytest.fail("A static line estimate was requested for a line-break transient")

        monkeypatch.setattr(designer, "analyze_line_tension", reject_static_estimate)
        with pytest.raises(ValueError, match="ML1.*peak tension.*surviving lines"):
            if entry_point == "analyze_all_conditions":
                designer.analyze_all_conditions([case])
            else:
                getattr(designer, entry_point)(case)

    def test_safety_factors(self, simple_system):
        """Test safety factor requirements"""
        designer = MooringDesigner(simple_system)

        # Intact condition
        assert designer.SAFETY_FACTORS[ConditionType.INTACT]['dynamic'] == 1.67
        # Damaged condition
        assert designer.SAFETY_FACTORS[ConditionType.DAMAGED]['dynamic'] == 1.25
        # Transient
        assert designer.SAFETY_FACTORS[ConditionType.TRANSIENT]['dynamic'] == 1.05

    def test_design_summary(self, simple_system, environment):
        """Test design summary generation"""
        designer = MooringDesigner(simple_system)

        load_case = DesignLoadCase(
            name="test_case",
            condition=ConditionType.INTACT,
            environment=environment
        )

        results = designer.analyze_intact_condition(load_case)
        summary = designer.generate_design_summary(results)

        assert 'overall_status' in summary
        assert 'min_safety_factor' in summary
        assert 'max_utilization' in summary
        assert 'critical_line' in summary


class TestOrcaFlexModelGenerator:
    """Test OrcaFlex model generation"""

    @pytest.fixture
    def simple_system(self):
        """Create simple mooring system"""
        chain = replace(CHAIN_R3_84MM, length=400.0)

        vessel = VesselParticulars(
            vessel_type="tanker",
            length=200.0,
            beam=40.0,
            draft=15.0,
            displacement=100000.0,
            windage_area=4000.0
        )

        anchor = AnchorProperties(
            anchor_type="pile",
            holding_capacity=5000.0,
            location=(300.0, 0.0, -80.0)
        )

        line = MooringLine(
            line_id="ML1",
            segments=[chain],
            anchor=anchor,
            fairlead_location=(15.0, 0.0, -8.0),
            pretension=400.0
        )

        return MooringSystem(
            system_type=MooringType.CALM,
            water_depth=80.0,
            lines=[line],
            vessel=vessel
        )

    def test_create_generator(self, simple_system):
        """Test creating OrcaFlex model generator"""
        generator = OrcaFlexModelGenerator(simple_system)
        assert generator.system == simple_system

    def test_generate_line_type(self, simple_system):
        """Test line type generation"""
        generator = OrcaFlexModelGenerator(simple_system)
        chain = simple_system.lines[0].segments[0]

        line_type = generator.generate_line_type(chain)

        assert 'Name' in line_type
        assert 'OD' in line_type
        assert 'EA' in line_type
        assert 'MBL' in line_type
        assert line_type['EA'] > 0

    def test_generate_line_data(self, simple_system):
        """Test line data generation"""
        generator = OrcaFlexModelGenerator(simple_system)
        line = simple_system.lines[0]

        line_data = generator.generate_line_data(line)

        assert line_data['Name'] == 'ML1'
        assert 'EndAX' in line_data  # Anchor
        assert 'EndBX' in line_data  # Fairlead
        assert len(line_data['LineType']) == len(line.segments)

    def test_generate_vessel_data(self, simple_system):
        """Test vessel data generation"""
        generator = OrcaFlexModelGenerator(simple_system)
        vessel_data = generator.generate_vessel_data()

        assert 'Name' in vessel_data
        assert 'Length' in vessel_data
        assert vessel_data['Length'] == 200.0

    def test_generate_environment_data(self, simple_system):
        """Test environment data generation"""
        generator = OrcaFlexModelGenerator(simple_system)
        env_data = generator.generate_environment_data()

        assert 'WaterDepth' in env_data
        assert env_data['WaterDepth'] == 80.0
        # te/m^3: OrcaFlex SI units are m, te, kN; 1025.0 was the old mixed-unit value (#4278 item 24).
        assert env_data['WaterDensity'] == 1.025

    def test_generate_model_dict(self, simple_system):
        """Test complete model dictionary generation"""
        generator = OrcaFlexModelGenerator(simple_system)
        model = generator.generate_model_dict()

        assert 'General' in model
        assert 'Environment' in model
        assert 'Vessel' in model
        assert 'LineTypes' in model
        assert 'Lines' in model
        assert len(model['Lines']) == 1

    def test_export_error_preserves_model(self, simple_system, tmp_path):
        from yaml.representer import RepresenterError

        generator = OrcaFlexModelGenerator(simple_system)
        path = tmp_path / "model.yml"
        generator.generate_model_yml(str(path))
        original = path.read_bytes()
        simple_system.lines[0].segments[0].ea = np.float64(850000)
        with pytest.raises(RepresenterError):
            generator.generate_model_yml(str(path))
        assert path.read_bytes() == original

    def test_generate_model_yml(self, simple_system, tmp_path):
        """Test YAML model file generation"""
        generator = OrcaFlexModelGenerator(simple_system)
        output_file = tmp_path / "mooring_model.yml"

        result_path = generator.generate_model_yml(str(output_file))

        assert Path(result_path).exists()
        assert output_file.exists()


class TestDesignLoadCase:
    """Test design load case configuration"""

    def test_create_intact_load_case(self):
        """Test creating intact load case"""
        env = EnvironmentalConditions(
            wave_hs=7.0,
            wave_tp=11.0,
            wave_direction=0.0,
            current_speed=0.9,
            current_direction=0.0,
            wind_speed=18.0,
            wind_direction=0.0
        )

        load_case = DesignLoadCase(
            name="intact_100yr",
            condition=ConditionType.INTACT,
            environment=env
        )

        assert load_case.condition == ConditionType.INTACT
        assert load_case.safety_factor_required == 1.67

    def test_create_damaged_load_case(self):
        """Test creating damaged load case"""
        env = EnvironmentalConditions(
            wave_hs=7.0,
            wave_tp=11.0,
            wave_direction=0.0,
            current_speed=0.9,
            current_direction=0.0,
            wind_speed=18.0,
            wind_direction=0.0
        )

        load_case = DesignLoadCase(
            name="damaged_100yr",
            condition=ConditionType.DAMAGED,
            environment=env,
            damaged_line_id="ML1"
        )

        assert load_case.condition == ConditionType.DAMAGED
        assert load_case.safety_factor_required == 1.25
        assert load_case.damaged_line_id == "ML1"


if __name__ == "__main__":
    pytest.main([__file__, "-v"])
