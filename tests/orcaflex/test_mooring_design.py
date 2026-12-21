"""Tests for digitalmodel.orcaflex.mooring_design module."""

import math

import pytest

from digitalmodel.orcaflex.mooring_design import (
    CatenaryResult,
    MOORING_MATERIAL_LIBRARY,
    MooringLineDesign,
    MooringLineSegment,
    SpreadMooringConfig,
    TurretMooringConfig,
    calculate_pretension,
    estimate_line_length,
    solve_catenary,
)


class TestCatenary:
    """Tests for catenary equation solver."""

    def test_basic_catenary_solution(self):
        """Catenary should produce valid tensions and geometry."""
        result = solve_catenary(
            water_depth=500.0,
            line_length=1200.0,
            submerged_weight_per_m=1000.0,
        )
        assert isinstance(result, CatenaryResult)
        assert result.horizontal_tension > 0
        assert result.top_tension > result.horizontal_tension
        assert result.top_angle > 0
        assert result.suspended_length > 0

    def test_catenary_grounded_length(self):
        """With determinate pretension and long line, some should be grounded."""
        result = solve_catenary(
            water_depth=200.0,
            line_length=1000.0,
            submerged_weight_per_m=800.0,
            pretension=500.0,
        )
        assert result.grounded_length > 0

    def test_no_pretension_uses_all_suspended_estimate(self):
        """Without pretension or anchor radius, long-line grounding is undefined."""
        result = solve_catenary(
            water_depth=200.0,
            line_length=1000.0,
            submerged_weight_per_m=800.0,
        )
        assert result.suspended_length == pytest.approx(1000.0)
        assert result.grounded_length == pytest.approx(0.0)

    def test_catenary_short_line_raises(self):
        """Line shorter than water depth should raise ValueError."""
        with pytest.raises(ValueError, match="must exceed"):
            solve_catenary(
                water_depth=1000.0,
                line_length=500.0,
                submerged_weight_per_m=500.0,
            )

    def test_catenary_with_pretension(self):
        """Solving with pretension should give consistent result."""
        result = solve_catenary(
            water_depth=500.0,
            line_length=1500.0,
            submerged_weight_per_m=1000.0,
            pretension=800.0,
        )
        assert result.horizontal_tension > 0
        assert result.top_tension > 0
        assert result.top_tension == pytest.approx(800.0)

    def test_catenary_rejects_impossible_low_pretension(self):
        """Pretension must exceed the suspended vertical line weight."""
        with pytest.raises(ValueError, match="exceed suspended line weight"):
            solve_catenary(
                water_depth=200.0,
                line_length=1000.0,
                submerged_weight_per_m=800.0,
                pretension=100.0,
            )


class TestMooringLineDesign:
    """Tests for mooring line preliminary design."""

    def test_default_design_total_length(self):
        """Default design should have reasonable total length."""
        design = MooringLineDesign()
        assert design.total_length > 2000  # 150 + 1800 + 300 = 2250

    def test_estimate_catenary(self):
        """Catenary estimate should return valid result."""
        # Average w = 0.248 kN/m, rise h = 1490 m, L = 2250 m: the grounded
        # model holds up to T = w (h + (L^2 - h^2)/(2h)) = 606.07 kN. The former
        # 1500 kN gave a 3975 m suspended arc on a 2250 m line (#4278 item 5).
        design = MooringLineDesign(
            water_depth=1500.0,
            target_pretension=500.0,
        )
        result = design.estimate_catenary()
        assert result.horizontal_tension > 0
        assert result.suspended_length <= design.total_length

    def test_lift_off_pretension_is_rejected(self):
        design = MooringLineDesign(water_depth=1500.0, target_pretension=1500.0)
        with pytest.raises(ValueError, match="lifts off"):
            design.estimate_catenary()

    def test_mbl_check(self):
        """MBL check should return utilisation ratios."""
        design = MooringLineDesign()
        utils = design.check_mbl(max_tension_kn=3000.0)
        for key, val in utils.items():
            assert 0 < val < 1.0  # should not exceed MBL at 3000 kN


# Default segments with a pretension inside the grounded model's 606.07 kN
# lift-off limit (see test_estimate_catenary).
FEASIBLE = MooringLineDesign(target_pretension=500.0)


class TestSpreadMooring:
    """Tests for spread mooring layout."""

    def test_unknown_material_prevents_layout(self):
        design = MooringLineDesign(
            water_depth=100.0,
            segments=[MooringLineSegment(material_key="unknown", length=1000.0)],
        )
        config = SpreadMooringConfig(line_design=design)
        with pytest.raises(ValueError, match="Material 'unknown' not found"):
            config.generate_layout()

    def test_layout_line_count(self):
        """Layout should generate correct number of lines."""
        config = SpreadMooringConfig(num_lines=12, num_groups=4, line_design=FEASIBLE)
        layout = config.generate_layout()
        assert len(layout) == 12

    def test_layout_azimuths_cover_360(self):
        """Lines should span approximately 360 degrees."""
        config = SpreadMooringConfig(num_lines=8, num_groups=4, line_design=FEASIBLE)
        layout = config.generate_layout()
        azimuths = [l["azimuth_deg"] for l in layout]
        assert min(azimuths) < 10
        assert max(azimuths) > 260

    def test_anchor_positions_nonzero(self):
        """Anchor positions should be at non-zero distances."""
        config = SpreadMooringConfig(num_lines=4, num_groups=4, line_design=FEASIBLE)
        layout = config.generate_layout()
        for line in layout:
            assert line["anchor_radius"] > 0

    def test_anchor_radius_matches_hand_calculated_catenary(self, monkeypatch):
        """Four anchors follow the independent grounded-catenary reach."""
        material_key = "R4_84mm_chain"
        material = MOORING_MATERIAL_LIBRARY[material_key].model_copy(
            update={"submerged_weight": 1000.0}
        )
        monkeypatch.setitem(MOORING_MATERIAL_LIBRARY, material_key, material)
        design = MooringLineDesign(
            water_depth=100.0,
            fairlead_depth=0.0,
            target_pretension=200.0,
            segments=[MooringLineSegment(material_key=material_key, length=300.0)],
        )
        config = SpreadMooringConfig(
            num_lines=4, num_groups=4, water_depth=100.0, line_design=design
        )
        # H = T - w*h = 100 kN; a = H/w = 100 m.
        expected_radius = 300.0 - 100.0 * math.sqrt(3.0) + 100.0 * math.acosh(2.0)
        layout = config.generate_layout()
        assert len(layout) == config.num_lines
        for line in layout:
            # The estimator and each coordinate are rounded to two decimals.
            assert line["anchor_radius"] == pytest.approx(expected_radius, abs=0.01)
            distance = math.hypot(line["anchor_x"], line["anchor_y"])
            assert distance == pytest.approx(expected_radius, abs=0.01)


class TestTurretMooring:
    """Tests for turret mooring layout."""

    @pytest.mark.parametrize("length, radius", [(100.0, 0.0), (125.0, 75.0)])
    def test_taut_anchor_radius(self, length, radius):
        config = TurretMooringConfig(water_depth=100.0, line_length=length)
        layout = config.generate_layout()
        assert len(layout) == config.num_lines
        for line in layout:
            assert line["anchor_radius"] == radius
            if radius == 0.0:
                assert line["anchor_x"] == 0.0
                assert line["anchor_y"] == 0.0
            distance = math.hypot(line["anchor_x"], line["anchor_y"])
            assert distance == pytest.approx(radius, abs=0.1)

    def test_line_shorter_than_depth_prevents_layout(self):
        config = TurretMooringConfig(water_depth=100.0, line_length=99.0)
        with pytest.raises(ValueError, match="line length.*water depth"):
            config.generate_layout()

    def test_turret_layout_count(self):
        """Turret layout should have correct number of lines."""
        config = TurretMooringConfig(num_lines=9)
        layout = config.generate_layout()
        assert len(layout) == 9

    def test_turret_even_spacing(self):
        """Lines should be evenly spaced around 360 degrees."""
        config = TurretMooringConfig(num_lines=6)
        layout = config.generate_layout()
        azimuths = sorted([l["azimuth_deg"] for l in layout])
        spacing = [azimuths[i + 1] - azimuths[i] for i in range(len(azimuths) - 1)]
        for s in spacing:
            assert s == pytest.approx(60.0, abs=0.1)


class TestUtilityFunctions:
    """Tests for utility functions."""

    def test_estimate_line_length(self):
        """Line length estimate should be water_depth * scope_ratio."""
        length = estimate_line_length(
            water_depth=1000.0, scope_ratio=3.0, catenary=False
        )
        assert length == pytest.approx(3000.0)

    def test_estimate_line_length_with_catenary(self):
        """With catenary flag, should add 10% extra."""
        length = estimate_line_length(
            water_depth=1000.0, scope_ratio=3.0, catenary=True
        )
        assert length == pytest.approx(3300.0)

    def test_material_library_has_properties(self):
        """Material library should have MBL and stiffness."""
        chain = MOORING_MATERIAL_LIBRARY["R4_84mm_chain"]
        assert chain.mbl > 0
        assert chain.axial_stiffness > 0
        assert chain.submerged_weight > 0


class TestSolveCatenaryLiftOff:
    """#4278 item 5: grounded closed form needs s + L_b = L, L_b >= 0.

    Hand values (Irvine, Cable Structures, 1981): depth 100 m, w = 1 kN/m,
    T = 200 kN gives H = T - w h = 100 kN, a = 100 m, s = sqrt(h^2 + 2 a h)
    = 173.205 m and x_s = a acosh(1 + h/a) = 131.696 m.
    """

    def test_line_shorter_than_suspended_arc_is_rejected(self):
        with pytest.raises(ValueError, match="lifts off"):
            solve_catenary(100.0, 150.0, 1000.0, 0.0, pretension=200.0)

    def test_grounded_line_closes(self):
        result = solve_catenary(100.0, 300.0, 1000.0, 0.0, pretension=200.0)
        assert result.horizontal_tension == pytest.approx(100.0)
        assert result.suspended_length == pytest.approx(173.21, abs=0.01)
        assert result.grounded_length == pytest.approx(126.79, abs=0.01)
        assert result.anchor_radius == pytest.approx(258.49, abs=0.01)
