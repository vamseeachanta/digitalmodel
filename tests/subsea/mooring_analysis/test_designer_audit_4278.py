"""Synthetic geometry and force checks for digitalmodel issue 4278, items 8 to 11."""

import json
from dataclasses import replace
from math import acosh, asinh, hypot, isnan, sqrt

import pytest

from digitalmodel.subsea.mooring_analysis.designer import MooringDesigner
from digitalmodel.subsea.mooring_analysis.models import (
    AnchorProperties, ConditionType, DesignLoadCase, EnvironmentalConditions,
    EnvironmentalLoads, LineType, MooringLine, MooringLineProperties, MooringSystem, MooringType,
    VesselParticulars,
)


@pytest.fixture
def designer():
    segment = MooringLineProperties(
        line_type=LineType.CHAIN, length=300, diameter=84, mbl=8500,
        weight_water=1000 / 9.81, ea=850000,  # 1 kN/m
    )
    line = MooringLine(
        line_id="ML1", segments=[segment], fairlead_location=(50, 0, 0),
        anchor=AnchorProperties("pile", 4000, (200, 0, -100)), pretension=100,
    )
    vessel = VesselParticulars("test", length=20, beam=10, draft=5,
                               displacement=1000, windage_area=1025 / 1.225)
    return MooringDesigner(MooringSystem(MooringType.SPREAD, 100, [line], vessel))


def test_yaw_rotates_fairlead_before_translation(designer):
    line = designer.system.lines[0]
    line.segments[0].length = 245  # Both audit reaches admit positive grounded tension.
    # Independently solve X=L-sqrt(z²+2az)+a*acosh(1+z/a), T=w*(a+z).
    # Decimal bisection at 60-digit precision, L=245 m, z=100 m, w=1 kN/m.
    # Reaches: 150 m, sqrt(42500) m and sqrt(38125) m respectively.
    assert designer.analyze_line_tension(line, (0, 0, 0)) == pytest.approx(101.21252780095461)
    assert designer.analyze_line_tension(line, (0, 0, 90)) == pytest.approx(218.16946756285683)
    assert designer.analyze_line_tension(line, (10, -5, 90)) == pytest.approx(161.30408592199742)


@pytest.mark.parametrize("split", [False, True], ids=["uniform", "two_equal_weight_segments"])
def test_grounded_reach_recovers_fairlead_tension(designer, split):
    line = designer.system.lines[0]
    length, z, weight, horizontal_tension = 300, 100, 1, 100
    a = horizontal_tension / weight
    suspended = sqrt(z**2 + 2 * a * z)
    reach = length - suspended + a * acosh(1 + z / a)
    line.anchor.location = (50 + reach, 0, -z)
    if split:
        line.segments = [replace(line.segments[0], length=length / 2) for _ in range(2)]
    actual = designer.analyze_line_tension(line, (0, 0, 0))
    assert actual == pytest.approx(hypot(horizontal_tension, weight * suspended))


@pytest.mark.parametrize("reach", [190, 282])
def test_reach_outside_grounded_branch_raises(designer, reach):
    # For L=300 m and z=100 m the positive-H branch spans (200, 400*acosh(1.25)] m.
    line = designer.system.lines[0]
    line.anchor.location = (50 + reach, 0, -100)
    with pytest.raises(ValueError, match="reach"):
        designer.analyze_line_tension(line, (0, 0, 0))


def test_grounded_reach_includes_liftoff_endpoint(designer):
    line = designer.system.lines[0]
    length, z = 500, 50
    line.segments[0].length = length
    a = (length**2 - z**2) / (2 * z)  # s = L at lift-off
    reach = 2 * a * asinh(sqrt(z / (2 * a)))  # acosh(1+u) = 2*asinh(sqrt(u/2))
    line.anchor.location = (50 + reach, 0, -z)
    designer.system.water_depth = z  # anchor on the bed: a 50 m drop, not a raised anchor
    assert designer.analyze_line_tension(line, (0, 0, 0)) == pytest.approx(hypot(a, length))


def test_weightless_slack_line_cannot_receive_design_decision(designer):
    line = designer.system.lines[0]
    line.segments[0].weight_water = 0
    env = EnvironmentalConditions(0, 10, 0, 0, 0, 0, 0)
    case = DesignLoadCase("slack", ConditionType.INTACT, env)
    with pytest.raises(ValueError, match="weight"):
        designer.analyze_intact_condition(case, dynamic_factor=1)


def test_solver_failure_propagates(designer, monkeypatch):
    def failed_solve(*args, **kwargs):
        raise RuntimeError("line solve failed")

    line = designer.system.lines[0]
    line.anchor.location = (310, 0, -100)
    monkeypatch.setattr(designer.analyzer, "solve_catenary", failed_solve)
    with pytest.raises(RuntimeError, match="line solve failed"):
        designer.analyze_line_tension(line, (0, 0, 0))


def test_nonfinite_line_tension_cannot_receive_design_decision(designer, monkeypatch):
    solve = designer.analyzer.solve_catenary

    def nonfinite_solve(*args, **kwargs):
        return replace(solve(*args, **kwargs), fairlead_tension=float("nan"))

    designer.system.lines[0].anchor.location = (310, 0, -100)
    monkeypatch.setattr(designer.analyzer, "solve_catenary", nonfinite_solve)
    case = DesignLoadCase("nonfinite", ConditionType.INTACT,
                          EnvironmentalConditions(0, 10, 0, 0, 0, 0, 0))
    with pytest.raises(ValueError):
        designer.analyze_intact_condition(case)


def test_mixed_weights_require_a_segmented_solve(designer):
    line = designer.system.lines[0]
    segment = line.segments[0]
    line.segments = [replace(segment, length=150),
                     replace(segment, length=150, weight_water=2 * segment.weight_water)]
    line.anchor.location = (310, 0, -100)
    with pytest.raises(ValueError, match="uniform"):
        designer.analyze_line_tension(line, (0, 0, 0))


@pytest.mark.parametrize("current_heading, wind_heading", [(0, 180), (51, 231), (0, 270)])
def test_environmental_resultant_uses_individual_headings(designer, current_heading, wind_heading):
    env = EnvironmentalConditions(wave_hs=0, wave_tp=10, wave_direction=15,
                                  current_speed=1, current_direction=current_heading,
                                  wind_speed=10, wind_direction=wind_heading)
    loads = designer.calculate_environmental_loads(env)
    assert loads.current_force == pytest.approx(51.25)
    assert loads.wind_force == pytest.approx(51.25)
    if wind_heading - current_heading == 180:
        assert loads.total_force == pytest.approx(51.25 - 51.25)
        assert isnan(loads.direction)  # A zero vector has no bearing.
    else:
        assert loads.total_force == pytest.approx(hypot(51.25, 51.25))
        assert loads.direction == pytest.approx(315)


# --- Review P1s at 7496f2e5: ground support and segment lengths ---
def _at_reach_250(designer):
    # L = 300 m, z = 100 m: grounded range (200, 400*acosh(1.25) = 277.3] m.
    line = designer.system.lines[0]
    line.anchor.location = (50 + 250, 0, -100)
    return line


def test_anchor_on_modelled_bed_is_accepted(designer):
    line = _at_reach_250(designer)
    assert designer.analyze_line_tension(line, (0, 0, 0)) > 0


def test_anchor_above_modelled_bed_is_rejected(designer):
    # 150 m of water with the anchor 100 m below the surface: the grounded
    # length would rest 50 m above the bed.
    line = _at_reach_250(designer)
    designer.system.water_depth = 150
    with pytest.raises(ValueError, match="bed"):
        designer.analyze_line_tension(line, (0, 0, 0))
    with pytest.raises(ValueError, match="bed"):
        designer.analyze_intact_condition(
            DesignLoadCase("calm", ConditionType.INTACT, EnvironmentalConditions(0, 10, 0, 0, 0, 0, 0)))


@pytest.mark.parametrize("lengths", [[310, -10], [300, float("nan")], [300, 0]])
def test_segment_lengths_must_be_finite_and_positive(designer, lengths):
    # 310 m + (-10 m) sums to the valid 300 m line; each segment is checked first.
    line = _at_reach_250(designer)
    line.segments = [replace(line.segments[0], length=length) for length in lengths]
    with pytest.raises(ValueError, match="segment"):
        designer.analyze_line_tension(line, (0, 0, 0))


def test_line_without_segments_is_rejected(designer):
    line = _at_reach_250(designer)
    line.segments = []
    with pytest.raises(ValueError, match="segment"):
        designer.analyze_line_tension(line, (0, 0, 0))


def test_zero_resultant_bearing_is_null_in_workflow_json():
    from digitalmodel.subsea.mooring_analysis.fpso_workflow import FPSOMooringWorkflow

    loads = EnvironmentalLoads(1.0, 0.0, 1.0, 0.0, float("nan"))
    data = FPSOMooringWorkflow()._output(loads, {}, [])
    assert data["environmental_loads"]["direction"] is None
    json.dumps(data, allow_nan=False)
