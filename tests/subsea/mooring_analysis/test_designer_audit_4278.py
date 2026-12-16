"""Synthetic geometry and force checks for digitalmodel issue 4278, items 8 to 11."""

import json
from dataclasses import asdict, replace
from math import acosh, asinh, hypot, sqrt

import pytest

from digitalmodel.subsea.mooring_analysis.designer import MooringDesigner
from digitalmodel.subsea.mooring_analysis.models import (
    AnchorProperties, ConditionType, DesignLoadCase, EnvironmentalConditions,
    LineType, MooringLine, MooringLineProperties, MooringSystem, MooringType,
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
        assert loads.direction is None  # A zero vector has no bearing.
    else:
        assert loads.total_force == pytest.approx(hypot(51.25, 51.25))
        assert loads.direction == pytest.approx(315)


@pytest.mark.parametrize("current_speed,wind_speed,wind_heading", [
    (0, 0, 0), (1, 10, 180),
])
def test_undefined_environmental_bearing_serializes_as_null(
    designer, current_speed, wind_speed, wind_heading
):
    env = EnvironmentalConditions(0, 10, 0, current_speed, 0, wind_speed, wind_heading)
    loads = designer.calculate_environmental_loads(env)
    payload = json.loads(json.dumps(asdict(loads), allow_nan=False))
    assert payload["total_force"] == 0
    assert payload["direction"] is None
