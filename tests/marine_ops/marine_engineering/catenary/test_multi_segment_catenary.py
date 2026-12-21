"""Multi-segment elastic catenary (PRO-134, #5463) against independent checks."""

import math

import pytest
from scipy.optimize import brentq

from digitalmodel.marine_ops.marine_analysis.catenary.multi_segment import (
    LineSegment,
    solve_line,
    span_for_fairlead_tension,
)
from digitalmodel.marine_ops.marine_analysis.catenary.solver import CatenaryInput, CatenarySolver

W, EA, MBL = 1500.0, 7.0e8, 7.0e6  # invented chain: N/m submerged, N, N


@pytest.mark.parametrize("depth, length, span", [(100.0, 600.0, 560.0), (1000.0, 2500.0, 2000.0)])
def test_one_segment_and_three_equal_segments_match_the_existing_solver(depth, length, span):
    reference = CatenarySolver(tolerance=1e-10).solve(
        CatenaryInput(length=length, horizontal_span=span, vertical_span=depth,
                      weight_per_length=W, ea_stiffness=EA, water_depth=depth)
    )
    one = solve_line([LineSegment("chain", length, W, EA, MBL)], span, depth)
    three = solve_line([LineSegment(f"c{i}", length / 3, W, EA, MBL) for i in range(3)], span, depth)
    for result in (one, three):
        assert result.horizontal_tension == pytest.approx(reference.horizontal_tension, rel=1e-8)
        assert result.fairlead_tension == pytest.approx(reference.total_tension_fairlead, rel=1e-8)
        assert result.anchor_tension == pytest.approx(reference.total_tension_anchor, rel=1e-6)


def test_grounded_inextensible_line_matches_the_closed_form():
    # Uniform line, EA very large: suspended length s = sqrt(z^2 + 2 z a), a = H / w,
    # span x = L - s + a asinh(s / a) (Irvine 1981). Solve H by hand for x = 800 m.
    length, depth, span = 1000.0, 200.0, 850.0

    def span_of(h):
        a = h / W
        s = math.sqrt(depth**2 + 2 * depth * a)
        return length - s + a * math.asinh(s / a)

    h_liftoff = W * (length**2 - depth**2) / (2 * depth)  # suspended length = L
    h_hand = brentq(lambda h: span_of(h) - span, 1.0, h_liftoff, xtol=1e-6)
    result = solve_line([LineSegment("chain", length, W, 1e15, MBL)], span, depth)
    assert result.horizontal_tension == pytest.approx(h_hand, rel=1e-6)
    assert result.fairlead_tension == pytest.approx(h_hand + W * depth, rel=1e-6)
    assert result.grounded_length == pytest.approx(length - math.sqrt(depth**2 + 2 * depth * h_hand / W), rel=1e-6)


def test_chain_polyester_chain_profile_closes_and_tensions_rise_toward_the_fairlead():
    segments = [
        LineSegment("bottom chain", 300.0, 1400.0, 7.5e8, 8.0e6),
        LineSegment("polyester", 1500.0, 50.0, 1.5e8, 9.0e6),
        LineSegment("top chain", 100.0, 1400.0, 7.5e8, 8.0e6),
    ]
    span = span_for_fairlead_tension(segments, 980.0, 1.5e6)
    result = solve_line(segments, span, 980.0, profile_points=400)
    assert result.fairlead_tension == pytest.approx(1.5e6, rel=1e-9)
    assert result.profile_x[-1] == pytest.approx(span, rel=1e-9)
    assert result.profile_z[-1] == pytest.approx(980.0, rel=1e-9)
    tops = [s.tension_top for s in result.segments]
    assert tops == sorted(tops)  # weight adds tension going up
    assert result.governing_segment == "top chain"
    assert result.min_safety_factor == pytest.approx(8.0e6 / 1.5e6, rel=1e-9)


def test_repeated_span_at_different_rises_preserves_touchdown_and_tension():
    # Regression values from solve_line at d28bf0239 for this synthetic line.
    segments = [
        LineSegment("bottom", 300.0, 1400.0, 7.5e8, 8.0e6),
        LineSegment("polyester", 1500.0, 50.0, 1.5e8, 9.0e6),
        LineSegment("top", 100.0, 1400.0, 7.5e8, 8.0e6),
    ]
    grounded = solve_line(segments, 1300.0, 980.0, profile_points=0)
    suspended = solve_line(segments, 1300.0, 1410.0)
    repeat = solve_line(segments, 1300.0, 980.0, profile_points=31)

    assert grounded.grounded_length == pytest.approx(636.1162685931056, rel=1e-9)
    assert grounded.fairlead_tension == pytest.approx(198873.3852122711, rel=1e-9)
    assert suspended.grounded_length == 0.0
    assert suspended.anchor_vertical_force == pytest.approx(938458.8861136578, rel=1e-9)
    assert repeat.fairlead_tension == grounded.fairlead_tension
    assert grounded.profile_z.size == 0
    assert repeat.profile_z[-1] == pytest.approx(980.0, rel=1e-9)


def test_inputs_are_refused_by_name():
    with pytest.raises(ValueError, match="weight_per_length"):
        LineSegment("polyester", 100.0, -5.0, 1e8, 1e6)  # buoyant segment
    with pytest.raises(ValueError, match="slack"):
        solve_line([LineSegment("chain", 1000.0, W, EA, MBL)], 500.0, 100.0)
    with pytest.raises(ValueError, match="pretension"):
        span_for_fairlead_tension([LineSegment("chain", 1000.0, W, EA, MBL)], 100.0, 1000.0)


def test_rise_longer_than_the_unstretched_line_is_reached_by_stretch():
    # Codex review on #5474: 100 m at 100 N/m, EA 1e8 N, rise 101 m.
    segment = [LineSegment("rope", 100.0, 100.0, 1e8, 1e8)]
    span = span_for_fairlead_tension(segment, 101.0, 1.01e6)
    result = solve_line(segment, span, 101.0)
    assert result.fairlead_tension == pytest.approx(1.01e6, rel=1e-9)
    assert 0.0 < span < 20.0
