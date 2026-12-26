"""Pipe-run geometry: line-crossing jumps and run construction."""

from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.process_diagrams.geometry import (
    HOP_RADIUS,
    horizontal,
    polyline,
    run_length,
    signal,
    vertical,
)


def _arc_count(path: str) -> int:
    return path.count("A" + str(int(HOP_RADIUS)))


class TestHops:
    def test_run_without_crossings_is_a_straight_line(self):
        assert horizontal(0, 100, 50) == "M0,50 L100,50"
        assert vertical(0, 100, 50) == "M50,0 L50,100"

    def test_each_crossing_inserts_one_arc(self):
        assert _arc_count(horizontal(0, 200, 50, crossings=[40, 120])) == 2
        assert _arc_count(vertical(0, 200, 50, crossings=[40, 120])) == 2

    @pytest.mark.parametrize("crossing", [0, 100, -10, 260])
    def test_crossing_at_or_beyond_an_endpoint_is_not_a_jump(self, crossing):
        # A line that terminates at the crossing is a connection, not a jump.
        assert horizontal(0, 100, 50, crossings=[crossing]) == "M0,50 L100,50"

    def test_arc_straddles_the_crossing_symmetrically(self):
        path = horizontal(0, 100, 50, crossings=[40])
        assert f"L{40 - int(HOP_RADIUS)},50" in path
        assert f"{40 + int(HOP_RADIUS)},50" in path

    def test_right_to_left_run_orders_hops_along_travel(self):
        path = horizontal(200, 0, 50, crossings=[40, 120])
        # Travelling leftward the far crossing (120) is reached first, and the
        # arc is entered on its near side at 127 before landing at 113.
        assert path.index("127") < path.index("47")
        assert path.startswith("M200,50")

    def test_bottom_to_top_run_orders_hops_along_travel(self):
        path = vertical(200, 0, 50, crossings=[40, 120])
        assert path.index("127") < path.index("47")

    def test_signal_lines_never_hop(self):
        # Signal line style already distinguishes them, so they cross freely.
        assert _arc_count(signal([(0, 50), (100, 50)])) == 0


class TestRuns:
    def test_polyline_walks_every_point(self):
        assert polyline([(0, 0), (10, 0), (10, 20)]) == "M0,0 L10,0 L10,20"

    def test_polyline_needs_two_points(self):
        with pytest.raises(ValueError):
            polyline([(0, 0)])

    def test_run_length_is_euclidean(self):
        assert run_length([(0, 0), (3, 4)]) == pytest.approx(5.0)
        assert run_length([(0, 0), (3, 4), (3, 8)]) == pytest.approx(9.0)

    def test_coordinates_drop_trailing_zeros(self):
        assert horizontal(0.0, 100.0, 50.0) == "M0,50 L100,50"
        assert "12.5" in horizontal(0, 100, 12.5)


class TestHopSpacing8195:
    """F3 (#8195): a hop must fit inside the run and not overlap the next one."""

    @pytest.mark.parametrize("draw", [horizontal, vertical])
    @pytest.mark.parametrize("start, end, crossings", [
        (0, 100, [3]),             # report input near_start_F3: arc starts at -4
        (0, 100, [97]),            # arc ends at 104, beyond the end
        (0, 100, [40, 45]),        # report input close_pair_F3: path backs up 47 -> 38
        (0, 100, [40, 40]),        # duplicate crossing
        (100, 0, [96]),            # reversed run, 4 units from its start
        (100, 0, [60, 50.5]),      # reversed run, gap 9.5
        (0, 100, [6.999999]),
    ])
    def test_crossing_too_close_is_refused(self, draw, start, end, crossings):
        with pytest.raises(ValueError, match="hop"):
            draw(start, end, 50, crossings)

    @pytest.mark.parametrize("draw", [horizontal, vertical])
    def test_hop_exactly_on_the_limits_is_drawn(self, draw):
        # 7 from each end and 14 between hops: arcs touch the end and each other.
        assert _arc_count(draw(0, 100, 50, [7, 21, 93])) == 3
        # Decimal steps the way a caller builds them: 0.1 * 70 and 7 + 0.1 * 140.
        assert _arc_count(draw(0, 100, 50, [0.1 * 70, 7 + 0.1 * 140])) == 2
        assert _arc_count(draw(0.1 * 3, 0.1 * 3 + 14, 50, [0.1 * 3 + 7])) == 1

    def test_endpoint_and_outside_crossings_still_ignored(self):
        assert horizontal(0, 100, 50, [0, 100, -3, 103]) == "M0,50 L100,50"

    @pytest.mark.parametrize("draw", [horizontal, vertical])
    @pytest.mark.parametrize("bad", [
        float("nan"), float("inf"), None, True, np.bool_(False), "10", 1 + 0j,
        np.timedelta64(1, "s"), np.datetime64("2026-01-01"),
    ])
    @pytest.mark.parametrize("slot", [0, 1, 2])
    def test_non_finite_or_non_real_coordinate_is_refused(self, draw, bad, slot):
        args = [0, 100, 50]
        args[slot] = bad
        with pytest.raises((TypeError, ValueError)):
            draw(*args)

    @pytest.mark.parametrize("bad", [
        [float("nan")], [None], [True], [40, "x"], "40", [1 + 0j], 40,
        np.ma.array([40.0, 60.0], mask=[False, True]), [[40.0]],
        [np.timedelta64(1, "s")],
    ])
    def test_malformed_crossings_are_refused(self, bad):
        with pytest.raises((TypeError, ValueError)):
            horizontal(0, 100, 50, bad)

    def test_numpy_integer_inputs_and_iterables_are_accepted(self):
        expected = "M0,50 L33,50 A7,7 0 0 1 47,50 L100,50"
        assert horizontal(np.int32(0), np.int64(100), np.int32(50),
                          np.array([40], dtype=np.int32)) == expected
        assert horizontal(0, 100, 50, (c for c in [40])) == expected
        assert horizontal(0, 100, 50, np.array([], dtype=float)) == "M0,50 L100,50"
