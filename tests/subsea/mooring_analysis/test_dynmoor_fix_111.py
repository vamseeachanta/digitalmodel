"""Hand checks from the uniform catenary and vertical force balance."""

from dataclasses import replace
import math

import pytest

from digitalmodel.subsea.mooring_analysis import dynmoor as dm


def line(lengths=(500,), weights=(10,), strength=100, modulus=0, clump=0):
    segments = [dm.DynmoorSegment("none", s, w, 1, modulus, strength)
                for s, w in zip(lengths, weights, strict=True)]
    return dm.DynmoorLineType(*segments, water_depth_ft=100, clump_weight_kips=clump)


@pytest.mark.parametrize("lengths,modulus", [((398, 100, 2), 10000), ((400, 80, 20), 0)])
def test_suspended_partition(lengths, modulus):
    table = dm.build_line_table(line(lengths, (10,) * 3, 120.05, modulus))
    # H=20,000 at row index 20. Integrate dx along the fully suspended line.
    span = 4000 * math.asinh(math.sqrt(240000) / 4000) + (1 if modulus else 0)
    assert table.u[20] == pytest.approx(span, abs=1e-7)
    assert dm.interp_table(table, span) == pytest.approx((20000, 21064.937), rel=1e-6)


def test_slack_weight_includes_lower_chain_and_clump():
    table = dm.build_line_table(line((440, 30, 30), (20, 10, 5), clump=5))
    assert dm.interp_table(table, 400) == (0, 40 * 20 + 30 * 10 + 30 * 5 + 5 * 870)


def test_buoy_supports_top_segment():
    # 800 lb below the buoy, 200 lb top segment, 300 lb buoyancy.
    kind = line((400, 80, 20), (10,) * 3)
    table = dm.build_line_table(replace(kind, buoy_buoyancy_kips=0.3))
    assert table.t[0] == 800  # Lower joint governs over the 700 lb fairlead.


def test_touchdown_in_top_segment():
    table = dm.build_line_table(line((300, 50, 150), (10,) * 3))
    assert table.u[1] == pytest.approx(412.211674)
    assert table.t[1] == pytest.approx(100000 / 49**2 + 1000)


def test_anchor_lift_off():
    table = dm.build_line_table(line())
    uplift = 5 * (100 * math.sqrt(1 + 2500**2 / 240000) - 500)
    span = 2500 * math.asinh(math.sqrt(240000) / 2500)
    assert dm.anchor_pull(table, 12500) == pytest.approx((uplift, 0), rel=0.002)
    assert dm.qinter_table(table, span) == pytest.approx((0, uplift / 1000), rel=0.005)
    assert dm.anchor_pull(table, 11999)[0] == 0


@pytest.mark.parametrize("kind,broken", [(0, []), (2, []), (True, []), (1, ["1"]), (1, [2]), (1, [True])])
def test_invalid_indices(kind, broken):
    with pytest.raises(ValueError):
        dm.restoring_force([dm.DynmoorLine(kind, 0, 0, 0, 1)], [dm.build_line_table(line())],
                           [(480, 0)], 0, 0, 0, broken)


def test_minimum_pretension():
    result = dm.solve_pretension(dm.DynmoorLine(1, 0, 0, 0, 1), line(), dm.build_line_table(line()))
    assert (result.pretension_lb, result.horizontal_distance_ft,
            result.horizontal_tension_lb, result.fairlead_angle_deg) == (1000, 400, 0, 90)
