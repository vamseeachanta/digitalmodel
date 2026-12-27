"""Hand checks from the uniform catenary and vertical force balance."""

from dataclasses import replace
import math

import numpy as np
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


def test_buoy_slack_row_matches_its_equilibrium():
    # 1,200 lb buoy: 80 ft lower leg (800 lb) + 40 ft of top leg (400 lb) below it.
    # The top leg then rises 60 ft to the fairlead: 80 - 40 + 60 = 100 ft depth.
    kind = replace(line((350, 50, 100), (10,) * 3), buoy_buoyancy_kips=1.2)
    table = dm.build_line_table(kind)
    grounded = 350 + 50 + 100 - (80 + 100)
    assert (table.u[0], table.z[0], table.t[0]) == pytest.approx((grounded, grounded, 800))
    assert table.u[0] < table.u[1]
    # Independent buoy catenary: H = 100 lb at 390.407861 ft, 839.166 lb peak.
    # Linear rows 1-2 overstate both: 113.797 lb and 847.879 lb.
    horizontal, tension = dm.interp_table(table, 390.407861)
    assert 100 <= horizontal <= 115 and 839.166 <= tension <= 1.015 * 839.166
    result = dm.solve_pretension(dm.DynmoorLine(1, 0, 0, 0, 0.8), kind, table)
    assert result.horizontal_distance_ft == pytest.approx(grounded)
    assert result.fairlead_angle_deg == pytest.approx(90)


def test_touchdown_in_top_segment():
    table = dm.build_line_table(line((300, 50, 150), (10,) * 3))
    assert table.u[1] == pytest.approx(412.211674)
    assert table.t[1] == pytest.approx(100000 / 49**2 + 1000)


def test_anchor_lift_off():
    table = dm.build_line_table(line())
    uplift = 5 * (100 * math.sqrt(1 + 2500**2 / 240000) - 500)
    span = 2500 * math.asinh(math.sqrt(240000) / 2500)
    assert dm.anchor_pull(table, 12500) == pytest.approx((uplift, 0), rel=0.002)
    grounded, pull = dm.qinter_table(table, span)
    assert grounded == 0 and uplift <= pull * 1000 <= 1.01 * uplift  # 100.71 vs 100.08 lb
    assert dm.anchor_pull(table, 11999)[0] == 0


def suspended_uplift(length, horizontal, depth=100, weight=10):
    """Span and anchor uplift of a fully suspended inextensible catenary."""
    c = horizontal / weight
    chord = math.sqrt(length**2 - depth**2)  # = 2c sinh(span / 2c)
    span = 2 * c * math.asinh(chord / (2 * c))
    middle = math.acosh(length / chord)  # Mean of the end slope parameters.
    return span, horizontal * math.sinh(middle - span / (2 * c))


def test_short_line_uplift_by_span():
    # 200 ft line, 100 ft deep: lift-off at H = 10 * (200**2 - 100**2) / 200 = 1,500 lb.
    table = dm.build_line_table(line((200,)))
    span = 448 * math.asinh(math.sqrt(30000) / 448)
    uplift = 5 * (100 * math.sqrt(1 + 448**2 / 30000) - 200)
    assert (span, uplift) == pytest.approx(suspended_uplift(200, 2240))
    assert span == pytest.approx(169.1569236) and uplift == pytest.approx(386.5545, abs=1e-4)
    grounded, pull = dm.qinter_table(table, span)
    assert grounded == 0 and uplift <= pull * 1000 <= 1.015 * uplift  # 391.13 lb


@pytest.mark.parametrize("length", [120, 150, 200, 300, 500, 1000])
@pytest.mark.parametrize("factor", [1.01, 1.1, 1.3, 2, 5])
def test_uplift_by_span_never_understated(length, factor):
    table = dm.build_line_table(line((length,)))
    horizontal = table.lift_off[0] * factor
    if horizontal > table.h[-1]:
        pytest.skip("beyond the table")
    span, uplift = suspended_uplift(length, horizontal)
    pull = dm.qinter_table(table, span)[1] * 1000
    assert uplift - 1e-6 <= pull <= uplift + 35


@pytest.mark.parametrize("value", [True, np.bool_(False), np.timedelta64(1), float("nan"), None,
                                   1 + 0j, "100", np.datetime64("2026"), np.ma.masked])
def test_anchor_lookups_refuse_non_real(value):
    table = dm.build_line_table(line())
    for lookup in (dm.anchor_pull, dm.qinter_table):
        with pytest.raises((TypeError, ValueError)):
            lookup(table, value)


def test_anchor_lookups_accept_numpy_numbers():
    table = dm.build_line_table(line())
    assert dm.anchor_pull(table, np.int32(12500)) == dm.anchor_pull(table, 12500.0)
    assert dm.qinter_table(table, np.float32(480)) == dm.qinter_table(table, 480.0)


@pytest.mark.parametrize("kind,broken", [(0, []), (2, []), (True, []), (1, ["1"]), (1, [2]), (1, [True])])
def test_invalid_indices(kind, broken):
    with pytest.raises(ValueError):
        dm.restoring_force([dm.DynmoorLine(kind, 0, 0, 0, 1)], [dm.build_line_table(line())],
                           [(480, 0)], 0, 0, 0, broken)


def test_minimum_pretension():
    result = dm.solve_pretension(dm.DynmoorLine(1, 0, 0, 0, 1), line(), dm.build_line_table(line()))
    assert (result.pretension_lb, result.horizontal_distance_ft,
            result.horizontal_tension_lb, result.fairlead_angle_deg) == (1000, 400, 0, 90)


@pytest.mark.parametrize("field", ["buoy_buoyancy_kips", "clump_weight_kips", "water_depth_ft"])
@pytest.mark.parametrize("value", [True, np.bool_(True), float("nan"), None, -1.0, "1", 1j,
                                   np.timedelta64(1), np.ma.masked])
def test_catnry_refuses_invalid_scalars(field, value):
    with pytest.raises((TypeError, ValueError)):
        dm.build_line_table(replace(line((350, 50, 100), (10,) * 3), **{field: value}))


def test_catnry_accepts_numpy_integer_buoyancy():
    kind = line((350, 50, 100), (10,) * 3)
    assert (dm.build_line_table(replace(kind, buoy_buoyancy_kips=np.int32(2))).t
            == dm.build_line_table(replace(kind, buoy_buoyancy_kips=2.0)).t)
