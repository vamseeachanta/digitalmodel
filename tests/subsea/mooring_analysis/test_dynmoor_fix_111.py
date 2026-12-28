"""Hand checks from the uniform catenary and vertical force balance."""

from dataclasses import replace
from datetime import datetime, timedelta
import math

import numpy as np
import pytest

from digitalmodel.dynmoor_mooring.workflow import _line_type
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


@pytest.mark.parametrize("middle,span,h,v", [
    (50, np.int32(402), 13.1292136615, 2.3584954424),
    (50.1, 404.5, 29.5327754404, 1.9146690103),
])
def test_clump_pickup_refuses_interpolated_tension(middle, span, h, v):
    kind = replace(line((400, middle, 50), (10,) * 3, clump=0.5), buoy_buoyancy_kips=0.5)
    table = dm.build_line_table(kind)
    # Check the independent solution by summing the three suspended projections.
    # v is the suspended chain weight below the clump. Both peak loads coincide.
    joint = v + 0.5 * 870 + 10 * middle
    legs = [(0, v), (v + 435, joint), (joint - 500, joint)]
    height = sum(math.hypot(h, b) - math.hypot(h, a) for a, b in legs) / 10
    reach = 400 - v / 10 + h / 10 * sum(math.asinh(b / h) - math.asinh(a / h) for a, b in legs)
    assert (height, reach) == pytest.approx((100, span), abs=1e-9)
    assert math.hypot(h, joint) > 935
    assert table.z[0] >= 400 > table.z[1]
    assert dm.interp_table(table, table.u[0]) == (0, 500)
    assert dm.interp_table(table, table.u[1]) == (table.h[1], table.t[1])
    with pytest.raises(ValueError, match="clump pickup"):
        dm.interp_table(table, span)
    with pytest.raises(ValueError, match="clump pickup"):
        dm.restoring_force([dm.DynmoorLine(1, 0, 0, 0, 0)], [table], [(span, 0)], 0, 0, 0)


@pytest.mark.parametrize("middle", [50, 50.1, 51, 55, 70])
def test_clump_pickup_refuses_inverse_between_rows(middle):
    kind = replace(line((400, middle, 50), (10,) * 3, clump=0.5), buoy_buoyancy_kips=0.5)
    table = dm.build_line_table(kind)
    # The clump can also be partially supported over one or more loaded rows.
    line_spec = dm.DynmoorLine(np.int32(1), 0, 0, 0, 0.75)
    with pytest.raises(ValueError, match="clump pickup"):
        dm.solve_pretension(line_spec, kind, table)
    slack = dm.solve_pretension(replace(line_spec, pretension_percent=0.5), kind, table)
    assert (slack.horizontal_distance_ft, slack.horizontal_tension_lb) == (table.u[0], 0)
    loaded = dm.solve_pretension(replace(line_spec, pretension_percent=np.int32(3)), kind, table)
    assert dm.interp_table(table, loaded.horizontal_distance_ft)[1] == pytest.approx(3000)


@pytest.mark.parametrize("middle,row", [(50, 1), (70, 3), (100, 4)])
def test_exact_clump_row_survives_percentage_conversion(middle, row):
    kind = replace(line((400, middle, 50), (10,) * 3, clump=0.5), buoy_buoyancy_kips=0.5)
    table = dm.build_line_table(kind)
    # 1% of 100 kip is 1,000 lb. Converting the percentage back to pounds
    # can miss the knot by one unit in the last place.
    spec = dm.DynmoorLine(1, 0, 0, 0, table.t[row] / 1000)
    result = dm.solve_pretension(spec, kind, table)
    assert result.horizontal_distance_ft == table.u[row]
    assert result.pretension_lb == table.t[row]
    assert result.horizontal_tension_lb == table.h[row]


def test_shallow_line_rise_at_high_tension():
    kind = replace(line((460, 520, 56), (3.3, 0.1, 40), strength=5500),
                   water_depth_ft=24, buoy_buoyancy_kips=2.2)
    table = dm.build_line_table(kind)
    # From the anchor to the fairlead each leg gains w*L in vertical force.
    h = 5_500_000 * (40 / 49) ** 2
    v = table.p[40]
    rises = []
    for length, weight, buoy in [(460, 3.3, 0), (520, 0.1, 0), (56, 40, 2200)]:
        bottom = v - buoy
        v = bottom + length * weight
        rises.append(length * (bottom + v) / (math.hypot(h, bottom) + math.hypot(h, v)))
    assert sum(rises) == pytest.approx(24, abs=2.4e-9)
    assert table.t[40] == pytest.approx(math.hypot(h, v), abs=1e-8)


@pytest.mark.parametrize("column", ["h", "t", "u", "ha", "z", "p"])
def test_tension_lookups_require_complete_columns(column):
    kind = line()
    table = replace(dm.build_line_table(kind), **{column: []})
    with pytest.raises(ValueError, match=column):
        dm.interp_table(table, 400)
    with pytest.raises(ValueError, match=column):
        dm.solve_pretension(dm.DynmoorLine(1, 0, 0, 0, 1), kind, table)


def test_tension_lookups_validate_before_interpolation():
    kind = line()
    table = dm.build_line_table(kind)
    spec = dm.DynmoorLine(1, 0, 0, 0, 1)
    for value in (True, np.bool_(True), np.ma.masked, None, math.nan, 1j, "bad",
                  datetime(2026, 1, 1), timedelta(1), np.datetime64("2026"), np.timedelta64(1)):
        with pytest.raises((ValueError, TypeError)):
            dm.interp_table(table, value)
        for field in ("line_type", "pretension_percent", "angle_deg", "fairlead_x_ft", "fairlead_y_ft"):
            with pytest.raises((ValueError, TypeError)):
                dm.solve_pretension(replace(spec, **{field: value}), kind, table)
        for field in ("z", "u"):
            bad = replace(table, **{field: [value, *getattr(table, field)[1:]]})
            with pytest.raises((ValueError, TypeError)):
                dm.interp_table(bad, np.int32(400))
            with pytest.raises((ValueError, TypeError)):
                dm.solve_pretension(spec, kind, bad)


def test_pretension_checks_strength_inputs_before_taking_minimum():
    kind = line()
    table = dm.build_line_table(kind)
    spec = dm.DynmoorLine(1, 0, 0, 0, 1)
    for value in (False, np.bool_(False), np.ma.masked, None, math.nan, 1j, "bad",
                  datetime(2026, 1, 1), timedelta(1), np.datetime64("2026"), np.timedelta64(1)):
        for field in ("length_ft", "breaking_strength_kips"):
            inactive = replace(kind.segment2, **{field: value})
            with pytest.raises((ValueError, TypeError)):
                dm.solve_pretension(spec, replace(kind, segment2=inactive), table)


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


@pytest.mark.parametrize("bottom, uplift", [(10, 300), (30, 0)])
def test_buoy_at_lower_leg_limit(bottom, uplift):
    kind = replace(line((bottom, 50, 100), (10,) * 3), buoy_buoyancy_kips=1.2)
    table = dm.build_line_table(kind)
    # The buoy rises the full lower length. The top leg descends half
    # that distance and rises the rest of its 100 ft to the fairlead.
    joint = 1200 - 10 * (bottom + 50) / 2
    assert (table.u[0], table.z[0], table.t[0], table.p[0]) == (0, 0, joint, uplift)
    assert min(table.z) == 0
    assert dm.anchor_pull(table, 0) == (uplift, 0)
    assert dm.qinter_table(table, 0) == (0, uplift / 1000)
    result = dm.solve_pretension(dm.DynmoorLine(1, 0, 0, 0, joint / 1000), kind, table)
    assert (result.horizontal_distance_ft, result.horizontal_tension_lb) == (0, 0)


def test_buoy_rejects_pretension_below_suspended_minimum():
    kind = replace(line((10, 50, 100), (10,) * 3), buoy_buoyancy_kips=1.2)
    with pytest.raises(ValueError, match="too small"):
        dm.solve_pretension(dm.DynmoorLine(1, 0, 0, 0, 0.81), kind, dm.build_line_table(kind))


@pytest.mark.parametrize("parsed", [False, True])
def test_neutral_top_segment_is_straight(parsed):
    lengths = (400, 100, 2)
    weights = (10, 10, np.int32(0))
    # At index 7, H = 72324 / 49 = 1476 lb. V/H = 4/3 gives a straight
    # 2 ft tip with rise 1.6 ft. The catenary rises (2460 - 1476)/10 = 98.4 ft.
    if parsed:
        kind = _line_type({
            "vertical_distance_anchor_to_fairlead_ft": 100,
            "segments": [
                dict(length_ft=s, weight_air_lb_ft=w, breaking_strength_kips=72.324)
                for s, w in zip(lengths, weights, strict=True)
            ],
        }, 0)
    else:
        kind = line(lengths, weights, strength=72.324)
    table = dm.build_line_table(kind)
    assert (table.u[0], table.t[0]) == (402, 980)
    grounded = 500 - 1968 / 10
    span = grounded + 147.6 * math.asinh(4 / 3) + 2 * 3 / 5
    assert (table.h[7], table.z[7], table.u[7], table.t[7]) == pytest.approx(
        (1476, grounded, span, 2460), abs=1e-7
    )


@pytest.mark.parametrize("buoy, weight, top_length, rise", [
    (0, 0, 125, 0), (300, 0, 100, 30), (900, 10, 100, 60), (1000, 10, 100, 100 / 1.5),
])
def test_buoy_and_top_leg_vertical_balance(buoy, weight, top_length, rise):
    # At slack, buoyancy balances the 10 lb/ft lower leg and the downward
    # part of the top leg. A tensioned neutral leg stays straight.
    kind = replace(line((350, 50, top_length), (10, 10, weight)), buoy_buoyancy_kips=buoy / 1000)
    table = dm.build_line_table(kind)
    grounded = 400 - rise
    projection = 0 if weight else math.sqrt(top_length**2 - (100 - rise)**2)
    assert (table.z[0], table.u[0]) == pytest.approx((grounded, grounded + projection))
    # Check the first loaded row from its bed contact and the vertical
    # forces on each side of the buoy, independently of the slope iteration.
    h = table.h[1]
    lower = (400 - table.z[1]) * 10
    upper = lower - buoy
    bottom_rise = (math.hypot(h, lower) - h) / 10
    if weight:
        top_rise = (math.hypot(h, upper + weight * top_length) - math.hypot(h, upper)) / weight
    else:
        top_rise = top_length * upper / math.hypot(h, upper)
    assert bottom_rise + top_rise == pytest.approx(100, abs=1e-7)


@pytest.mark.parametrize("value", [True, np.bool_(True), np.ma.masked, float("nan"), None,
                                   timedelta(days=1), datetime(2026, 1, 1), np.timedelta64(1),
                                   np.datetime64("2026"), 1j, "bad"])
def test_catnry_checks_raw_inputs_before_arithmetic(value):
    kind = line((400, 100, 2), (10, 10, 10))
    for field in ("pile_height_ft", "bottom_friction_percent"):
        with pytest.raises((TypeError, ValueError)):
            dm.build_line_table(replace(kind, **{field: value}))
    # Material factors and EA products can hide a non-numeric scalar.
    for field in ("weight_air_lb_ft", "area_in2", "modulus_ksi", "breaking_strength_kips"):
        top = replace(kind.segment3, material="chain", **{field: value})
        with pytest.raises((TypeError, ValueError)):
            dm.build_line_table(replace(kind, segment3=top))
    with pytest.raises((TypeError, ValueError)):
        dm.build_line_table(replace(kind, segment2=replace(kind.segment2, length_ft=value)))
    spring = dm.NonlinearSpring(10, 100, 1, 10, 2, 30)
    for field in ("length_ft", "breaking_strength_kips", "ep1", "p1", "ep2", "p2"):
        with pytest.raises((TypeError, ValueError)):
            dm.build_line_table(replace(kind, spring=replace(spring, **{field: value})))


def test_catnry_rejects_insufficient_length():
    with pytest.raises(ValueError, match="line length must exceed"):
        dm.build_line_table(line((10, 50, 40), (10,) * 3))


def test_catnry_rejects_indistinguishable_spring_points():
    spring = dm.NonlinearSpring(10, 100, 1, 10, 1, 30)
    with pytest.raises(ValueError, match="distinct positive stretches"):
        dm.build_line_table(replace(line((350, 50, 100), (10,) * 3), spring=spring))


def test_touchdown_in_top_segment():
    table = dm.build_line_table(line((300, 50, 150), (10,) * 3))
    assert table.u[1] == pytest.approx(412.211674)
    assert table.t[1] == pytest.approx(100000 / 49**2 + 1000)


@pytest.mark.parametrize("by_span", [False, True], ids=["load", "span"])
@pytest.mark.parametrize("horizontal,strength,modulus,contact", [
    (100, 100, 0, 17.8547185321028),  # Drag absorbs all the touchdown tension.
    (200, 100, 0, 9.16047358568205),
    (200, 0.25, 1000, 9.16047358568205),  # No lift-off row within the table.
])
def test_grounded_anchor_on_frictional_slope(by_span, horizontal, strength, modulus, contact):
    kind = replace(line((125,), strength=strength, modulus=modulus),
                   bottom_slope_deg=5, bottom_friction_percent=np.int32(100))
    table = dm.build_line_table(kind)
    # Check contact independently by summing bed rise and suspended rise.
    angle = math.radians(5)
    sine, cosine = math.sin(angle), math.cos(angle)
    touchdown = horizontal / cosine
    top_vertical = touchdown * sine + 10 * (125 - contact)
    rise = (math.hypot(horizontal, top_vertical) - touchdown) / 10
    assert contact * sine + rise == pytest.approx(100, abs=1e-12)
    tangent = max(0, touchdown - 10 * contact * (sine + cosine))
    span = contact * cosine + horizontal / 10 * (
        math.asinh(top_vertical / horizontal) - math.asinh(math.tan(angle))
    )
    if modulus:
        # The whole grounded part carries tension in this case.
        span += (horizontal * (125 - contact)
                 + contact * cosine * (touchdown + tangent) / 2) / 1_000_000
    if by_span:
        grounded, pull = dm.qinter_table(table, span)
        uplift = pull * 1000
    else:
        uplift, grounded = dm.anchor_pull(table, np.int32(horizontal))
    assert uplift == pytest.approx(tangent * sine, abs=1e-9)
    assert grounded == pytest.approx(contact, abs=1e-9)


def test_anchor_lift_off():
    table = dm.build_line_table(line())
    uplift = 5 * (100 * math.sqrt(1 + 2500**2 / 240000) - 500)
    span = 2500 * math.asinh(math.sqrt(240000) / 2500)
    assert dm.anchor_pull(table, 12500) == pytest.approx((uplift, 0), abs=1e-8)
    grounded, pull = dm.qinter_table(table, span)
    assert grounded == 0 and pull * 1000 == pytest.approx(uplift, abs=1e-8)
    assert dm.anchor_pull(table, 11999)[0] == 0


def suspended_uplift(length, horizontal, depth=100, weight=10):
    """Span and anchor uplift of a fully suspended inextensible catenary."""
    c = horizontal / weight
    chord = math.sqrt(length**2 - depth**2)  # = 2c sinh(span / 2c)
    span = 2 * c * math.asinh(chord / (2 * c))
    middle = math.acosh(length / chord)  # Mean of the end slope parameters.
    return span, horizontal * math.sinh(middle - span / (2 * c))


@pytest.mark.parametrize("by_span", [False, True], ids=["load", "span"])
@pytest.mark.parametrize("elastic", [False, True], ids=["rigid", "spring"])
def test_lift_off_on_table_row(by_span, elastic):
    # Row 6: 120050 * (5/49)**2 = 1250 lb, also 20 * (150**2 - 100**2) / 200.
    kind = line((150,), (20,), strength=120.05, modulus=1000 if elastic else 0)
    if elastic:
        kind = replace(kind, spring=dm.NonlinearSpring(10, 150, 1, 10, 2, 20))
    table = dm.build_line_table(kind)
    span, uplift = suspended_uplift(150, 1500, weight=20)
    if elastic:
        # EA = 1,000,000 lb and 1% of spring strength gives 0.1% strain.
        span += 150 * 1500 / 1_000_000 + 10 * 0.001
    if by_span:
        grounded, pull = dm.qinter_table(table, span)
        actual = pull * 1000
    else:
        actual, grounded = dm.anchor_pull(table, np.int32(1500))
    assert actual == pytest.approx(uplift, abs=1e-8)
    assert grounded == 0
    assert dm.anchor_pull(table, 1250) == (0, 0)
    assert dm.qinter_table(table, table.lift_off[1]) == (0, 0)


@pytest.mark.parametrize("value", [True, np.bool_(False), np.ma.masked, None, math.nan, 1j,
                                   datetime(2026, 1, 1), timedelta(1), np.datetime64("2026"),
                                   np.timedelta64(1), "bad"])
def test_catinb_rejects_invalid_model_inputs(value):
    kind = line()
    for field in ("length_ft", "weight_air_lb_ft", "area_in2", "modulus_ksi", "breaking_strength_kips"):
        with pytest.raises((TypeError, ValueError)):
            dm.build_line_table(replace(kind, segment1=replace(kind.segment1, **{field: value})))
    for field in ("water_depth_ft", "bottom_slope_deg", "bottom_friction_percent"):
        with pytest.raises((TypeError, ValueError)):
            dm.build_line_table(replace(kind, **{field: value}))
    spring = dm.NonlinearSpring(10, 100, 1, 10, 2, 30)
    for field in ("length_ft", "breaking_strength_kips", "ep1", "p1", "ep2", "p2"):
        with pytest.raises((TypeError, ValueError)):
            dm.build_line_table(replace(kind, spring=replace(spring, **{field: value})))


@pytest.mark.parametrize("column", ["h", "t", "u", "ha", "z", "p"])
def test_anchor_lookups_refuse_missing_columns(column):
    table = replace(dm.build_line_table(line()), **{column: []})
    for lookup in (dm.anchor_pull, dm.qinter_table):
        with pytest.raises(ValueError, match=column):
            lookup(table, 0)


@pytest.mark.parametrize("value", [True, np.bool_(False), np.ma.masked, None, math.nan, 1j,
                                   datetime(2026, 1, 1), timedelta(1), np.datetime64("2026"),
                                   np.timedelta64(1), "bad"])
def test_anchor_lookups_check_contact_and_transition(value):
    table = dm.build_line_table(line())
    for bad in (replace(table, z=[value, *table.z[1:]]),
                replace(table, u=[value, *table.u[1:]]),
                replace(table, lift_off=(*table.lift_off[:2], value))):
        for lookup in (dm.anchor_pull, dm.qinter_table):
            with pytest.raises((TypeError, ValueError)):
                lookup(bad, 0)


def test_short_line_uplift_by_span():
    # 200 ft line, 100 ft deep: lift-off at H = 10 * (200**2 - 100**2) / 200 = 1,500 lb.
    table = dm.build_line_table(line((200,)))
    span = 448 * math.asinh(math.sqrt(30000) / 448)
    uplift = 5 * (100 * math.sqrt(1 + 448**2 / 30000) - 200)
    assert (span, uplift) == pytest.approx(suspended_uplift(200, 2240))
    assert span == pytest.approx(169.1569236) and uplift == pytest.approx(386.5545, abs=1e-4)
    grounded, pull = dm.qinter_table(table, span)
    assert grounded == 0 and pull * 1000 == pytest.approx(uplift, abs=1e-8)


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
