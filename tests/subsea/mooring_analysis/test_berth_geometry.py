"""Line geometry at every tide and draft, checked against arithmetic done by hand."""

import math

import pytest

from digitalmodel.subsea.mooring_analysis.berth_geometry import (
    Body,
    Condition,
    LineSpec,
    line_geometry,
    sweep,
)
from digitalmodel.subsea.mooring_analysis.berth_pretension import BerthLine


def ship(**kw):
    # Chock 10 m forward of the origin, 5 m to port, 12 m above the keel.
    return Body("ship", 0, 0, kw.get("heading", 0), {"chock": (10, 5, 12)})


def test_floating_to_floating_line_ignores_tide():
    # Ship draft 6 m: chock at (10, 5, 6). Barge heading 90 deg at (19, 11), draft 2 m, fitting (-4, 3, 5).
    # Turning (-4, 3) by 90 deg gives (-3, -4), so the hook is at (16, 7, 3). Vector (6, 2, -3), length 7.
    barge = Body("barge", 19, 11, 90, {"bitt": (-4, 3, 5)})
    line = LineSpec("L1", "ship", "chock", "barge", "bitt", 500)
    for level in (-1.5, 0.0, 2.0):
        (g,) = line_geometry([ship(), barge], [line], level, {"ship": 6, "barge": 2})
        assert g.chock[0:2] == pytest.approx((10, 5))
        assert g.hook[0:2] == pytest.approx((16, 7))
        assert g.length_m == pytest.approx(7.0)
        assert g.vertical_angle_deg == pytest.approx(math.degrees(math.asin(3 / 7)))  # 25.377
        assert g.plan_angle_deg == pytest.approx(math.degrees(math.atan2(2, 6)))  # 18.435
        assert g.axis_angle_deg == pytest.approx(18.4349, abs=1e-4)


def test_floating_to_fixed_line_changes_with_tide_and_draft():
    # Bollard on the jetty at datum (16, 8, 4). Ship chock at (10, 5, 12 - draft + level).
    bollard = Body("jetty", 0, 0, 0, {"bollard": (16, 8, 4)}, floating=False)
    line = LineSpec("L2", "ship", "chock", "jetty", "bollard", 500)
    by_hand = {
        # (level, draft): (dz of vector, length)
        (0.0, 6.0): (-2.0, 7.0),  # vector (6, 3, -2)
        (2.0, 6.0): (-4.0, math.sqrt(61)),  # chock 2 m higher: (6, 3, -4)
        (-2.0, 6.0): (0.0, math.sqrt(45)),  # chock at bollard height: (6, 3, 0)
        (0.0, 8.0): (0.0, math.sqrt(45)),  # deeper draft lowers the chock 2 m
    }
    for (level, draft), (dz, length) in by_hand.items():
        (g,) = line_geometry([ship(), bollard], [line], level, {"ship": draft})
        assert g.length_m == pytest.approx(length)
        assert g.vertical_angle_deg == pytest.approx(-math.degrees(math.asin(dz / length)))
    # Sweep: the highest chock (level +2, draft 6) is the steepest, vertical angle asin(4 / sqrt 61) = 30.80 deg.
    s = sweep([ship(), bollard], [line], [-2, 0, 2], {"ship": [6, 8]})
    assert len(s.cases) == 6
    g = s.governing["L2"]
    assert (g.water_level_m, g.conditions["ship"].draft_m) == (2, 6)
    assert g.vertical_angle_deg == pytest.approx(math.degrees(math.asin(4 / math.sqrt(61))))
    assert s.length_range_m["L2"] == pytest.approx((math.sqrt(45), math.sqrt(61)))


def test_heading_turns_the_plan_angle():
    # Heading 90: the bow points along +y and the chock (10, 5) lands at (-5, 10). Bollard at (-5, 30, 6):
    # horizontal vector (0, 20) is dead ahead of the bow, so the plan angle is 0 and the axis angle 0.
    jetty = Body("jetty", 0, 0, 0, {"b": (-5, 30, 6)}, floating=False)
    line = LineSpec("head", "ship", "chock", "jetty", "b", 500)
    (g,) = line_geometry([ship(heading=90), jetty], [line], 0.0, {"ship": 6})
    assert g.chock[0:2] == pytest.approx((-5, 10))
    assert g.plan_angle_deg == pytest.approx(0, abs=1e-9)
    assert g.length_m == pytest.approx(20)
    assert g.vertical_angle_deg == pytest.approx(0, abs=1e-9)
    # A stern line leaves the same chock toward -y: plan angle 180, axis angle 0.
    jetty2 = Body("jetty", 0, 0, 0, {"b": (-5, -10, 6)}, floating=False)
    (g,) = line_geometry([ship(heading=90), jetty2], [line], 0.0, {"ship": 6})
    assert g.plan_angle_deg == pytest.approx(180)
    assert g.axis_angle_deg == pytest.approx(0, abs=1e-9)
    # A breast line (to +x of a bow along +y) is at 90 deg to the bow.
    jetty3 = Body("jetty", 0, 0, 0, {"b": (15, 10, 6)}, floating=False)
    (g,) = line_geometry([ship(heading=90), jetty3], [line], 0.0, {"ship": 6})
    assert g.plan_angle_deg == pytest.approx(90)


def test_trim_by_the_stern_lifts_the_bow_fittings():
    # tan(trim) = 0.5: sin = 1/sqrt5, cos = 2/sqrt5. Chock relative to the pivot: (10, 5, 12 - 6 = 6).
    # x' = (10 * 2 - 6 * 1) / sqrt5 = 6.2610, z' = (10 * 1 + 6 * 2) / sqrt5 = 9.8387 above the level.
    trim = math.degrees(math.atan(0.5))
    jetty = Body("jetty", 0, 0, 0, {"b": (20, 5, 0)}, floating=False)
    line = LineSpec("L", "ship", "chock", "jetty", "b", 500)
    (g,) = line_geometry([ship(), jetty], [line], 1.0, {"ship": Condition(6, trim)})
    assert g.chock[0] == pytest.approx(14 / math.sqrt(5))
    assert g.chock[2] == pytest.approx(1 + 22 / math.sqrt(5))
    # The bow is up, so the bow chock is higher than with no trim (7.0 above the datum).
    assert g.chock[2] > 7.0


def test_sweep_feeds_berth_line():
    bollard = Body("jetty", 0, 0, 0, {"bollard": (16, 8, 4)}, floating=False)
    line = LineSpec("L2", "ship", "chock", "jetty", "bollard", 700, count=2)
    s = sweep([ship(), bollard], [line], [2.0], {"ship": [6]})
    (b,) = s.berth_lines([line])
    assert isinstance(b, BerthLine)
    assert b.fairlead == pytest.approx((10, 5, 8))
    assert b.receiver == pytest.approx((16, 8, 4))
    assert (b.mbl_kn, b.count) == (700, 2)
    assert b.vertical_angle_deg == pytest.approx(math.degrees(math.asin(4 / math.sqrt(61))))


def test_bad_inputs_are_refused():
    jetty = Body("jetty", 0, 0, 0, {"b": (1, 1, 1)}, floating=False)
    line = LineSpec("L", "ship", "chock", "jetty", "b", 500)
    with pytest.raises(ValueError, match="give a draft"):
        line_geometry([ship(), jetty], [line], 0.0, {})
    with pytest.raises(ValueError, match="unknown body"):
        line_geometry([ship()], [line], 0.0, {"ship": 6})
    with pytest.raises(ValueError, match="no fitting"):
        line_geometry([ship(), jetty], [LineSpec("L", "ship", "nope", "jetty", "b", 1)], 0.0, {"ship": 6})
    with pytest.raises(ValueError, match="at least one draft"):
        sweep([ship(), jetty], [line], [0.0], {})
    with pytest.raises(ValueError, match="finite"):
        Condition(float("nan"))
