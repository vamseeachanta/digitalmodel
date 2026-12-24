"""Hand-checked P&A plug placement per zone kind (#3831).

The rule numbers are synthetic screening inputs, not values from a standard.
"""

import datetime

import numpy as np
import pytest

from digitalmodel.well.barriers import (
    PermanentBarrier, screen_permanent_barriers,
)
from digitalmodel.well.barriers.plug_placement import (
    PlugRule, PlugZone, check_plug_placement, flow_zone, required_plug_interval,
)

TABLE = {
    "reservoir": PlugRule(2, 100.0, 50.0, 0.0, "synthetic reservoir rule"),
    "liner_top": PlugRule(1, 100.0, 50.0, 50.0, "synthetic liner-top rule"),
    "shallow": PlugRule(1, 50.0, 100.0, 0.0, "synthetic shallow rule"),
}
RES = PlugZone("res", "reservoir", 3000.0)


def test_required_interval_per_kind_by_hand():
    # reservoir: base 3000 + 0; top min(3000 - 50, 3000 - 100) = 2900.
    assert required_plug_interval(RES, TABLE) == (2900.0, 3000.0)
    # liner top: base 2500 + 50 = 2550; top min(2450, 2550 - 100) = 2450.
    assert required_plug_interval(PlugZone("lt", "liner_top", 2500.0), TABLE) == (2450.0, 2550.0)
    # shallow: base 400; top min(400 - 100, 400 - 50) = 300.
    assert required_plug_interval(PlugZone("sh", "shallow", 400.0), TABLE) == (300.0, 400.0)


@pytest.mark.parametrize("top, base, defects", [
    (2900.0, 3000.0, ()),                       # exactly the minimum, inclusive
    (2920.0, 3010.0, ("plug_length",)),         # 90 < 100
    (2960.0, 3080.0, ("above_reference",)),     # 3000 - 2960 = 40 < 50
    (2800.0, 2990.0, ("below_reference",)),     # base 10 above the zone top
    (2990.0, 2995.0, ("plug_length", "above_reference", "below_reference")),
])
def test_reservoir_plug_defects(top, base, defects):
    r = check_plug_placement(RES, TABLE, top, base)
    assert r.defects == defects and r.passes is (not defects)
    assert (r.required_top_md_m, r.required_base_md_m) == (2900.0, 3000.0)


def test_liner_top_plug_must_straddle():
    lt = PlugZone("lt", "liner_top", 2500.0)
    assert check_plug_placement(lt, TABLE, 2440.0, 2560.0).passes
    # Base 2540 is only 40 below the liner top (rule 50).
    assert check_plug_placement(lt, TABLE, 2400.0, 2540.0).defects == ("below_reference",)


def test_numpy_integer_inputs():
    table = {"shallow": PlugRule(np.int32(1), np.int64(50), np.int32(100), np.int32(0), "b")}
    zone = PlugZone("sh", "shallow", np.int32(400))
    r = check_plug_placement(zone, table, np.int32(300), np.int64(400))
    assert r.passes and (r.required_top_md_m, r.required_base_md_m) == (300.0, 400.0)
    fz = flow_zone(zone, table)
    assert type(fz.criteria.required_barriers) is int and fz.top_md_m == 400.0


def test_flow_zone_feeds_permanent_screen():
    fz = flow_zone(RES, TABLE)
    assert (fz.zone_id, fz.top_md_m) == ("res", 3000.0)
    c = fz.criteria
    assert (c.required_barriers, c.min_plug_length_md_m, c.min_above_zone_md_m) == (2, 100.0, 50.0)
    plugs = [PermanentBarrier(f"p{i}", "res", top, top + 100.0, 60.0, 40.0, True, True, f"g{i}", "log")
             for i, top in enumerate((2900.0, 2700.0))]
    screen = screen_permanent_barriers([fz], plugs, gas_migration=False,
                                       sustained_casing_pressure=False)
    assert screen.meets_screen and screen.zones[0].qualified_barriers == ("p0", "p1")
    one = screen_permanent_barriers([fz], plugs[:1], gas_migration=False,
                                    sustained_casing_pressure=False)
    assert one.zones[0].flags == ("barrier_count",)


BAD_SCALARS = [True, np.bool_(True), float("nan"), float("inf"), None, "10",
               1 + 2j, datetime.timedelta(1), datetime.datetime(2026, 1, 1),
               np.ma.masked]


@pytest.mark.parametrize("bad", BAD_SCALARS)
def test_bad_scalars_refused_for_every_input(bad):
    for field in range(1, 4):
        args = [1, 100.0, 50.0, 0.0, "b"]
        args[field] = bad
        with pytest.raises((TypeError, ValueError)):
            PlugRule(*args)
    with pytest.raises((TypeError, ValueError)):
        PlugRule(bad, 100.0, 50.0, 0.0, "b")
    with pytest.raises((TypeError, ValueError)):
        PlugZone("z", "reservoir", bad)
    with pytest.raises((TypeError, ValueError)):
        check_plug_placement(RES, TABLE, bad, 3000.0)
    with pytest.raises((TypeError, ValueError)):
        check_plug_placement(RES, TABLE, 2900.0, bad)


@pytest.mark.parametrize("args", [
    (0, 100.0, 50.0, 0.0, "b"), (1.0, 100.0, 50.0, 0.0, "b"),
    (1, 0.0, 50.0, 0.0, "b"), (1, 100.0, 0.0, 0.0, "b"),
    (1, 100.0, 50.0, -1.0, "b"), (1, 100.0, 50.0, 0.0, "  "),
])
def test_rule_domain(args):
    with pytest.raises((TypeError, ValueError)):
        PlugRule(*args)


def test_zone_table_and_interval_domain():
    for kind in ("Reservoir", "cap_rock", None, 1):
        with pytest.raises(ValueError):
            PlugZone("z", kind, 10.0)
    for zid in ("", None):
        with pytest.raises(ValueError):
            PlugZone(zid, "reservoir", 10.0)
    with pytest.raises(ValueError):
        PlugZone("z", "reservoir", -1.0)
    with pytest.raises(ValueError, match="no PlugRule"):
        required_plug_interval(RES, {"shallow": TABLE["shallow"]})
    with pytest.raises(TypeError):
        flow_zone(RES, [TABLE["reservoir"]])
    with pytest.raises(TypeError):
        check_plug_placement("res", TABLE, 2900.0, 3000.0)
    with pytest.raises(ValueError):
        check_plug_placement(RES, TABLE, 3000.0, 3000.0)
    with pytest.raises(ValueError):
        check_plug_placement(RES, TABLE, -1.0, 3000.0)
