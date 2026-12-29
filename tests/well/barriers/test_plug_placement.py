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
               np.ma.masked, np.float64("nan"), np.timedelta64("NaT"),
               np.timedelta64(5, "D"), np.timedelta64(2, "ns"),
               np.datetime64("2026-01-01")]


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


def test_required_interval_passes_own_check_decimal_rule():
    # Review repro A: base = 604.45 + 91.01 = 695.46; top = min(604.45 - 152.4,
    # 695.46 - 268.68) = min(452.05, 426.78) = 426.78. In floats base - ref is
    # 91.00999999999999, a few ULP short of 91.01, but within round-off.
    zone = PlugZone("z", "liner_top", 604.45)
    table = {"liner_top": PlugRule(1, 268.68, 152.4, 91.01, "b")}
    top, base = required_plug_interval(zone, table)
    assert top == pytest.approx(426.78, abs=1e-9) and base == pytest.approx(695.46, abs=1e-9)
    assert check_plug_placement(zone, table, top, base).defects == ()


def test_required_interval_passes_own_check_sweep():
    # Non-round rules as in the review sweep; every interval within the well
    # passes its own check, and a 1 mm shortening of either end fails it.
    rng = np.random.default_rng(6949)
    checked = 0
    for _ in range(5000):
        ref = round(float(rng.uniform(0, 5000)), int(rng.integers(1, 4)))
        dec = int(rng.integers(0, 3))
        length = round(float(rng.uniform(1, 300)), dec) or 1.0
        above = round(float(rng.uniform(1, 200)), dec) or 1.0
        below = round(float(rng.uniform(0, 100)), dec)
        zone = PlugZone("z", "reservoir", np.float64(ref))
        table = {"reservoir": PlugRule(np.int64(1), length, above, below, "b")}
        try:
            top, base = required_plug_interval(zone, table)
        except ValueError:
            # Judged against the rule, not the code: only ref < min_above is unmeetable.
            assert ref < above, (ref, length, above, below)
            continue
        checked += 1
        assert check_plug_placement(zone, table, top, base).passes, (ref, length, above, below)
        assert not check_plug_placement(zone, table, top, base - 1e-3).passes
        if top >= 1e-3:
            assert not check_plug_placement(zone, table, top + 1e-3, base).passes
    assert checked > 4000


@pytest.mark.parametrize("top, base, defects", [
    (1234.4, 1250.0, ()),                       # review repro B: 0.3 above, on the limit
    (1234.4 + 1e-9, 1250.0, ("above_reference",)),  # 1e-9 m short is still a defect
    (1234.5, 1250.0, ("above_reference",)),     # 0.2 < 0.3
])
def test_caller_value_on_decimal_limit(top, base, defects):
    zone = PlugZone("r", "reservoir", 1234.7)
    table = {"reservoir": PlugRule(1, 1.0, 0.3, 0.0, "b")}
    assert check_plug_placement(zone, table, top, base).defects == defects


@pytest.mark.parametrize("ref", [30.0, 0.0, np.int64(99), np.float64(99.9)])
def test_rule_not_met_below_md_zero_raises(ref):
    # Shallow rule needs 100 m above the reference: ref 30 would give top -70.
    zone = PlugZone("sh", "shallow", ref)
    with pytest.raises(ValueError, match="cannot be met below MD 0"):
        required_plug_interval(zone, TABLE)
    with pytest.raises(ValueError, match="cannot be met below MD 0"):
        check_plug_placement(zone, TABLE, 0.0, float(ref) + 1.0)


def test_rule_met_exactly_at_md_zero():
    # ref 100 = min_above 100: top = min(0, 100 - 50) = 0, base 100.
    zone = PlugZone("sh", "shallow", 100.0)
    assert required_plug_interval(zone, TABLE) == (0.0, 100.0)
    assert check_plug_placement(zone, TABLE, 0.0, 100.0).passes
    # min_above 0.1 + 0.2 is 0.30000000000000004 in floats, so ref 0.3 gives
    # top 0.3 - 0.30000000000000004 = -5.6e-17: round-off, clamped to MD 0.
    tiny = PlugZone("t", "reservoir", 0.3)
    table = {"reservoir": PlugRule(1, 0.3, 0.1 + 0.2, 0.0, "b")}
    top, base = required_plug_interval(tiny, table)
    assert top == 0.0 and check_plug_placement(tiny, table, top, base).passes


@pytest.mark.parametrize("count", [np.timedelta64("NaT"), np.timedelta64(5, "D"),
                                   np.timedelta64(2, "ns"), np.uint8(0)])
def test_timedelta_or_zero_count_refused(count):
    with pytest.raises(ValueError, match="required_barriers"):
        PlugRule(count, 100.0, 50.0, 0.0, "b")


def test_numpy_unsigned_count_accepted():
    rule = PlugRule(np.uint16(2), 100.0, 50.0, 0.0, "b")
    assert flow_zone(RES, {"reservoir": rule}).criteria.required_barriers == 2


@pytest.mark.parametrize("ref, rule, interval, plugs", [
    # shallow ref 60, rule (100, 50, 0): base 60, top min(10, -40) -> MD 0;
    # base max(60, 0 + 100) = 100. Plug (0, 100): length 100, above 60, below 40.
    # Plug (10, 110): length 100, above 50, below 50.
    (60.0, (100.0, 50.0, 0.0), (0.0, 100.0), [(0.0, 100.0), (10.0, 110.0)]),
    # liner top ref 80, rule (150, 30, 20): base 100, top min(50, -50) -> MD 0;
    # base max(100, 150) = 150. Plug (0, 150): length 150, above 80, below 70.
    (80.0, (150.0, 30.0, 20.0), (0.0, 150.0), [(0.0, 150.0)]),
    # ref equal to min_above 50, rule (100, 50, 0): top min(0, -50) -> 0, base 100.
    (np.int64(50), (100.0, 50.0, 0.0), (0.0, 100.0), [(0.0, 100.0)]),
])
def test_rule_met_from_md_zero_when_ref_reaches_min_above(ref, rule, interval, plugs):
    zone = PlugZone("z", "shallow", ref)
    table = {"shallow": PlugRule(np.uint8(1), *rule, "b")}
    assert required_plug_interval(zone, table) == interval
    for top, base in plugs:
        result = check_plug_placement(zone, table, top, base)
        assert result.passes and result.defects == ()
        assert (result.required_top_md_m, result.required_base_md_m) == interval
    # 1 mm shorter than the required base misses the length limit.
    assert check_plug_placement(zone, table, 0.0, interval[1] - 1e-3).defects == ("plug_length",)


def test_md_zero_boundary_round_off():
    # round_off(50, 50) = 64 * eps * 50 = 7.1e-13 m.
    table = {"shallow": PlugRule(1, 100.0, 50.0, 0.0, "b")}
    assert required_plug_interval(PlugZone("z", "shallow", 50.0 - 1e-13), table) == (0.0, 100.0)
    with pytest.raises(ValueError, match="shallower than min_above"):
        required_plug_interval(PlugZone("z", "shallow", 50.0 - 2e-12), table)


def test_shallow_sweep_raises_only_when_unmeetable():
    # Shallow references (0-400 m) as in the after-merge read: a raise must
    # mean ref < min_above; every returned interval passes its own check and
    # a plug 1 mm shorter at the base fails.
    rng = np.random.default_rng(7047)
    clamped = raised = 0
    for _ in range(3000):
        ref = round(float(rng.uniform(0, 400)), int(rng.integers(0, 3)))
        length = round(float(rng.uniform(1, 300)), 2) or 1.0
        above = round(float(rng.uniform(1, 200)), 2) or 1.0
        below = round(float(rng.uniform(0, 100)), 2)
        zone = PlugZone("z", "liner_top", ref)
        table = {"liner_top": PlugRule(1, length, above, below, "b")}
        try:
            top, base = required_plug_interval(zone, table)
        except ValueError:
            assert ref < above
            raised += 1
            continue
        assert ref >= above
        if top == 0.0:
            clamped += 1
            assert base == max(ref + below, length)
        assert check_plug_placement(zone, table, top, base).passes, (ref, length, above, below)
        assert not check_plug_placement(zone, table, top, base - 1e-3).passes
    assert clamped > 100 and raised > 100


def test_placement_freezes_validated_scalars():
    length, ref = np.array(50.), np.array(100.)
    table = {"shallow": PlugRule(1, length, 10, 5, "field")}
    zone = PlugZone("S", "shallow", ref)
    length[...] = ref[...] = np.nan
    assert zone.reference_md_m == 100
    assert check_plug_placement(zone, table, 90, 105).defects == ("plug_length",)
