"""Critical power capacity and redundancy screen (issue #8057).

Hand-checked values (arithmetic shown beside each assertion):
- N+1: four 500 kW UPS modules on one parallel bus, derating 0.95, load 1,350 kW.
  Usable per module 475 kW; installed usable 1,900 kW; with the largest module
  lost 1,425 kW >= 1,350 kW, so no shortfall.
- 2N: two 1,000 kW paths, derating 0.9, load 1,000 kW. Usable per path 900 kW;
  one path lost leaves 900 kW, shortfall 100 kW.
- Block redundant: three active 600 kW blocks and one 600 kW reserve, load
  1,500 kW shared 500 kW per active block. Any active block lost: the reserve
  carries its 500 kW, no shortfall; utilisation 500 / 600.
- Capacity-outage table: five identical 40 MW units, forced outage rate 0.01,
  binomial: P(0 out) = 0.99^5 = 0.9509900499, P(1 out) = 5 (0.01) 0.99^4 =
  0.0480298005, P(2 out) = 10 (0.01)^2 0.99^3 = 0.000970299.
"""

from __future__ import annotations

import datetime
import math
from collections import defaultdict
from decimal import Decimal
from fractions import Fraction
from itertools import product

import numpy as np
import pytest

from digitalmodel.power.datacenter import critical_power_capacity as power

from digitalmodel.power.datacenter.critical_power_capacity import (
    capacity_outage_table,
    critical_power_capacity_screen,
    power_path_availability,
)


def test_n_plus_1_parallel_bus_hand_value():
    r = critical_power_capacity_screen(
        1350.0, "N+1", [500.0] * 4, derating_factors={"ambient": 0.95}
    )
    assert r["usable_kw_per_path"] == pytest.approx([475.0] * 4)
    assert r["usable_kw"] == pytest.approx(1900.0)
    assert r["utilisation"] == pytest.approx(1350.0 / 1900.0)
    assert r["worst_single_failure"]["remaining_kw"] == pytest.approx(1425.0)
    assert r["worst_single_failure"]["shortfall_kw"] == 0.0
    assert r["concurrently_maintainable"] is True
    assert r["fault_tolerant"] is False  # one shared output bus
    assert any("parallel bus" in s for s in r["single_points_of_failure"])


def test_n_plus_1_overloaded_after_failure():
    r = critical_power_capacity_screen(1500.0, "N+1", [500.0] * 4, {"ambient": 0.95})
    # 1,425 kW left after one module: 75 kW short
    assert r["worst_single_failure"]["shortfall_kw"] == pytest.approx(75.0)
    assert r["concurrently_maintainable"] is False
    assert any("module 1" in s for s in r["single_points_of_failure"])


def test_2n_hand_value():
    r = critical_power_capacity_screen(1000.0, "2N", [1000.0, 1000.0], {"altitude": 0.9})
    assert r["usable_kw_per_path"] == pytest.approx([900.0, 900.0])
    assert r["usable_kw"] == pytest.approx(900.0)  # one path must carry it all
    assert r["path_load_kw"] == pytest.approx([500.0, 500.0])
    assert r["worst_single_failure"]["shortfall_kw"] == pytest.approx(100.0)
    assert r["concurrently_maintainable"] is False


def test_2n_passes_and_is_fault_tolerant():
    r = critical_power_capacity_screen(800.0, "2N", [1000.0, 1000.0], {"altitude": 0.9})
    assert r["worst_single_failure"]["shortfall_kw"] == 0.0
    assert r["concurrently_maintainable"] is True
    assert r["fault_tolerant"] is True
    assert r["utilisation"] == pytest.approx(400.0 / 900.0)


def test_block_redundant_hand_value():
    r = critical_power_capacity_screen(1500.0, "block_redundant", [600.0] * 4)
    assert r["path_load_kw"] == pytest.approx([500.0, 500.0, 500.0, 0.0])
    assert r["usable_kw"] == pytest.approx(1800.0)
    assert r["worst_single_failure"]["shortfall_kw"] == 0.0
    assert r["utilisation"] == pytest.approx(500.0 / 600.0)
    assert r["concurrently_maintainable"] is True


def test_block_redundant_small_reserve_short():
    # reserve 400 kW cannot pick up a 500 kW block: 100 kW short
    r = critical_power_capacity_screen(1500.0, "block_redundant", [600.0, 600.0, 600.0, 400.0])
    assert r["worst_single_failure"]["shortfall_kw"] == pytest.approx(100.0)


def test_n_topology_every_module_spof():
    r = critical_power_capacity_screen(900.0, "N", [500.0, 500.0])
    assert r["worst_single_failure"]["shortfall_kw"] == pytest.approx(400.0)
    assert r["concurrently_maintainable"] is False
    assert len([s for s in r["single_points_of_failure"] if s.startswith("module")]) == 2


def test_maintenance_mode_removes_largest_unit_first():
    # N+1, 4 x 475 kW usable, one out for maintenance: 1,425 kW; a further failure
    # leaves 950 kW against 1,350 kW: 400 kW short
    r = critical_power_capacity_screen(
        1350.0, "N+1", [500.0] * 4, {"ambient": 0.95}, maintenance_mode=True
    )
    assert r["usable_kw"] == pytest.approx(1425.0)
    assert r["worst_single_failure"]["shortfall_kw"] == pytest.approx(400.0)


def test_load_above_capacity_flagged():
    r = critical_power_capacity_screen(2000.0, "N+1", [500.0] * 4)
    assert r["normal_shortfall_kw"] == pytest.approx(0.0)
    r = critical_power_capacity_screen(2100.0, "N+1", [500.0] * 4)
    assert r["normal_shortfall_kw"] == pytest.approx(100.0)
    assert any("exceeds" in w for w in r["warnings"])


@pytest.mark.parametrize(
    "args",
    [
        (0.0, "N+1", [500.0]),
        (100.0, "N+1", []),
        (100.0, "N+1", [-1.0]),
        (100.0, "3N", [500.0]),
        (100.0, "2N", [500.0, 500.0, 500.0]),
        (100.0, "block_redundant", [500.0]),
        (math.nan, "N", [500.0]),
    ],
)
def test_bad_inputs_raise(args):
    with pytest.raises(ValueError):
        critical_power_capacity_screen(*args)


def test_bad_derating_raises():
    with pytest.raises(ValueError):
        critical_power_capacity_screen(100.0, "N", [500.0], {"x": 1.2})
    with pytest.raises(ValueError):
        critical_power_capacity_screen(100.0, "N", [500.0], {"x": 0.0})


def test_basis_and_review_returned():
    r = critical_power_capacity_screen(100.0, "N", [500.0])
    assert r["review"] == []
    assert "screening" in r["notice"].lower()
    assert any("215.2" in s for s in r["references"])


def test_capacity_outage_table_binomial_hand_values():
    table = capacity_outage_table([40.0] * 5, [0.01] * 5)
    p = {row["capacity_out"]: row["probability"] for row in table}
    assert p[0.0] == pytest.approx(0.99**5, rel=1e-12)
    assert p[0.0] == pytest.approx(0.9509900499, abs=1e-10)
    assert p[40.0] == pytest.approx(0.0480298005, abs=1e-10)
    assert p[80.0] == pytest.approx(0.000970299, abs=1e-12)
    assert sum(p.values()) == pytest.approx(1.0, abs=1e-12)
    # cumulative probability of an outage >= 40 MW = 1 - P(0)
    cum = {row["capacity_out"]: row["cumulative_probability"] for row in table}
    assert cum[40.0] == pytest.approx(1 - 0.99**5, rel=1e-12)


def test_capacity_outage_table_unequal_units():
    table = capacity_outage_table([100.0, 50.0], [0.1, 0.2])
    p = {row["capacity_out"]: row["probability"] for row in table}
    assert p[0.0] == pytest.approx(0.9 * 0.8)
    assert p[50.0] == pytest.approx(0.9 * 0.2)
    assert p[100.0] == pytest.approx(0.1 * 0.8)
    assert p[150.0] == pytest.approx(0.1 * 0.2)


def test_power_path_availability_lolp():
    # 5 x 40 MW, FOR 0.01, load 150 MW: lost load when more than one unit is out
    r = power_path_availability([40.0] * 5, [0.01] * 5, 150.0)
    lolp = 1 - 0.99**5 - 5 * 0.01 * 0.99**4
    assert r["loss_of_load_probability"] == pytest.approx(lolp, rel=1e-10)
    assert r["availability"] == pytest.approx(1 - lolp, rel=1e-12)
    assert r["loss_of_load_h_per_yr"] == pytest.approx(lolp * 8760.0, rel=1e-10)


def test_power_path_availability_n_plus_k():
    r = power_path_availability([500.0] * 4, [0.02] * 4, 1350.0, n_plus_k=1)
    assert r["units_required_n"] == 3
    assert r["units_installed"] == 4
    assert r["meets_n_plus_k"] is True
    r = power_path_availability([500.0] * 4, [0.02] * 4, 1350.0, n_plus_k=2)
    assert r["meets_n_plus_k"] is False


def test_power_path_availability_bad_inputs():
    with pytest.raises(ValueError):
        power_path_availability([40.0], [1.5], 10.0)
    with pytest.raises(ValueError):
        power_path_availability([40.0, 40.0], [0.01], 10.0)


def test_maintenance_mode_2n_one_path_carries_everything():
    # one 900 kW path left carries the whole 800 kW: utilisation 800 / 900
    r = critical_power_capacity_screen(
        800.0, "2N", [1000.0, 1000.0], {"altitude": 0.9}, maintenance_mode=True
    )
    assert r["utilisation"] == pytest.approx(800.0 / 900.0)
    assert r["path_load_kw"] == pytest.approx([0.0, 800.0])
    assert r["worst_single_failure"]["shortfall_kw"] == pytest.approx(800.0)


def test_maintenance_mode_block_reserve_takes_a_share():
    # 3 x 600 kW active + 400 kW reserve, load 1,200 kW (400 kW per block): block 1 out,
    # reserve carries 400 kW at 400 / 400
    r = critical_power_capacity_screen(
        1200.0, "block_redundant", [600.0, 600.0, 600.0, 400.0], maintenance_mode=True
    )
    assert r["path_load_kw"] == pytest.approx([0.0, 400.0, 400.0, 400.0])
    assert r["utilisation"] == pytest.approx(1.0)


def test_single_unit_maintenance_refused():
    with pytest.raises(ValueError):
        critical_power_capacity_screen(100.0, "N", [500.0], maintenance_mode=True)


def test_published_wscc9_outage_example():
    """pwsyseng, revision 459d869f, lesson 18 §§1–3 (docs/examples/critical-power-outages.md)."""
    ratings = [60_000] * 3 + [90_000] * 2 + [50_000] * 2
    percentages = [4] * 3 + [5] * 2 + [7] * 2
    rates = [p / 100 for p in percentages]
    result = power_path_availability(ratings, rates, 310_000, n_plus_k=2)
    table = result["capacity_outage_table"]

    # Independent integer weights for all 128 patterns, denominator 100**7.
    weights = defaultdict(int)
    for down in product((False, True), repeat=7):
        outage = sum(c for c, d in zip(ratings, down) if d)
        weights[outage] += math.prod(p if d else 100 - p for p, d in zip(percentages, down))
    assert len(table) == len(weights) == 33
    for row, out in zip(table, sorted(weights)):
        tail = sum(w for c, w in weights.items() if c >= out)
        assert row["capacity_out"] == out
        assert row["probability"] == pytest.approx(weights[out] / 100**7, rel=1e-13, abs=0)
        assert row["cumulative_probability"] == pytest.approx(tail / 100**7, rel=1e-13, abs=0)

    # Published to 0.1 percentage point, cells 18_adequacy-004 and -008.
    assert round(100 * table[0]["probability"], 1) == 69.1
    at_150 = next(row for row in table if row["capacity_out"] == 150_000)
    assert round(100 * at_150["cumulative_probability"], 1) == 1.5
    # At 150 MW out, 460 - 150 = 310 MW exactly carries the load.
    assert result["loss_of_load_probability"] == pytest.approx(0.005883746176, abs=1e-14)
    assert result["availability"] == pytest.approx(0.994116253824, abs=1e-14)
    assert result["meets_n_plus_k"] is False  # two 90 MW losses leave 280 MW
    assert result["review"] == []
    assert any("assumed" in ref and "493" in ref for ref in result["references"])
    above = power_path_availability(ratings, rates, 310_001)
    assert above["loss_of_load_probability"] == pytest.approx(0.014970593152, abs=1e-14)


@pytest.mark.parametrize("rating", [490.0, 700 * 0.7])
def test_derated_units_carry_exact_load_after_one_outage(rating):
    # Two 700 kW units at 70% carry 980 kW. As in the MCP hand check
    # (mcp_ported_functions.yaml), loss requires two or three independent outages.
    result = power_path_availability([rating] * 3, [0.02] * 3, 980, n_plus_k=1)
    assert result["units_required_n"] == 2
    assert result["meets_n_plus_k"] is True
    # 3 * 0.02**2 * 0.98 + 0.02**3
    assert result["loss_of_load_probability"] == pytest.approx(0.001184, rel=1e-13)


def test_derated_load_boundary():
    # The adjacent loads on either side of 980 kW must preserve the ordering.
    ratings = [700 * 0.7] * 3
    below = power_path_availability(ratings, [0.02] * 3, math.nextafter(980, 0.0), 1)
    above = power_path_availability(ratings, [0.02] * 3, math.nextafter(980, math.inf), 1)
    assert below["units_required_n"] == 2
    assert above["units_required_n"] == 3
    assert below["loss_of_load_probability"] < above["loss_of_load_probability"]


def test_derated_units_beyond_one_float_step_are_short():
    rating = math.nextafter(700 * 0.7, 0.0)
    result = power_path_availability([rating] * 3, [0.02] * 3, 980, n_plus_k=1)
    assert result["units_required_n"] == 3
    assert result["meets_n_plus_k"] is False
    # Any outage loses load, P = 1 - 0.98**3.
    assert result["loss_of_load_probability"] == pytest.approx(0.058808, rel=1e-13)


def test_small_deficits_are_failures():
    load = math.nextafter(1.0, math.inf)
    result = power_path_availability([1, 1], [0.1, 0.2], load, 1)
    # Either unit out now loses load, P = 1 - 0.9 * 0.8.
    assert result["loss_of_load_probability"] == pytest.approx(0.28)
    assert result["meets_n_plus_k"] is False
    screen = critical_power_capacity_screen(load, "2N", [1, 2])
    # Decimal input 1.0000000000000002 kW minus the surviving 1 kW.
    assert screen["worst_single_failure"]["shortfall_kw"] == 2e-16
    assert not screen["concurrently_maintainable"]
    assert not screen["fault_tolerant"]


def test_distinct_outages_and_rare_tail():
    # Two different ratings once rounded to the same outage. Only the larger
    # unit carries the load. Its outage alone determines LOLP.
    r = power_path_availability([1, 1.0000000004], [0.1, 0.2], 1.0000000002)
    assert len(r["capacity_outage_table"]) == 4
    assert r["loss_of_load_probability"] == pytest.approx(0.2)
    rare = capacity_outage_table([1] * 10, [0.01] * 10)
    assert rare[-1]["cumulative_probability"] == pytest.approx(1e-20, rel=1e-13, abs=0)


def test_permanently_out_unit_cannot_supply_reserve():
    result = power_path_availability([1, 1], [0, 1], 1, 1)
    assert result["availability"] == 1
    assert not result["meets_n_plus_k"]
    assert power_path_availability([0.1, 0.2], [0, 0], 0.3)["availability"] == 1


def test_unequal_parallel_modules_cannot_cover_declared_reserve():
    # The largest two modules removed together leave only 100 kW. A single
    # loss leaves at least 300 kW, so the separate maintenance check holds.
    result = critical_power_capacity_screen(250, "N+2", [500, 200, 100])
    assert result["concurrently_maintainable"]
    assert any("N+2 fails" in w and "150 kW" in w for w in result["warnings"])


def test_maintenance_tie_exposes_weaker_survivor():
    # Both further losses leave zero, but taking B out first leaves 800 - 700 kW short.
    result = critical_power_capacity_screen(800, "2N", [700, 900], maintenance_mode=True)
    assert result["maintenance_unit"] == "path B"
    assert result["normal_shortfall_kw"] == 100
    assert result["worst_single_failure"]["shortfall_kw"] == 800
    assert not result["fault_tolerant"]


def test_no_serviceable_unit_fails_even_at_tiny_load():
    result = power_path_availability([1], [1], 1e-12, 0)
    assert result["units_required_n"] is None
    assert result["meets_n_plus_k"] is False
    assert result["loss_of_load_probability"] == 1
    assert result["availability"] == 0
    assert result["loss_of_load_h_per_yr"] == 8760


@pytest.mark.parametrize("bad", [None, True, "1", math.nan, math.inf, -1])
def test_refuse_invalid_numbers(bad):
    with pytest.raises(ValueError, match="unit_ratings"):
        capacity_outage_table([bad], [0.1])
    with pytest.raises(ValueError, match="forced_outage_rates"):
        capacity_outage_table([1], [bad])
    with pytest.raises(ValueError, match="load_kw"):
        power_path_availability([1], [0.1], bad)
    with pytest.raises(ValueError, match="n_plus_k"):
        power_path_availability([1], [0.1], 1, bad)
    with pytest.raises(ValueError, match="derating"):
        critical_power_capacity_screen(1, "N", [1], bad)
    with pytest.raises(ValueError, match="path_ratings_kw"):
        critical_power_capacity_screen(1, "N", [bad])


@pytest.mark.parametrize("bad", [None, True, "1", b"1", {1: 1}])
def test_refuse_invalid_sequences(bad):
    with pytest.raises(ValueError, match="unit_ratings"):
        capacity_outage_table(bad, [0])
    with pytest.raises(ValueError, match="forced_outage_rates"):
        capacity_outage_table([1], bad)


def test_refuse_bad_controls_and_overflow():
    for bad in (None, "false", 1, math.nan):
        with pytest.raises(ValueError, match="maintenance_mode"):
            critical_power_capacity_screen(1, "2N", [1, 1], maintenance_mode=bad)
    with pytest.raises(ValueError, match="topology"):
        critical_power_capacity_screen(1, "N+0", [1])
    with pytest.raises(ValueError, match="n_plus_k"):
        power_path_availability([1], [0], 1, 0.5)
    with pytest.raises(ValueError, match="unit_ratings"):
        power_path_availability([1e308, 1e308], [0, 0], 1)
    with pytest.raises(ValueError, match="unit_ratings"):
        capacity_outage_table([1e20, 1], [0.5, 0.5])


def test_dependence_can_raise_or_lower_availability():
    # Both units required. Coincident outages give 0.98, disjoint ones 0.96.
    result = power_path_availability([500, 500], [0.02, 0.02], 900)
    assert 0.96 < result["availability"] == 0.9604 < 0.98
    assert "either direction" in power.__doc__
    assert any("either direction" in w for w in result["warnings"])


def test_equipment_derating_is_an_assumption():
    result = critical_power_capacity_screen(800, "N", [1000], 1 / 1.25)
    assert result["usable_kw"] == 800
    assert "assumed equipment derating" in power.__doc__
    assert any("assumed equipment derating" in r and "215.3" in r for r in result["references"])


# After-merge read of #8646: the screen and power_path_availability give one
# verdict for caller-derated ratings. 700 * 0.7 is 489.99999999999994 in
# binary64, 6e-14 kW (half of one float step at 980 kW) below 490 kW.
DERATED = 700 * 0.7


def test_screen_n_plus_1_agrees_with_availability_for_derated_modules():
    screen = critical_power_capacity_screen(980, "N+1", [DERATED] * 3)
    availability = power_path_availability([DERATED] * 3, [0.02] * 3, 980, n_plus_k=1)
    assert availability["meets_n_plus_k"] is True
    # Two survivors hold 2 * 489.99999999999994 = 979.99999999999988 kW,
    # within one float step of 980 kW, the same allowance as availability.
    assert screen["worst_single_failure"]["shortfall_kw"] == 0.0
    assert screen["concurrently_maintainable"] is True
    assert not any("N+1 fails" in w for w in screen["warnings"])
    assert not any(s.startswith("module") for s in screen["single_points_of_failure"])
    # Derating passed separately is exact and gives the same verdict.
    exact = critical_power_capacity_screen(980, "N+1", [700] * 3, 0.7)
    assert exact["concurrently_maintainable"] is True


def test_screen_declared_reserve_check_uses_same_allowance():
    # N+2: the two smallest of four modules hold 979.99999999999988 kW.
    screen = critical_power_capacity_screen(980, "N+2", [DERATED] * 4)
    assert not any("N+2 fails" in w for w in screen["warnings"])


@pytest.mark.parametrize(
    "load, topology, ratings",
    [
        (490, "2N", [DERATED] * 2),  # one path, 489.99999999999994 kW, carries 490 kW
        (980, "block_redundant", [DERATED] * 3),  # 490 kW share per block
    ],
)
def test_screen_derated_2n_and_block_carry_boundary_load(load, topology, ratings):
    screen = critical_power_capacity_screen(load, topology, ratings)
    assert screen["normal_shortfall_kw"] == 0.0
    assert screen["worst_single_failure"]["shortfall_kw"] == 0.0
    assert screen["concurrently_maintainable"] is True
    # #8074 follow-up: a block design lists its transfer switch, so only 2N passes.
    assert screen["fault_tolerant"] is (topology == "2N")


def test_screen_derated_numpy_types_agree():
    ratings = [np.float64(700) * np.float64(0.7)] * 3
    assert critical_power_capacity_screen(np.int64(980), "N+1", ratings)["concurrently_maintainable"]
    exact = critical_power_capacity_screen(np.int64(980), "N+1", [np.int64(700)] * 3, np.float64(0.7))
    assert exact["usable_kw_per_path"] == [490.0] * 3


def test_screen_beyond_one_float_step_is_still_short():
    rating = math.nextafter(DERATED, 0.0)
    screen = critical_power_capacity_screen(980, "N+1", [rating] * 3)
    availability = power_path_availability([rating] * 3, [0.02] * 3, 980, n_plus_k=1)
    assert availability["meets_n_plus_k"] is False
    assert screen["concurrently_maintainable"] is False
    assert screen["worst_single_failure"]["shortfall_kw"] > 0
    assert any("N+1 fails" in w for w in screen["warnings"])


_TIME_AND_HIDDEN = [
    np.timedelta64(1),
    np.timedelta64("NaT"),
    np.datetime64("2020-01-01"),
    datetime.timedelta(seconds=1),
    datetime.datetime(2020, 1, 1),
    np.ma.masked,
    np.ma.array(1.0, mask=True),
    1 + 0j,
    np.complex128(1),
    np.True_,
    np.float64("nan"),
    "1 kW",
]


@pytest.mark.filterwarnings("ignore:Warning. converting a masked element")
@pytest.mark.parametrize("bad", _TIME_AND_HIDDEN, ids=repr)
def test_refuse_time_masked_complex_and_text_everywhere(bad):
    calls = [
        lambda: critical_power_capacity_screen(bad, "N", [1]),
        lambda: critical_power_capacity_screen(1, "N", [bad]),
        lambda: critical_power_capacity_screen(1, "N", [1], bad),
        lambda: critical_power_capacity_screen(1, "N", [1], {"ambient": bad}),
        lambda: critical_power_capacity_screen(1, bad, [1]),
        lambda: critical_power_capacity_screen(1, "2N", [1, 1], maintenance_mode=bad),
        lambda: power_path_availability([bad], [0.1], 1),
        lambda: power_path_availability([1], [bad], 1),
        lambda: power_path_availability([1], [0.1], bad),
        lambda: power_path_availability([1], [0.1], 1, bad),
        lambda: capacity_outage_table([bad], [0.1]),
        lambda: capacity_outage_table([1], [bad]),
    ]
    for call in calls:
        with pytest.raises(ValueError):
            call()


def test_n_plus_k_refuses_timedelta_and_accepts_numpy_integer():
    # np.timedelta64 subclasses np.signedinteger, so an Integral test passes it.
    with pytest.raises(ValueError, match="n_plus_k"):
        power_path_availability([1, 1], [0.1, 0.1], 1, np.timedelta64(1))
    assert power_path_availability([1, 1], [0.1, 0.1], 1, np.int64(1))["meets_n_plus_k"] is True


def test_refuse_fully_missing_column():
    with pytest.raises(ValueError, match="path_ratings_kw"):
        critical_power_capacity_screen(1, "N", [None, None, None])
    with pytest.raises(ValueError, match="forced_outage_rates"):
        power_path_availability([1, 1], [None, None], 1)
    with pytest.raises(ValueError, match="forced_outage_rates"):
        power_path_availability([1, 1], [math.nan, math.nan], 1)


_JUST_ABOVE_ONE = [
    1 + Fraction(1, 10**20),
    Decimal("1.00000000000000000001"),
]


@pytest.mark.parametrize("above", _JUST_ABOVE_ONE, ids=repr)
def test_refuse_exact_probability_or_derating_just_above_one(above):
    # float(1 + 1e-20) is 1.0, so a float range check alone lets it through and
    # the outage table then holds a probability of 1 - q = -1e-20.
    with pytest.raises(ValueError, match="forced_outage_rates"):
        capacity_outage_table([100], [above])
    with pytest.raises(ValueError, match="forced_outage_rates"):
        power_path_availability([100, 100], [above, 0], 100, 1)
    with pytest.raises(ValueError, match="derating"):
        critical_power_capacity_screen(100, "N", [100], above)
    with pytest.raises(ValueError, match="derating"):
        critical_power_capacity_screen(100, "N", [100], {"ambient": above})
    # exactly 1 stays accepted for both
    rows = capacity_outage_table([100], [Fraction(1)])
    assert [(r["capacity_out"], r["probability"]) for r in rows] == [(0.0, 0.0), (100.0, 1.0)]
    exact_one = critical_power_capacity_screen(100, "N", [100], Decimal("1"))
    assert exact_one["worst_single_failure"]["shortfall_kw"] == 100.0
