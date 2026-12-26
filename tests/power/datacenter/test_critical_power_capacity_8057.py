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

import math

import pytest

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
