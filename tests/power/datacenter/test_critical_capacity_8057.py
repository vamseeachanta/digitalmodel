"""Independent hand checks for the critical power capacity screen (#8057).

Reference block: four 1000 kW UPS paths with a single combined derating factor
of 0.80, so 800 kW is usable per path and 3200 kW is installed usable. Every
rating and derating factor is a test input; no code table is involved.
"""

import math

import pytest

from digitalmodel.power.datacenter.critical_capacity import (
    TOPOLOGIES,
    capacity_outage_table,
    critical_power_capacity_screen,
    power_path_availability,
    redundant_path_count,
)

EXACT = {"rel": 1e-12}
FOUR = (1000.0, 1000.0, 1000.0, 1000.0)
NEC = {"continuous_load": 0.80}


def test_redundant_path_count_by_topology():
    assert redundant_path_count("n", 4) == 0
    assert redundant_path_count("n+1", 4) == 1
    assert redundant_path_count("n+2", 4) == 2
    assert redundant_path_count("2n", 4) == 2
    assert redundant_path_count("block_redundant", 5) == 1
    assert set(TOPOLOGIES) == {"n", "n+1", "n+2", "2n", "block_redundant"}


def test_n_plus_one_usable_and_firm_capacity_by_hand():
    """4 x 1000 kW at 0.80: 800 usable each, 3200 installed, firm 2400."""
    r = critical_power_capacity_screen(
        design_it_load_kw=2000.0,
        topology="n+1",
        path_ratings_kw=FOUR,
        derating_factors=NEC,
    )
    assert r.combined_derating_factor == pytest.approx(0.80, **EXACT)
    assert r.usable_kw_per_path == pytest.approx((800.0, 800.0, 800.0, 800.0), **EXACT)
    assert r.installed_usable_kw == pytest.approx(3200.0, **EXACT)
    assert r.firm_capacity_kw == pytest.approx(2400.0, **EXACT)
    assert r.utilisation == pytest.approx(2000.0 / 2400.0, **EXACT)
    assert r.worst_single_failure_shortfall_kw == pytest.approx(0.0, **EXACT)
    assert r.concurrently_maintainable is True
    assert r.single_points_of_failure == ()
    assert r.adequate is True


def test_n_plus_one_shortfall_when_the_load_exceeds_firm_capacity():
    """3 x 1000 kW at 0.80: firm 1600 kW against a 2000 kW load, 400 kW short."""
    r = critical_power_capacity_screen(
        design_it_load_kw=2000.0,
        topology="n+1",
        path_ratings_kw=(1000.0, 1000.0, 1000.0),
        derating_factors=NEC,
    )
    assert r.installed_usable_kw == pytest.approx(2400.0, **EXACT)
    assert r.firm_capacity_kw == pytest.approx(1600.0, **EXACT)
    assert r.utilisation == pytest.approx(1.25, **EXACT)
    assert r.worst_single_failure_shortfall_kw == pytest.approx(400.0, **EXACT)
    assert r.concurrently_maintainable is False
    assert r.adequate is False
    assert [p.name for p in r.failure_cases if p.shortfall_kw > 0]


def test_two_n_firm_capacity_is_one_side():
    """2N, two 2500 kW paths at 0.90: 2250 usable each, firm 2250."""
    r = critical_power_capacity_screen(
        design_it_load_kw=2000.0,
        topology="2n",
        path_ratings_kw=(2500.0, 2500.0),
        derating_factors={"continuous_load": 0.80, "temperature": 1.125},
    )
    assert r.combined_derating_factor == pytest.approx(0.90, **EXACT)
    assert r.installed_usable_kw == pytest.approx(4500.0, **EXACT)
    assert r.firm_capacity_kw == pytest.approx(2250.0, **EXACT)
    assert r.utilisation == pytest.approx(2000.0 / 2250.0, **EXACT)
    assert r.worst_single_failure_shortfall_kw == pytest.approx(0.0, **EXACT)
    assert r.fault_tolerant is True


def test_block_redundant_reserves_one_block():
    """Block redundant, 5 x 800 kW at 0.80: 640 usable each, firm 2560."""
    r = critical_power_capacity_screen(
        design_it_load_kw=2400.0,
        topology="block_redundant",
        path_ratings_kw=(800.0,) * 5,
        derating_factors=NEC,
    )
    assert r.usable_kw_per_path[0] == pytest.approx(640.0, **EXACT)
    assert r.installed_usable_kw == pytest.approx(3200.0, **EXACT)
    assert r.firm_capacity_kw == pytest.approx(2560.0, **EXACT)
    assert r.utilisation == pytest.approx(2400.0 / 2560.0, **EXACT)
    assert r.fault_tolerant is False


def test_unequal_paths_lose_the_largest_in_the_worst_case():
    """Firm capacity removes the largest path, not an average one."""
    r = critical_power_capacity_screen(
        design_it_load_kw=1500.0,
        topology="n+1",
        path_ratings_kw=(1500.0, 1000.0, 1000.0),
        derating_factors={"continuous_load": 1.0},
    )
    assert r.installed_usable_kw == pytest.approx(3500.0, **EXACT)
    assert r.firm_capacity_kw == pytest.approx(2000.0, **EXACT)
    assert r.governing_failure.name == "path_0"
    assert r.governing_failure.remaining_capacity_kw == pytest.approx(2000.0, **EXACT)


def test_n_topology_has_no_redundancy_and_every_path_is_a_single_point():
    r = critical_power_capacity_screen(
        design_it_load_kw=1600.0,
        topology="n",
        path_ratings_kw=(1000.0, 1000.0),
        derating_factors=NEC,
    )
    assert r.firm_capacity_kw == pytest.approx(1600.0, **EXACT)
    assert r.worst_single_failure_shortfall_kw == pytest.approx(800.0, **EXACT)
    assert r.single_points_of_failure == ("path_0", "path_1")
    assert r.concurrently_maintainable is False
    assert r.fault_tolerant is False


def test_maintenance_mode_removes_one_path_before_the_failure_case():
    """Maintenance plus a failure is two paths down: 4 x 800 leaves 1600 kW."""
    r = critical_power_capacity_screen(
        design_it_load_kw=2000.0,
        topology="n+1",
        path_ratings_kw=FOUR,
        derating_factors=NEC,
        maintenance_mode=True,
    )
    assert r.available_capacity_kw == pytest.approx(2400.0, **EXACT)
    assert r.worst_single_failure_shortfall_kw == pytest.approx(400.0, **EXACT)
    assert r.maintenance_mode is True
    assert any("maintenance" in note for note in r.notes)


def test_derating_factors_are_reported_individually_and_combined():
    r = critical_power_capacity_screen(
        design_it_load_kw=100.0,
        topology="n+1",
        path_ratings_kw=(1000.0, 1000.0),
        derating_factors={"continuous_load": 0.80, "altitude": 0.95},
    )
    assert r.derating_factors["continuous_load"] == 0.80
    assert r.combined_derating_factor == pytest.approx(0.76, **EXACT)
    assert r.usable_kw_per_path[0] == pytest.approx(760.0, **EXACT)


def test_edition_basis_assumptions_and_empty_review_block():
    r = critical_power_capacity_screen(
        design_it_load_kw=100.0,
        topology="n+1",
        path_ratings_kw=(1000.0, 1000.0),
        derating_factors=NEC,
    )
    assert r.review_block == ()
    assert r.edition_basis
    assert any("Uptime" in note for note in r.notes)
    assert any("NEC" in note or "continuous" in note for note in r.notes)


def test_capacity_outage_table_two_units_by_hand():
    """Two 50 MW units at FOR 0.02: 0.9604, 0.0392, 0.0004 (Billinton form)."""
    table = capacity_outage_table((50.0, 50.0), (0.02, 0.02))
    probabilities = {row.capacity_available: row.probability for row in table}
    assert probabilities[100.0] == pytest.approx(0.98 * 0.98, **EXACT)
    assert probabilities[50.0] == pytest.approx(2 * 0.02 * 0.98, **EXACT)
    assert probabilities[0.0] == pytest.approx(0.02 * 0.02, **EXACT)
    assert sum(row.probability for row in table) == pytest.approx(1.0, **EXACT)
    assert [row.capacity_available for row in table] == [100.0, 50.0, 0.0]


def test_loss_of_load_probability_and_availability_by_hand():
    """Load 60 MW is unserved in every state but both-units-up: LOLP 0.0396."""
    r = power_path_availability(
        unit_ratings=(50.0, 50.0), forced_outage_rates=(0.02, 0.02), load_kw=60.0
    )
    assert r.loss_of_load_probability == pytest.approx(0.0392 + 0.0004, **EXACT)
    assert r.availability == pytest.approx(1 - 0.0396, **EXACT)
    assert r.expected_available_capacity == pytest.approx(
        100 * 0.9604 + 50 * 0.0392 + 0.0 * 0.0004, **EXACT
    )
    assert r.cumulative_probability_at_load == pytest.approx(0.9604, **EXACT)


def test_three_unequal_units_enumerate_every_state():
    r = power_path_availability(
        unit_ratings=(100.0, 50.0, 25.0),
        forced_outage_rates=(0.01, 0.02, 0.05),
        load_kw=120.0,
    )
    assert sum(row.probability for row in r.table) == pytest.approx(1.0, **EXACT)
    # Served only when the 100 unit is up with at least one of the others.
    served = (
        0.99 * 0.98 * 0.95 + 0.99 * 0.98 * 0.05 + 0.99 * 0.02 * 0.95
    )
    assert r.availability == pytest.approx(served, **EXACT)


def test_n_plus_k_contingency_capacity_is_reported():
    r = power_path_availability(
        unit_ratings=(100.0, 100.0, 100.0),
        forced_outage_rates=(0.01, 0.01, 0.01),
        load_kw=150.0,
        n_plus_k=1,
    )
    assert r.n_plus_k == 1
    assert r.contingency_capacity_kw == pytest.approx(200.0, **EXACT)
    assert r.contingency_margin_kw == pytest.approx(50.0, **EXACT)
    assert r.meets_contingency is True


def test_availability_refuses_bad_inputs():
    with pytest.raises(ValueError, match="forced_outage_rates"):
        power_path_availability(
            unit_ratings=(100.0, 100.0), forced_outage_rates=(0.01,), load_kw=50.0
        )
    with pytest.raises(ValueError, match="forced_outage_rate"):
        power_path_availability(
            unit_ratings=(100.0,), forced_outage_rates=(1.5,), load_kw=50.0
        )
    with pytest.raises(ValueError, match="unit_ratings"):
        power_path_availability(unit_ratings=(), forced_outage_rates=(), load_kw=50.0)
    with pytest.raises(ValueError, match="unit_ratings"):
        power_path_availability(
            unit_ratings=(100.0,) * 21, forced_outage_rates=(0.01,) * 21, load_kw=50.0
        )


def test_screen_refuses_bad_inputs():
    with pytest.raises(ValueError, match="topology"):
        critical_power_capacity_screen(
            design_it_load_kw=100.0,
            topology="tier_iv",
            path_ratings_kw=(1000.0,),
            derating_factors=NEC,
        )
    with pytest.raises(ValueError, match="path_ratings_kw"):
        critical_power_capacity_screen(
            design_it_load_kw=100.0,
            topology="n+1",
            path_ratings_kw=(),
            derating_factors=NEC,
        )
    with pytest.raises(ValueError, match="2n"):
        critical_power_capacity_screen(
            design_it_load_kw=100.0,
            topology="2n",
            path_ratings_kw=(1000.0, 1000.0, 1000.0),
            derating_factors=NEC,
        )
    with pytest.raises(ValueError, match="derating"):
        critical_power_capacity_screen(
            design_it_load_kw=100.0,
            topology="n+1",
            path_ratings_kw=(1000.0, 1000.0),
            derating_factors={"continuous_load": 0.0},
        )
    with pytest.raises(ValueError, match="derating"):
        critical_power_capacity_screen(
            design_it_load_kw=100.0,
            topology="n+1",
            path_ratings_kw=(1000.0, 1000.0),
            derating_factors={},
        )
    for bad in (math.nan, -1.0, math.inf):
        with pytest.raises(ValueError):
            critical_power_capacity_screen(
                design_it_load_kw=bad,
                topology="n+1",
                path_ratings_kw=(1000.0, 1000.0),
                derating_factors=NEC,
            )


def test_more_redundant_paths_than_paths_is_refused():
    with pytest.raises(ValueError, match="n\\+2"):
        critical_power_capacity_screen(
            design_it_load_kw=100.0,
            topology="n+2",
            path_ratings_kw=(1000.0, 1000.0),
            derating_factors=NEC,
        )
