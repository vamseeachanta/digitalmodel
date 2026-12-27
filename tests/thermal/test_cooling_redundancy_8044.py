"""Cooling redundancy and availability screen (issue #8044).

Published values: Rausand, System Reliability Theory, Chapter 4 slides
(NTNU RAMS Group, version 0.1): slide 12, k-out-of-n binomial survivor function;
slide 29, MTTF of a 2oo3 structure of identical components = 5 / (6 lambda).
The 0.972 value is the hand evaluation of slide 12 at p = 0.9, n = 3, k = 2:
3 p^2 - 2 p^3 = 2.43 - 1.458 = 0.972.

RePyability v0.21, repairable systems guide, "Blocks of identical units"
(lines 1298-1325) and "Junctions" (lines 421-443, rate convention 31-35).
https://github.com/derrynknife/RePyability/blob/v0.21/docs/guide/repairable.md

Hours, 500 kW per unit and 1000 kW demand are assumed, as are
independent repairs and perfect junctions. Header reliability is not established
and is excluded. Site failure rates are not established.
Compare within half a unit of the last printed digit and separately with the
exact fractions calculated by hand using US Army TM 5-698-1 (19 Jan 2007), para 4-5a(3)-(4),
Eqs. 4-1 and 4-2, p. 4-8.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.thermal.cooling_redundancy import (
    HOURS_PER_YEAR,
    cooling_redundancy_screen,
    koon_availability,
    koon_failure_frequency,
    koon_mttf,
    unit_availability,
    units_for_configuration,
)


def test_koon_binomial_hand_value():
    assert koon_availability(3, 2, 0.9) == pytest.approx(0.972, abs=1e-12)


def test_koon_series_and_parallel_limits():
    assert koon_availability(4, 4, 0.95) == pytest.approx(0.95**4)
    assert koon_availability(2, 1, 0.95) == pytest.approx(1 - 0.05**2)


def test_2oo3_mttf_published_rausand_slide_29():
    lam = 1e-3
    assert koon_mttf(3, 2, lam) == pytest.approx(5 / (6 * lam), rel=1e-12)


def test_unit_availability():
    assert unit_availability(9000.0, 1000.0) == pytest.approx(0.9)


def test_1oo1_failure_frequency_is_one_per_cycle():
    mtbf, mttr = 9000.0, 1000.0
    assert koon_failure_frequency(1, 1, mtbf, mttr) == pytest.approx(1 / (mtbf + mttr))


def test_units_for_configurations():
    assert units_for_configuration(10_000, 2_500, "N") == (4, 4, 1)
    assert units_for_configuration(10_000, 2_500, "N+1") == (5, 4, 1)
    assert units_for_configuration(10_000, 2_500, "N+2") == (6, 4, 1)
    assert units_for_configuration(10_000, 2_500, "2N") == (8, 4, 2)
    assert units_for_configuration(10_001, 2_500, "N") == (5, 5, 1)


def _chillers(config, mtbf=9000.0, mttr=1000.0):
    return {"name": "chillers", "unit_capacity_kw": 2500.0, "configuration": config,
            "mtbf_h": mtbf, "mttr_h": mttr}


def test_screen_n_plus_1_availability_downtime_and_maintainability():
    r = cooling_redundancy_screen(7500.0, [_chillers("N+1")], header="looped")
    sub = r["subsystems"][0]
    assert sub["units_installed"] == 4 and sub["units_required"] == 3
    a = 0.9
    expected = sum(math.comb(4, i) * a**i * (1 - a) ** (4 - i) for i in range(3, 5))
    assert sub["availability"] == pytest.approx(expected)
    assert r["availability"] == pytest.approx(expected)
    assert r["downtime_h_per_yr"] == pytest.approx((1 - expected) * HOURS_PER_YEAR)
    assert sub["concurrently_maintainable"] is True
    assert r["single_points_of_failure"] == []


def test_screen_2n_is_two_independent_trains():
    r = cooling_redundancy_screen(7500.0, [_chillers("2N")], header="looped")
    sub = r["subsystems"][0]
    assert sub["units_installed"] == 6
    assert sub["spare_capacity_kw"] == 6 * 2500 - 7500
    assert sub["availability"] == pytest.approx(1 - (1 - 0.9**3) ** 2)


def test_shared_outages_can_raise_availability_when_both_units_are_required():
    r = cooling_redundancy_screen(5000, [_chillers("N")])
    # With identical outages the two units are both up 90% of the time.
    assert r["availability"] == pytest.approx(0.81)
    assert any("direction of error depends on the failure model" in w for w in r["warnings"])


def test_screen_n_and_single_header_flag_single_points():
    r = cooling_redundancy_screen(7500.0, [_chillers("N")], header="single")
    assert r["subsystems"][0]["concurrently_maintainable"] is False
    spof = r["single_points_of_failure"]
    assert any("chillers" in s for s in spof)
    assert any("header" in s for s in spof)
    assert r["concurrently_maintainable"] is False


def test_comparison_table_shows_what_each_step_buys():
    r = cooling_redundancy_screen(7500.0, [_chillers("N+1")], header="looped")
    rows = r["subsystems"][0]["comparison"]
    assert [row["configuration"] for row in rows] == ["N", "N+1", "N+2", "2N"]
    assert [row["units_installed"] for row in rows] == [3, 4, 5, 6]
    assert rows[0]["installed_capacity_kw"] == pytest.approx(7500.0)
    assert rows[1]["downtime_h_per_yr"] < rows[0]["downtime_h_per_yr"]


def test_missing_reliability_data_is_not_established():
    stage = {"name": "chillers", "unit_capacity_kw": 2500.0, "configuration": "N+1"}
    r = cooling_redundancy_screen(7500.0, [stage])
    sub = r["subsystems"][0]
    assert sub["units_installed"] == 4
    assert sub["availability"] is None
    assert r["availability"] is None
    assert any("not established" in w for w in r["warnings"])


def test_distributed_redundancy_explicit_k_of_n():
    sub_in = _chillers({"n": 5, "k": 3})
    r = cooling_redundancy_screen(7500.0, [sub_in], header="looped")
    sub = r["subsystems"][0]
    assert sub["units_installed"] == 5
    assert sub["availability"] == pytest.approx(koon_availability(5, 3, 0.9))


def test_series_of_subsystems_multiplies():
    pumps = {"name": "pumps", "unit_capacity_kw": 7500.0, "configuration": "N+1",
             "mtbf_h": 19000.0, "mttr_h": 1000.0}
    r = cooling_redundancy_screen(7500.0, [_chillers("N+1"), pumps], header="looped")
    a = [s["availability"] for s in r["subsystems"]]
    assert r["availability"] == pytest.approx(a[0] * a[1])


def test_invalid_inputs_raise():
    with pytest.raises(ValueError):
        cooling_redundancy_screen(0.0, [_chillers("N")])
    with pytest.raises(ValueError):
        cooling_redundancy_screen(100.0, [_chillers("N+7x")])
    with pytest.raises(ValueError):
        koon_availability(3, 4, 0.9)


def _stage(mtbf=100, mttr=10):
    return dict(unit_capacity_kw=500, configuration={"n": 3, "k": 2},
                mtbf_h=mtbf, mttr_h=mttr)


def test_repairable_filters():
    # Rates 0.01 and 0.1 give mean up/down times of 100 and 10 h.
    # Failure needs two or three down: Q = (3*10 + 1) / 11^3.
    result = cooling_redundancy_screen(1000, [_stage()], header="ring")
    row = result["subsystems"][0]
    assert row["unit_availability"] == pytest.approx(10 / 11, abs=1e-15)
    assert row["availability"] == pytest.approx(0.9767, abs=5e-5)
    assert result["availability"] == pytest.approx(1300 / 1331, abs=1e-15)
    assert result["downtime_h_per_yr"] == pytest.approx(8760 * 31 / 1331, abs=1e-11)
    assert row["installed_capacity_kw"] == 1500
    assert row["concurrently_maintainable"] is True
    assert result["header_availability"] is None
    assert any("RePyability v0.21" in ref for ref in result["references"])


def test_two_repairable_votes_in_series():
    # Failure/repair rates (0.1, 1) and (0.02, 0.5) give p = 10/11 and 25/26.
    # Second vote: (25^3 + 3*25^2)/26^3 = 4375/4394.
    result = cooling_redundancy_screen(1000, [_stage(10, 1), _stage(50, 2)])
    assert result["subsystems"][1]["availability"] == pytest.approx(4375 / 4394, abs=1e-15)
    assert result["availability"] == pytest.approx(0.9725, abs=5e-5)
    assert result["availability"] == pytest.approx(218750 / 224939, abs=1e-15)
    assert result["downtime_h_per_yr"] == pytest.approx(8760 * 6189 / 224939, abs=1e-11)
    assert result["concurrently_maintainable"] is False  # single header


def test_derated_capacity_matches_two_of_three_at_full_load():
    # 2 * (700 kW * 70%) = 980 kW. TM 5-698-1 Eq. 4-2 at p = 10/11.
    capacity = 700 * 0.7
    assert units_for_configuration(980, capacity, "N+1") == (3, 2, 1)
    stage = dict(_stage(), unit_capacity_kw=capacity, configuration="N+1")
    result = cooling_redundancy_screen(980, [stage], header="ring")
    row = result["subsystems"][0]
    assert row["availability"] == pytest.approx(1300 / 1331, abs=1e-15)
    assert row["installed_capacity_kw"] == 1470
    assert row["spare_capacity_kw"] == 490
    assert row["comparison"][0]["spare_capacity_kw"] == 0
    assert result["concurrently_maintainable"] is True


@pytest.mark.parametrize("configuration", ["N+1", {"n": 3, "k": 2}])
def test_load_with_margin_matches_two_of_three_at_full_load(configuration):
    # 700 kW + 10% = 770 kW = 2 * 385 kW. TM 5-698-1 Eq. 4-2 at p = 10/11.
    load = 700 * 1.1
    assert units_for_configuration(load, 385, configuration) == (3, 2, 1)
    stage = dict(_stage(1000, 100), unit_capacity_kw=385, configuration=configuration)
    result = cooling_redundancy_screen(load, [stage], header="ring")
    row = result["subsystems"][0]
    assert result["it_load_kw"] == 770
    assert (row["units_required"], row["units_installed"]) == (2, 3)
    assert result["availability"] == pytest.approx(1300 / 1331, abs=1e-15)
    assert row["spare_capacity_kw"] == 385
    assert row["comparison"][0]["spare_capacity_kw"] == 0
    assert row["comparison"][3]["spare_capacity_kw"] == 4 * 385 - 770
    assert result["concurrently_maintainable"] is True


def test_load_and_derating_allow_one_step_of_roundoff_each():
    capacity = 700 * 0.7
    assert units_for_configuration(math.nextafter(980, math.inf), capacity, "N") == (2, 2, 1)
    assert units_for_configuration(980 + 2 * math.ulp(980), capacity, "N") == (3, 3, 1)
    assert units_for_configuration(980, math.nextafter(capacity, 0), "N") == (3, 3, 1)


def test_load_beyond_roundoff_cannot_lose_a_unit():
    load = 1000 + 2 * math.ulp(1000)
    with pytest.raises(ValueError, match="cannot carry"):
        cooling_redundancy_screen(load, [_stage()], header="ring")
    stage = dict(_stage(), configuration={"n": 3})
    result = cooling_redundancy_screen(load, [stage], header="ring")
    assert result["subsystems"][0]["units_required"] == 3
    assert result["concurrently_maintainable"] is False
    assert result["single_points_of_failure"]


def test_positive_load_always_needs_a_unit():
    assert units_for_configuration(1e-12, 500, "N") == (1, 1, 1)


@pytest.mark.parametrize("bad", [None, True, False, "1", math.nan, math.inf, 0, -1])
def test_invalid_screen_numbers(bad):
    for key in ("unit_capacity_kw", "mtbf_h", "mttr_h"):
        with pytest.raises((TypeError, ValueError)):
            cooling_redundancy_screen(1000, [dict(_stage(), **{key: bad})])
    with pytest.raises((TypeError, ValueError)):
        cooling_redundancy_screen(bad, [_stage()])
    with pytest.raises((TypeError, ValueError)):
        cooling_redundancy_screen(1000, [_stage()], "ring", bad, 1)


@pytest.mark.parametrize("bad", [None, True, "1", math.nan, math.inf, 0, -1, 1.5, 10**20])
def test_invalid_unit_counts(bad):
    for n, k in ((bad, 1), (3, bad)):
        with pytest.raises((TypeError, ValueError)):
            units_for_configuration(500, 500, {"n": n, "k": k})


@pytest.mark.parametrize("bad", [None, True, False, "1", math.nan, math.inf, -0.1, 1.1])
def test_invalid_unit_probability(bad):
    with pytest.raises((TypeError, ValueError)):
        koon_availability(3, 2, bad)


def test_unrepresentable_results_refused():
    with pytest.raises(ValueError):
        cooling_redundancy_screen(1e308, [dict(_stage(), unit_capacity_kw=1e308)])
    with pytest.raises(ValueError):
        koon_failure_frequency(1, 1, 1e-320, 1e-320)
    with pytest.raises(ValueError):
        unit_availability(1e300, 1e-300)


def test_rare_outages_do_not_round_to_zero_downtime():
    # Assumed MTBF 999999 h, MTTR 1 h. At least 3 down in 2-of-4:
    # Q = 4 * 0.999999 * 10^-18 + 10^-24.
    stage = dict(_stage(999999, 1), configuration="N+2")
    result = cooling_redundancy_screen(1000, [stage])
    assert result["downtime_h_per_yr"] == pytest.approx(8760 * 3.999997e-18, rel=1e-12, abs=0)
    assert any("rounds to one" in warning for warning in result["warnings"])


def test_explicit_null_times_are_not_omitted_fields():
    with pytest.raises((ValueError, TypeError)):
        cooling_redundancy_screen(1000, [_stage(None, None)])


def test_two_trains_and_ring_downtime():
    # At p=10/11 each train needs both units. Either train suffices.
    # Q_trains = (21/121)^2 and Q_header = (1/11)^2.
    stage = dict(_stage(), configuration="2N")
    result = cooling_redundancy_screen(1000, [stage], "ring", 100, 10)
    assert result["header_availability"] == pytest.approx(120 / 121, abs=1e-15)
    expected = (14641 - 441) / 14641 * 120 / 121
    assert result["availability"] == pytest.approx(expected, abs=1e-15)
    assert result["downtime_h_per_yr"] == pytest.approx(8760 * (1 - expected), abs=1e-11)


@pytest.mark.parametrize("stages", ["stage", [None], [True], [123], {"name": "pumps"}])
def test_subsystems_must_be_a_sequence_of_mappings(stages):
    with pytest.raises(ValueError, match="subsystem"):
        cooling_redundancy_screen(1000, stages)


def test_large_finite_equal_mean_times():
    # The mean cycle overflows binary64, but the probability is exactly 1/2.
    assert unit_availability(1e308, 1e308) == 0.5


def test_capacity_and_comparison_count_limit():
    assert units_for_configuration(0.07, 0.01, "N") == (7, 7, 1)
    assert units_for_configuration(1022, 1, "N+2") == (1024, 1022, 1)
    with pytest.raises(ValueError, match="1024"):
        units_for_configuration(1023, 1, "N+2")
