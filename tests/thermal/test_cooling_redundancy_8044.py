"""Cooling redundancy and availability screen (issue #8044).

Published values: Rausand, System Reliability Theory, Chapter 4 slides
(NTNU RAMS Group, version 0.1): slide 12, k-out-of-n binomial survivor function;
slide 29, MTTF of a 2oo3 structure of identical components = 5 / (6 lambda).
The 0.972 value is the hand evaluation of slide 12 at p = 0.9, n = 3, k = 2:
3 p^2 - 2 p^3 = 2.43 - 1.458 = 0.972.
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
    assert sub["availability"] == pytest.approx(1 - (1 - 0.9**3) ** 2)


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
    r = cooling_redundancy_screen(7500.0, [_chillers("N+1", mtbf=None, mttr=None)])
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
