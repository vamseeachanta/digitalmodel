"""Synthetic arithmetic for the intervention layer of #894."""

from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.field_development import stranded_barrels as sb
from digitalmodel.field_development.hp_modu_supply import run_scenario


def test_fleet_shortfalls_use_the_binding_class_each_year():
    one = {"value": 1, "source": "synthetic"}
    fleet = run_scenario({
        "years": [2033, 2034, 2035], "days_per_year": 10, "rig_days_per_well": 10,
        "utilization": one, "intervention_share": one,
        "fleet_rigs": {10000: {"value": [2, 2, 2], "source": "synthetic"},
                       20000: {"value": [1, 1, 1], "source": "synthetic"}},
        "demand_rig_days": {10000: [10, 40, 20], 20000: [15, 10, 20]},
    })
    # Shortfalls at 20k and 10k are [5, 0, 10] and [0, 20, 10] rig-days.
    # The annual maxima give [0.5, 2, 1] missed interventions at 10 days each.
    r = sb.intervention_deferral(
        [c.wells_deferred for c in fleet.values()],
        [400_000, 200_000, 100_000], [600_000, 300_000, 200_000], 50, 80,
    )
    # Low = 200k + 400k + 100k bbl. High = 300k + 600k + 200k bbl.
    assert (r.deferred_low_mmbbl, r.deferred_high_mmbbl) == pytest.approx((0.7, 1.1))
    assert (r.value_low_busd, r.value_high_busd) == pytest.approx((0.035, 0.088))


def test_zero_edges_and_numpy_integers():
    r = sb.intervention_deferral(np.array([[0, 2]], dtype=np.int32),
                                 [1, 0], [1, np.int32(500_000)], 0, np.int32(50))
    assert r == sb.InterventionDeferral(0, 1, 0, 0.05)


def test_decimal_roundoff_at_equal_bounds():
    edge = 0.1 + 0.2
    r = sb.intervention_deferral([[1]], [edge], [0.3], edge, 0.3)
    assert r.deferred_low_mmbbl == r.deferred_high_mmbbl == pytest.approx(3e-7)
    assert r.value_low_busd == r.value_high_busd == pytest.approx(9e-11, rel=1e-12, abs=0)


@pytest.mark.parametrize("bad", [
    True, np.bool_(False), np.ma.masked, np.ma.array(1, mask=True), float("nan"), float("inf"), None,
    timedelta(days=1), datetime(2035, 1, 1), np.timedelta64(1, "D"),
    np.datetime64("2035"), 1 + 0j, "bad", "1", -1,
])
def test_invalid_entry_in_each_input(bad):
    for i in range(5):
        args = [[[1]], [0], [2], 0, 2]
        args[i] = [[bad]] if i == 0 else [bad] if i < 3 else bad
        with pytest.raises((TypeError, ValueError)):
            sb.intervention_deferral(*args)


@pytest.mark.parametrize("args", [
    ([[0]], [1.000000002], [1], 1, 1), ([[0]], [1], [1], 1.000000002, 1),
    ([], [1], [1], 1, 1), ([[]], [], [], 1, 1), ([1], [1], [1], 1, 1),
    ([[1], [1, 2]], [1], [1], 1, 1), ([[1, np.nan], [2, np.nan]], [1, 1], [1, 1], 1, 1),
    ([[1]], [[1]], [1], 1, 1), ([[1]], [1], [1, 2], 1, 1),
    ([[1, 0]], [1, 2], [1, 1], 1, 1), ([[1]], [1], [1], 2, 1),
    ([[1e308]], [0], [1e308], 0, 1), ([[1]], [0], [1e308], 0, 1e308),
])
def test_invalid_shape_order_missing_column_or_overflow(args):
    with pytest.raises(ValueError):
        sb.intervention_deferral(*args)
