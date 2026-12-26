"""Tests for the host x depth cost and schedule envelope (#895)."""

from __future__ import annotations

import datetime

import numpy as np
import pytest

from digitalmodel.field_development.capex_estimator import estimate_capex
from digitalmodel.field_development.concept_selection import HostType
from digitalmodel.field_development.depth_workability import depth_cost_schedule_envelope


def test_tlp_numbers_worked_by_hand():
    # 100,000 bopd is the capex reference capacity (factor 1). At 1,000 m the
    # depth factor is 1, so CAPEX is the TLP reference (2, 4, 6) USD bn. At
    # 1,800 m (TLP hard edge, marginal) it is 1 + 300 * 0.00015 = 1.045.
    # Schedule = 260 * 1.00 + 10 wells * 9 = 350 weeks at any depth.
    rows = depth_cost_schedule_envelope([1000.0, 1800.0], 100_000, 10, hosts=["TLP"])
    assert [r.status for r in rows] == ["optimal", "marginal"]
    assert rows[0].capex_usd_bn == (2.0, 4.0, 6.0)
    assert rows[1].capex_usd_bn == pytest.approx((2.09, 4.18, 6.27))
    assert rows[0].schedule_weeks == 350.0 and rows[1].schedule_weeks == 350.0


def test_spar_schedule_uses_its_multiplier():
    # 260 * 1.05 + 10 * 9 = 363 weeks.
    (row,) = depth_cost_schedule_envelope([2000.0], 100_000, 10, hosts=["Spar"])
    assert row.schedule_weeks == 363.0


def test_outside_rows_carry_no_cost_or_schedule():
    rows = depth_cost_schedule_envelope([0.0, 1801.0], 100_000, 10, hosts=["TLP"])
    assert [r.status for r in rows] == ["outside", "outside"]
    assert all(r.capex_usd_bn is None and r.schedule_weeks is None for r in rows)


def test_capex_matches_estimate_capex_for_every_host():
    depths = [150.0, 1000.0, 1500.0, 2400.0, 2999.0]
    rows = depth_cost_schedule_envelope(depths, 80_000, 6, tieback_distance_km=15.0)
    assert len(rows) == len(depths) * len(HostType)
    for r in rows:
        if r.status == "outside":
            continue
        est = estimate_capex(r.host_type, 80_000, r.water_depth_m, 15.0)
        assert r.capex_usd_bn == (est.low_usd_bn, est.base_usd_bn, est.high_usd_bn)


def test_edge_built_from_decimal_steps_counts_as_on_it():
    depth = 0.0
    for _ in range(18000):  # 0.1 m steps; ends just off the TLP hard edge 1,800 m
        depth += 0.1
    assert depth != 1800.0
    (row,) = depth_cost_schedule_envelope([depth], 100_000, 10, hosts=["TLP"])
    assert row.status == "marginal" and row.capex_usd_bn is not None


def test_numpy_integer_inputs_are_accepted():
    rows = depth_cost_schedule_envelope(
        np.array([1000, 1800], dtype=np.int32), np.int32(100_000), np.int64(10), hosts=["TLP"]
    )
    assert rows[0].capex_usd_bn == (2.0, 4.0, 6.0) and rows[1].schedule_weeks == 350.0


def test_first_last_and_single_depth_rows():
    rows = depth_cost_schedule_envelope([500.0, 1000.0, 1600.0], 100_000, 1, hosts=["TLP"])
    assert [r.water_depth_m for r in rows] == [500.0, 1000.0, 1600.0]
    assert rows[0].status == rows[-1].status == "optimal"
    (one,) = depth_cost_schedule_envelope([1600.0], 100_000, 1, hosts=["TLP"])
    assert one.schedule_weeks == 269.0  # 260 + 1 * 9


def test_tieback_needs_a_distance():
    with pytest.raises(ValueError, match="tieback_distance_km"):
        depth_cost_schedule_envelope([500.0], 100_000, 4, hosts=["Subsea_Tieback"])
    (row,) = depth_cost_schedule_envelope(
        [500.0], 100_000, 4, hosts=["Subsea_Tieback"], tieback_distance_km=5.0
    )
    assert row.capex_usd_bn == (0.1, 0.35, 0.5)  # near-tieback band, factor 1


BAD_SCALARS = [
    True, np.bool_(True), float("nan"), float("inf"), None, 0, -1.0, 1 + 2j,
    "100000", datetime.timedelta(days=1), datetime.datetime(2026, 1, 1),
    np.ma.masked,
]


@pytest.mark.parametrize("bad", BAD_SCALARS)
def test_bad_capacity_is_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        depth_cost_schedule_envelope([1000.0], bad, 10, hosts=["TLP"])


@pytest.mark.parametrize("bad", BAD_SCALARS + [2.5, np.float64(3.0)])
def test_bad_well_count_is_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        depth_cost_schedule_envelope([1000.0], 100_000, bad, hosts=["TLP"])


@pytest.mark.parametrize(
    "bad", [True, np.bool_(False), float("nan"), -0.1, 1j, "5", datetime.timedelta(1), np.ma.masked]
)
def test_bad_tieback_distance_is_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        depth_cost_schedule_envelope([1000.0], 100_000, 10, hosts=["TLP"], tieback_distance_km=bad)


@pytest.mark.parametrize(
    "bad",
    [[float("nan")], [True], [None], [1j], ["1000"], [], 1000.0,
     np.ma.masked_array([1000.0, 1200.0], mask=[False, True])],
)
def test_bad_depths_are_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        depth_cost_schedule_envelope(bad, 100_000, 10, hosts=["TLP"])

