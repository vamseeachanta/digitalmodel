"""Tests for the host x water-depth workability map (#895)."""

from __future__ import annotations

import datetime

import numpy as np
import pytest

from digitalmodel.field_development.concept_selection import HostType, _depth_score
from digitalmodel.field_development.depth_workability import depth_workability_map


def _status(rows, host, depth):
    (row,) = [r for r in rows if r.host_type is host and r.water_depth_m == depth]
    return row.status


def test_statuses_follow_the_existing_tlp_bands():
    # TLP hard band 300-1800 m, optimal band 500-1600 m (concept_selection).
    rows = depth_workability_map([200.0, 300.0, 1000.0, 1700.0, 1800.0, 1801.0], hosts=["TLP"])
    assert [r.status for r in rows] == [
        "outside", "marginal", "optimal", "marginal", "marginal", "outside",
    ]
    assert rows[2].hard_band_m == (300.0, 1800.0)
    assert rows[2].optimal_band_m == (500.0, 1600.0)


def test_status_agrees_with_the_concept_selection_depth_score():
    depths = np.arange(0.0, 3600.0, 50.0)
    rows = depth_workability_map(depths)
    assert len(rows) == len(depths) * len(HostType)
    for r in rows:
        score = _depth_score(r.host_type, r.water_depth_m)
        expected = "outside" if score == 0.0 else "optimal" if score == 100.0 else "marginal"
        assert r.status == expected, (r.host_type, r.water_depth_m)


def test_feet_column_is_metres_over_0_3048():
    (row,) = depth_workability_map([3048.0], hosts=[HostType.SPAR])
    assert row.water_depth_ft == pytest.approx(10000.0)


def test_numpy_integer_depths_and_default_host_order():
    rows = depth_workability_map(np.array([1500], dtype=np.int32))
    assert [r.host_type for r in rows] == list(HostType)
    assert all(isinstance(r.water_depth_m, float) for r in rows)
    assert _status(rows, HostType.SPAR, 1500.0) == "optimal"


@pytest.mark.parametrize(
    "bad",
    [
        [float("nan")],
        [float("inf")],
        [-1.0],
        [True],
        np.array([True]),
        [1000.0, None],
        np.ma.masked_array([1000.0, 2000.0], mask=[False, True]),
        [1000.0 + 1j],
        np.array([1], dtype="timedelta64[s]"),
        [np.datetime64("2026-01-01")],
        ["1000"],
        [],
        [[1000.0], [2000.0]],
        1000.0,
        datetime.timedelta(seconds=1),
    ],
)
def test_bad_depths_are_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        depth_workability_map(bad)


@pytest.mark.parametrize("bad", [["Barge"], [True], [1], [None], "TLP", [], ["TLP", "TLP"]])
def test_bad_hosts_are_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        depth_workability_map([1000.0], hosts=bad)


# --- uncovered_depths: the depth gap no listed host covers -------------------

from digitalmodel.field_development.depth_workability import uncovered_depths  # noqa: E402

_DRY_TREE = [HostType.TLP, HostType.SPAR, HostType.DRY_TREE_UNIT]


def test_dry_tree_hosts_leave_no_optimal_band_beyond_2500_m():
    # Optimal bands: TLP 500-1600, Spar 1500-2500, dry-tree unit 1100-2400 m.
    depths = [400.0, 500.0, 2500.0, 2501.0, 2600.0, 3000.0, 3048.0]
    assert uncovered_depths(depths, hosts=_DRY_TREE) == [400.0, 2501.0, 2600.0, 3000.0, 3048.0]


def test_inside_level_uses_the_hard_bands():
    # Hard bands: TLP 300-1800, Spar 1200-3000, dry-tree unit 900-2600 m.
    depths = [299.0, 300.0, 3000.0, 3001.0, 3048.0]
    assert uncovered_depths(depths, hosts=_DRY_TREE, need="inside") == [299.0, 3001.0, 3048.0]


def test_uncovered_agrees_with_the_map_for_every_host():
    depths = np.arange(0.0, 3600.0, 25.0)
    rows = depth_workability_map(depths)
    expected = [
        d for d in depths.tolist()
        if not any(r.status == "optimal" for r in rows if r.water_depth_m == d)
    ]
    assert uncovered_depths(depths) == expected


def test_uncovered_keeps_input_order_and_takes_int32():
    got = uncovered_depths(np.array([3100, 200, 1000], dtype=np.int32), hosts=["TLP"])
    assert got == [3100.0, 200.0]
    assert all(type(d) is float for d in got)


@pytest.mark.parametrize("bad", ["Optimal", "marginal", "", None, True, 1])
def test_uncovered_refuses_an_unknown_level(bad):
    with pytest.raises((TypeError, ValueError)):
        uncovered_depths([1000.0], need=bad)


@pytest.mark.parametrize(
    "bad",
    [[float("nan")], [-1.0], [True], [1000.0, None], [1000.0 + 1j], ["1000"], [], 1000.0,
     np.ma.masked_array([1000.0, 2000.0], mask=[False, True])],
)
def test_uncovered_refuses_bad_depths(bad):
    with pytest.raises((TypeError, ValueError)):
        uncovered_depths(bad)


@pytest.mark.parametrize("bad", [["Barge"], [True], "TLP", [], ["TLP", "TLP"]])
def test_uncovered_refuses_bad_hosts(bad):
    with pytest.raises((TypeError, ValueError)):
        uncovered_depths([1000.0], hosts=bad)
