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


# --- depth_workability_table: the article's host x depth table ---------------

from digitalmodel.field_development.depth_workability import (  # noqa: E402
    depth_workability_table,
)


def test_table_rows_are_hosts_and_columns_are_depths():
    # 1,524 m = 5,000 ft exactly; 3,048 m = 10,000 ft exactly.
    got = depth_workability_table([1524.0, 3048.0], hosts=_DRY_TREE)
    assert got.splitlines() == [
        "| Host | 1,524 m (5,000 ft) | 3,048 m (10,000 ft) |",
        "|---|---|---|",
        "| TLP | optimal | outside |",
        "| Spar | optimal | outside |",
        "| Dry_Tree_Unit | optimal | outside |",
    ]


def test_table_cells_match_the_map_on_every_band_edge():
    # TLP hard 300-1800, optimal 500-1600 m: each edge counts as inside.
    depths = [299.0, 300.0, 500.0, 1600.0, 1800.0, 1801.0]
    lines = depth_workability_table(depths, hosts=["TLP"]).splitlines()
    assert lines[2] == "| TLP | outside | marginal | optimal | optimal | marginal | outside |"


def _steps(n, step=0.1):
    total = 0.0
    for _ in range(n):  # the way a caller builds a depth from 0.1 m steps
        total += step
    return total


def test_edges_built_from_0_1_m_steps_count_as_on_the_edge():
    # Loop sums: 299.9999999999997, 500.0000000000452, 1599.99999999964,
    # 1799.9999999994584 -- each within rel 1e-9 of a TLP band edge.
    depths = [_steps(3000), _steps(5000), _steps(16000), _steps(18000)]
    assert depths[0] < 300.0 and depths[1] > 500.0
    rows = depth_workability_map(depths, hosts=["TLP"])
    assert [r.status for r in rows] == ["marginal", "optimal", "optimal", "marginal"]
    assert uncovered_depths(depths, hosts=["TLP"], need="inside") == []
    lines = depth_workability_table(depths, hosts=["TLP"]).splitlines()
    assert lines[0] == "| Host | 300 m (984 ft) | 500 m (1,640 ft) | 1,600 m (5,249 ft) | 1,800 m (5,906 ft) |"
    assert lines[2] == "| TLP | marginal | optimal | optimal | marginal |"


def test_just_past_an_edge_beyond_rel_1e_9_is_still_outside():
    rows = depth_workability_map([300.0 * (1 - 1e-8), 1800.0 * (1 + 1e-8)], hosts=["TLP"])
    assert [r.status for r in rows] == ["outside", "outside"]


def test_table_takes_int32_and_keeps_first_and_last_column():
    got = depth_workability_table(np.array([0, 300, 1801], dtype=np.int32), hosts=["TLP"])
    assert got.splitlines()[0] == "| Host | 0 m (0 ft) | 300 m (984 ft) | 1,801 m (5,909 ft) |"
    assert got.splitlines()[2] == "| TLP | outside | marginal | outside |"


def test_table_default_lists_every_host_once():
    lines = depth_workability_table([1000.0]).splitlines()
    assert [ln.split(" | ")[0][2:] for ln in lines[2:]] == [h.value for h in HostType]


@pytest.mark.parametrize(
    "bad",
    [[float("nan")], [float("inf")], [-1.0], [True], [np.bool_(True)], [1000.0, None],
     [1000.0 + 1j], ["1000"], [], 1000.0, [datetime.timedelta(1)],
     np.ma.masked_array([1000.0, 2000.0], mask=[False, True])],
)
def test_table_refuses_bad_depths(bad):
    with pytest.raises((TypeError, ValueError)):
        depth_workability_table(bad)


@pytest.mark.parametrize("bad", [["Barge"], [True], "TLP", [], ["TLP", "TLP"], [None]])
def test_table_refuses_bad_hosts(bad):
    with pytest.raises((TypeError, ValueError)):
        depth_workability_table([1000.0], hosts=bad)


# --- depth_workability_figure: the article figure ---------------------------

from digitalmodel.field_development.depth_workability import (  # noqa: E402
    depth_workability_figure,
)


def _spans(ax, gid):
    out = []
    for p in ax.patches:
        if p.get_gid() == gid:
            x0 = p.get_x() if hasattr(p, "get_x") else min(p.get_xy()[:, 0])
            w = p.get_width() if hasattr(p, "get_width") else np.ptp(p.get_xy()[:, 0])
            out.append((x0, x0 + w))
    return sorted(out)


def test_figure_bars_are_the_concept_selection_bands():
    import matplotlib.pyplot as plt

    fig = depth_workability_figure(hosts=_DRY_TREE)
    try:
        (ax,) = fig.axes[:1]
        assert _spans(ax, "TLP:hard") == [(300.0, 1800.0)]
        assert _spans(ax, "TLP:optimal") == [(500.0, 1600.0)]
        assert _spans(ax, "Spar:hard") == [(1200.0, 3000.0)]
        assert _spans(ax, "Spar:optimal") == [(1500.0, 2500.0)]
        assert [t.get_text() for t in ax.get_yticklabels()] == [h.value for h in _DRY_TREE]
        assert ax.get_xlim() == pytest.approx((0.0, 3300.0))  # 1.1 x deepest hard edge
    finally:
        plt.close(fig)


def test_figure_shades_the_depths_no_listed_host_has_optimal():
    import matplotlib.pyplot as plt

    # Dry-tree optimal bands 500-1600, 1500-2500, 1100-2400 m: gaps 0-500 and 2500-end.
    fig = depth_workability_figure(hosts=_DRY_TREE, max_depth_m=4000.0)
    try:
        gaps = _spans(fig.axes[0], "gap")
        assert gaps == [pytest.approx((0.0, 500.0)), pytest.approx((2500.0, 4000.0))]
        # Every gap midpoint is uncovered, every point between gaps is covered.
        for lo, hi in gaps:
            assert uncovered_depths([(lo + hi) / 2], hosts=_DRY_TREE) != []
        assert uncovered_depths([500.0, 1550.0, 2500.0], hosts=_DRY_TREE) == []
    finally:
        plt.close(fig)


def test_figure_limit_on_a_band_edge_shades_only_below_it_int32(tmp_path):
    import matplotlib.pyplot as plt

    out = tmp_path / "map.png"
    # Subsea tieback optimal band 100-2000 m; limit exactly on the band edge.
    fig = depth_workability_figure(hosts=["Subsea_Tieback"], max_depth_m=np.int32(2000),
                                   output_path=out)
    try:
        assert _spans(fig.axes[0], "gap") == [pytest.approx((0.0, 100.0))]
        assert out.stat().st_size > 0
    finally:
        plt.close(fig)


@pytest.mark.parametrize(
    "bad",
    [0.0, -1.0, float("nan"), float("inf"), True, np.bool_(True), "3000",
     3000 + 1j, datetime.timedelta(1), np.datetime64("2026-01-01"), [3000.0]],
)
def test_figure_refuses_a_bad_max_depth(bad):
    with pytest.raises((TypeError, ValueError)):
        depth_workability_figure(max_depth_m=bad)


@pytest.mark.parametrize("bad", [["Barge"], [True], "TLP", [], ["TLP", "TLP"], [None]])
def test_figure_refuses_bad_hosts(bad):
    with pytest.raises((TypeError, ValueError)):
        depth_workability_figure(hosts=bad)


def test_figure_limit_built_from_0_1_m_steps_near_the_last_band_edge_adds_no_sliver():
    import matplotlib.pyplot as plt

    top = 2500.0 * (1 + 1e-12)  # a rounding step past the Spar optimal edge
    assert top > 2500.0
    fig = depth_workability_figure(hosts=_DRY_TREE, max_depth_m=top)
    try:
        assert _spans(fig.axes[0], "gap") == [pytest.approx((0.0, 500.0))]
    finally:
        plt.close(fig)
    step = 0.0
    for _ in range(25000):
        step += 0.1  # 2499.99999999882 m, just short of the edge
    fig = depth_workability_figure(hosts=_DRY_TREE, max_depth_m=step)
    try:
        assert _spans(fig.axes[0], "gap") == [pytest.approx((0.0, 500.0))]
    finally:
        plt.close(fig)


def test_figure_limit_past_the_edge_beyond_rel_1e_9_is_shaded():
    import matplotlib.pyplot as plt

    fig = depth_workability_figure(hosts=_DRY_TREE, max_depth_m=2500.01)
    try:
        gaps = _spans(fig.axes[0], "gap")
        assert gaps[-1] == pytest.approx((2500.0, 2500.01))
    finally:
        plt.close(fig)


def test_figure_limit_inside_the_first_gap_shades_up_to_the_limit():
    import matplotlib.pyplot as plt

    fig = depth_workability_figure(hosts=_DRY_TREE, max_depth_m=400.0)
    try:
        assert _spans(fig.axes[0], "gap") == [pytest.approx((0.0, 400.0))]
        assert fig.axes[0].get_xlim() == pytest.approx((0.0, 400.0))
    finally:
        plt.close(fig)
