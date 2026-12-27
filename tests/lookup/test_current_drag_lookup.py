"""Steady current drag as lookup tables (P14 module 18).

Small grids run in well under a second. The hand-calculated cells are worked in
docs/lookup/current_drag/README.md. The Deckhand cells are outputs of the MCP
tool ``current_drag`` recorded in data/current_drag_deckhand_cells.json.
"""

from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.current_loads.codes import dnv_cd_steady
from digitalmodel.current_loads.loads import NU_SEAWATER, drag_per_metre, reynolds_number
from digitalmodel.lookup import check, lookup
from digitalmodel.lookup import current_drag as cdl

DATA = Path(__file__).parent / "data" / "current_drag_deckhand_cells.json"
SUMMARY = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "current_drag" / "summary.json"

SMALL = {
    "drag": {"k_over_D": [0.0, 1e-4, 1e-3, 1e-2, 0.1], "V": [0.0, 0.5, 1.19, 2.0, 10.0],
             "D": [0.001, 0.5, 1.0, 50.0], "rho": [900.0, 1025.0]},
    "regime": {"V": [0.01, 1.0, 10.0], "D": [0.001, 1.0, 50.0], "nu": [5e-7, NU_SEAWATER, 5e-6]},
}


def _small(name):
    return cdl.build_table(name, SMALL[name], refine=False)


def _row(table, point):
    return table[table.index[tuple(float(point[a]) for a in table.inputs)]]


@pytest.mark.parametrize("name", cdl.TABLES)
def test_small_tables_keep_every_invariant(name):
    report = check(_small(name), cdl.invariants(name))
    assert report.ok, [(v.invariant, v.cells, v.detail) for v in report.violations[:5]]
    assert all(n > 0 for n in report.checked.values()), report.checked


def test_invariants_catch_a_broken_cell():
    """Each scaling invariant fails when one cell is wrong (the checks can fail)."""
    t = _small("drag")
    row = _row(t, {"k_over_D": 1e-3, "V": 2.0, "D": 1.0, "rho": 1025.0})
    row["f_over_V2"] *= 1.001
    row["f_over_D"] *= 1.001
    row["f_over_rho"] *= 1.001
    row["Cd"] = 0.6
    counts = check(t, cdl.invariants("drag")).counts()
    for name in ("drag / V^2 constant in V", "drag / D constant in D",
                 "drag / rho constant in rho", "Cd non-decreasing in k/D", "0.65 <= Cd <= 1.05"):
        assert counts[name] > 0, name


def test_invariants_catch_a_changed_drag_with_stale_ratios():
    """A wrong drag fails even when the cached ratio columns are left as they were."""
    t = _small("drag")
    row = _row(t, {"k_over_D": 1e-3, "V": 2.0, "D": 1.0, "rho": 1025.0})
    assert row["f_N_per_m"] == pytest.approx(1742.5, rel=1e-12)  # 0.5 * 1025 * 0.85 * 1 * 4
    row["f_N_per_m"] *= 1.001  # 1744.2425 N/m; drag / V^2 is now 436.060625, cached 435.625
    report = check(t, cdl.invariants("drag"))
    assert not report.ok
    assert report.counts()["ratio columns = drag / V^2, D, rho"] == 1


def test_invariants_catch_a_nan_ratio_in_a_moving_cell():
    t = _small("drag")
    _row(t, {"k_over_D": 1e-3, "V": 2.0, "D": 1.0, "rho": 1025.0})["f_over_D"] = math.nan
    assert check(t, cdl.invariants("drag")).counts()["ratio columns = drag / V^2, D, rho"] == 1


FIRST_V = {"k_over_D": [1e-3], "V": [0.0, 0.01, 0.02], "D": [1.0], "rho": [1025.0]}


@pytest.mark.parametrize("v", [0.005, np.float32(0.005), 0.0001, 0.0099])
def test_first_speed_interval_uses_v_squared(v):
    """0 < V < first node: drag = 0.5 rho Cd D V^2, not a straight line from zero."""
    t = cdl.build_table("drag", FIRST_V, refine=False)
    r = cdl.lookup_drag(t, k_over_D=1e-3, V=v, D=1.0, rho=1025.0)
    direct = cdl.drag_cell(1e-3, float(v), 1.0, 1025.0)
    for c in ("Cd", "f_N_per_m", "Re", "f_over_V2", "f_over_D", "f_over_rho"):
        assert r.values[c] == pytest.approx(direct[c], rel=1e-12, abs=0), c
    assert "f_over_V2" not in r.nonfinite_mix  # the zero-speed corner was replaced
    assert r.trusted


def test_first_speed_interval_midpoint_numbers():
    t = cdl.build_table("drag", FIRST_V, refine=False)
    r = cdl.lookup_drag(t, k_over_D=1e-3, V=0.005, D=1.0, rho=1025.0)
    # 0.5 * 1025 * 0.85 * 1 = 435.625; times 0.005^2 = 0.010890625 N/m
    # (a straight line from zero gave 0.02178125, twice this).
    assert r.values["f_N_per_m"] == pytest.approx(0.010890625, rel=1e-12, abs=0)
    assert r.values["f_over_V2"] == pytest.approx(435.625, rel=1e-12, abs=0)
    assert r.values["f_over_rho"] == pytest.approx(0.010890625 / 1025.0, rel=1e-12, abs=0)
    only = cdl.lookup_drag(t, ["f_N_per_m"], k_over_D=1e-3, V=0.005, D=1.0, rho=1025.0)
    assert list(only.values) == ["f_N_per_m"]
    assert only.values["f_N_per_m"] == r.values["f_N_per_m"]
    # The end nodes are unchanged: V = 0 gives no drag, V = 0.01 is the node row.
    zero = cdl.lookup_drag(t, k_over_D=1e-3, V=0.0, D=1.0, rho=1025.0)
    assert zero.values["f_N_per_m"] == 0.0 and math.isnan(zero.values["f_over_V2"])
    node = cdl.lookup_drag(t, k_over_D=1e-3, V=np.int32(0) + 0.01, D=np.int32(1), rho=1025)
    assert node.values["f_N_per_m"] == _row(t, {"k_over_D": 1e-3, "V": 0.01, "D": 1.0,
                                                "rho": 1025.0})["f_N_per_m"]


def test_first_speed_interval_keeps_a_straddled_boundary():
    """Interpolating from the V1 corners still reports a cell that crosses Re = 1e6."""
    t = cdl.build_table("drag", {"k_over_D": [1e-3], "V": [0.0, 1.0], "D": [1.0, 2.0],
                                 "rho": [1025.0]}, refine=False)
    r = cdl.lookup_drag(t, k_over_D=1e-3, V=0.5, D=1.5, rho=1025.0)
    assert r.flag_boundary == ["post_critical"] and not r.trusted
    assert "post_critical" not in r.flags


def test_regime_module_flag_is_a_flag():
    """Crossing the module cutoff alone (Re 1e6 at 1.19e-6) makes a lookup untrusted."""
    t = cdl.build_table("regime", {"V": [1.0, 1.25], "D": [1.0], "nu": [1.8e-6]}, refine=False)
    assert t.flags == ["post_critical", "module_post_critical"]
    assert "module_post_critical" not in t.outputs
    # Module Re 1.0 / 1.19e-6 = 840,336 and 1.25 / 1.19e-6 = 1,050,420: the module flag
    # flips. At nu 1.8e-6, Re = 555,556 and 694,444: the cell flag does not.
    assert [r["module_post_critical"] for r in t] == [False, True]
    assert [r["post_critical"] for r in t] == [False, False]
    r = lookup(t, {"V": 1.1895, "D": 1.0, "nu": 1.8e-6})
    assert r.flag_boundary == ["module_post_critical"] and not r.trusted
    assert r.flags == {"post_critical": False}
    assert "module_post_critical" not in r.values
    node = lookup(t, {"V": 1.0, "D": 1.0, "nu": 1.8e-6})
    assert node.trusted and node.flags == {"post_critical": False, "module_post_critical": False}
    assert check(t, cdl.invariants("regime")).ok


def test_regime_lookup_at_the_review_point():
    p = {"V": 1.1895, "D": 1.0, "nu": 1.8e-6}
    r = lookup(cdl.build_table("regime"), p)
    assert cdl.regime_cell(**p)["module_post_critical"] is False  # 999,580 < 1e6
    assert "module_post_critical" not in r.values
    # The cell straddles the module cutoff at V = 1.19 (D = 1), so it is not trusted.
    assert r.flag_boundary == ["module_post_critical"] and not r.trusted


# Hand calculations (README, section "Hand checks").
HAND = [
    ({"k_over_D": 0.0, "V": 1.0, "D": 1.0, "rho": 1025.0}, 0.65, 333.125, False),
    ({"k_over_D": 1e-3, "V": 1.5, "D": 1.2, "rho": 1025.0}, 0.85, 1176.1875, True),
    ({"k_over_D": 0.05, "V": 2.0, "D": 0.5, "rho": 1100.0}, 1.05, 1155.0, False),
    ({"k_over_D": 5e-3, "V": 1.0, "D": 10.0, "rho": 1025.0}, 0.9897940, 5072.694, True),
    ({"k_over_D": 2e-4, "V": 0.5, "D": 0.3, "rho": 900.0}, 0.7102060, 23.96945, False),
    ({"k_over_D": 0.01, "V": 0.0, "D": 2.0, "rho": 1025.0}, 1.05, 0.0, False),
]


@pytest.mark.parametrize("point,cd,f,post", HAND)
def test_hand_calculations(point, cd, f, post):
    table = cdl.build_table("drag", {a: [v] for a, v in point.items()}, refine=False)
    assert len(table) == 1
    r = table[0]
    assert r["Cd"] == pytest.approx(cd, rel=1e-6, abs=0)
    if f:
        assert r["f_N_per_m"] == pytest.approx(f, rel=1e-6, abs=0)
    else:
        assert r["f_N_per_m"] == 0.0
    assert r["post_critical"] is post
    # Every hand cell is a node of the published table.
    assert all(v in cdl.AXES[a] for a, v in point.items())


def test_hand_cell_details():
    r = cdl.drag_cell(1e-3, 1.5, 1.2, 1025.0)
    assert r["Re"] == pytest.approx(1.5 * 1.2 / 1.19e-6, rel=1e-12, abs=0)
    # C_DS meets the smooth and rough values at the ends of the log relation.
    assert dnv_cd_steady(1e-4) == pytest.approx(0.65, rel=1e-15, abs=0)
    assert dnv_cd_steady(1e-2) == pytest.approx(1.05, rel=1e-15, abs=0)
    # Re = 1e6 exactly is not post-critical (the clause says Re > 1e6).
    edge = cdl.regime_cell(1.0, 1.0, 1e-6)
    assert edge["Re"] == pytest.approx(1e6, rel=1e-12, abs=0)
    assert edge["post_critical"] is (edge["Re"] > 1e6)
    assert cdl.regime_cell(1.0, 1.0, 0.9e-6)["post_critical"] is True


def test_deckhand_tool_matches_the_table():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    assert len(doc["cells"]) == 15
    for c in doc["cells"]:
        p = c["inputs"]
        assert all(v in cdl.AXES[a] for a, v in p.items()), p
        assert c["tool_args"]["roughness_ratio"] == p["k_over_D"]
        row = cdl.drag_cell(**p)
        assert row["f_N_per_m"] == pytest.approx(c["drag_n_per_m"], rel=1e-12, abs=1e-12)
        assert row["Cd"] == pytest.approx(c["drag_coefficient"], rel=1e-12, abs=0)
        assert row["Re"] == pytest.approx(c["reynolds_number"], rel=1e-12, abs=0)
        assert c["water_density_kg_m3"] == p["rho"]
        # The tool warns exactly where the table is not post-critical.
        assert c["reynolds_warning"] is (not row["post_critical"])


def test_refinement_adds_k_over_d_nodes_where_cd_bends():
    t = cdl.build_table("drag", {"k_over_D": [0.0, 1e-5, 1e-4, 1e-2, 0.1], "V": [1.0],
                                 "D": [1.0], "rho": [1025.0]}, max_cells=200)
    ks = t.axes["k_over_D"]
    # No nodes where Cd is flat; the log relation between 1e-4 and 1e-2 gets them.
    assert [k for k in ks if k < 1e-4] == [0.0, 1e-5]
    assert [k for k in ks if k > 1e-2] == [0.1]
    assert sum(1 for k in ks if 1e-4 < k < 1e-2) >= 20
    assert t.flags == ["post_critical"] and "post_critical" not in t.outputs


def test_regime_table_refines_on_the_flag():
    t = cdl.build_table("regime", {"V": [0.01, 10.0], "D": [1.0], "nu": [NU_SEAWATER]})
    vs = t.axes["V"]
    assert len(vs) > 2
    lo = max(v for v in vs if v * 1.0 / NU_SEAWATER <= 1e6)
    hi = min(v for v in vs if v * 1.0 / NU_SEAWATER > 1e6)
    # Six passes of geometric midpoints narrow the 0.01-10 m/s bracket to a ratio
    # of 1000 ** (1 / 64), about 1.11.
    assert lo <= 1.19 < hi and hi / lo < 1.12
    assert t.meta["refine_passes"] == 6


@pytest.mark.parametrize("bad", [math.nan, math.inf, -1.0])
@pytest.mark.parametrize("axis", ["k_over_D", "V", "D", "rho"])
def test_drag_cell_refuses_a_bad_input(axis, bad):
    # A NaN or infinite speed passes drag_per_metre (#6366), but the cell also
    # calls reynolds_number, which refuses it, so no cell holds such a value.
    args = {"k_over_D": 1e-3, "V": 1.0, "D": 1.0, "rho": 1025.0}
    args[axis] = bad
    with pytest.raises(ValueError):
        cdl.drag_cell(**args)


def test_zero_inputs():
    with pytest.raises(ValueError):
        cdl.drag_cell(1e-3, 1.0, 0.0, 1025.0)
    with pytest.raises(ValueError):
        cdl.drag_cell(1e-3, 1.0, 1.0, 0.0)
    r = cdl.drag_cell(0.0, 0.0, 1.0, 1025.0)
    assert r["f_N_per_m"] == 0.0 and r["Re"] == 0.0 and not r["post_critical"]
    assert math.isnan(r["f_over_V2"])
    with pytest.raises(ValueError):
        cdl.regime_cell(0.0, 1.0, NU_SEAWATER)  # log10(0)


def _refused_or(func, args, allowed):
    """True when ``func(*args)`` raises ValueError or returns a value ``allowed`` accepts."""
    try:
        return allowed(func(*args))
    except ValueError:
        return True


@pytest.mark.parametrize("speed", [math.nan, math.inf])
def test_non_finite_speed_is_refused_or_known_6366(speed):
    # Known cause #6366: drag_per_metre returns NaN or inf. Either way no finite
    # drag comes back, and the test stays green once the module refuses it.
    assert _refused_or(drag_per_metre, (speed, 1.0, 1.0), lambda f: not math.isfinite(f))
    assert _refused_or(drag_per_metre, (1e200, 1e200, 1.0), lambda f: not math.isfinite(f))
    with pytest.raises(ValueError):
        reynolds_number(speed, 1.0)


@pytest.mark.parametrize("flag", [True, False, np.bool_(True)])
def test_boolean_input_is_refused_or_known_6367(flag):
    # Known cause #6367: a boolean is read as 1 or 0. Any other result is a new fault.
    one = float(flag)
    assert _refused_or(dnv_cd_steady, (flag,), lambda c: c == dnv_cd_steady(one))
    assert _refused_or(reynolds_number, (flag, 1.0), lambda r: r == one / NU_SEAWATER)
    if flag:
        assert _refused_or(drag_per_metre, (1.0, flag, 1.0), lambda f: f == 512.5)


def test_numpy_scalars_give_the_float_result():
    a = cdl.drag_cell(np.float64(1e-3), np.int64(2), np.int32(1), np.int64(1025))
    assert a == cdl.drag_cell(1e-3, 2.0, 1.0, 1025.0)
    b = cdl.regime_cell(np.float32(0.5), np.int64(2), np.float64(1e-6))
    assert b == cdl.regime_cell(float(np.float32(0.5)), 2.0, 1e-6)


def test_lookup_drag_refuses_non_finite_and_missing():
    t = _small("drag")
    for bad in (math.nan, math.inf, -math.inf):
        with pytest.raises(ValueError, match="must be finite"):
            cdl.lookup_drag(t, k_over_D=1e-3, V=bad, D=1.0, rho=1025.0)
    with pytest.raises(KeyError):
        cdl.lookup_drag(t, k_over_D=1e-3, V=1.0, D=1.0)
    node = cdl.lookup_drag(t, k_over_D=np.float64(1e-3), V=np.int64(2), D=np.int32(1),
                           rho=np.int64(1025))
    assert node.trusted
    assert node.values["f_N_per_m"] == _row(t, {"k_over_D": 1e-3, "V": 2.0, "D": 1.0,
                                                "rho": 1025.0})["f_N_per_m"]
    # A cell that straddles Re = 1e6 is reported, not trusted.
    across = cdl.lookup_drag(t, k_over_D=1e-3, V=1.5, D=1.0, rho=1025.0)
    assert across.flag_boundary == ["post_critical"] and not across.trusted
    out = cdl.lookup_drag(t, k_over_D=1e-3, V=20.0, D=1.0, rho=1025.0)
    assert out.outside_grid == ["V"] and not out.trusted


def test_build_table_refuses_an_unknown_name():
    with pytest.raises(ValueError, match="name must be one of"):
        cdl.build_table("square")
    with pytest.raises(ValueError, match="name must be one of"):
        cdl.invariants("square")


def test_summary_matches_a_rebuild():
    doc = json.loads(SUMMARY.read_text(encoding="utf-8"))
    tables = cdl.build_all()
    assert doc["cells_refined_total"] == sum(len(t) for t in tables.values())
    total = 0
    for name, t in tables.items():
        assert doc["tables"][name]["refined"]["cells"] == len(t)
        assert doc["tables"][name]["refined"]["axes"] == {k: len(v) for k, v in t.axes.items()}
        total += len(check(t, cdl.invariants(name)).violations)
    assert doc["violations_total"] == total == 0
    r = cdl.lookup_drag(tables["drag"], ["f_N_per_m"], k_over_D=2.3e-3, V=1.7, D=0.83,
                        rho=1010.0)
    assert r.values["f_N_per_m"] == pytest.approx(
        cdl.drag_cell(2.3e-3, 1.7, 0.83, 1010.0)["f_N_per_m"], rel=2e-3)
