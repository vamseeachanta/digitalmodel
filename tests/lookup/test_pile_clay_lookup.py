"""Pile axial capacity in clay (API RP 2GEO alpha method) as lookup tables (P14 module 6).

Small grids run in well under a second. The hand-calculated cells are worked in
docs/lookup/pile_clay/README.md. The Deckhand cells are outputs of the MCP tool
``pile_axial_capacity_clay`` recorded in data/pile_clay_deckhand_cells.json.
"""

from __future__ import annotations

import copy
import importlib.util
import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.geotechnical.pile_capacity import alpha_method_capacity
from digitalmodel.lookup import check
from digitalmodel.lookup import pile_clay as pc

DATA = Path(__file__).parent / "data" / "pile_clay_deckhand_cells.json"
SUMMARY = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "pile_clay" / "summary.json"
BUILD = Path(__file__).resolve().parents[2] / "scripts" / "lookup" / "build_pile_clay_table.py"

SMALL = {
    "D": [0.3, 1.0, 3.0],
    "L": [10.0, 40.0, 100.0],
    "Su": [10.0, 25.0, 40.0, 150.0, 200.0],
    "sigma_v": [10.0, 40.0, 100.0, 500.0],
    "t_D": [0.005, 0.01, 0.08],
    "su0": [0.0, 10.0],
    "k": [0.5, 2.0],
    "gamma": [4.0, 8.0],
}


@pytest.fixture(scope="module")
def small():
    return {n: pc.build_table(n, {a: v for a, v in SMALL.items() if a in pc._grid(n)},
                              refine=False)
            for n in pc.TABLES}


def _row(table, point):
    return table[table.index[tuple(float(point[a]) for a in table.inputs)]]


@pytest.mark.parametrize("name", pc.TABLES)
def test_small_grid_keeps_every_invariant(small, name):
    report = check(small[name], pc.invariants(name))
    assert report.ok, [(v.invariant, v.cells, v.detail) for v in report.violations[:5]]
    assert all(n > 0 for n in report.checked.values()), report.checked


def test_cross_table_tip_bounds(small):
    out = pc.cross_table_checks(small)
    assert out["pairs"] == 3 * 3 * 5 * 4 * 3
    assert out["below_lower_bound"] == [] and out["above_plugged"] == []


# Hand calculations (README, section "Hand checks"), rounded to 6 figures.
HAND = [
    ("uniform_plugged", {"D": 1.0, "L": 40.0, "Su": 40.0, "sigma_v": 100.0}, 4256.58),
    ("uniform_plugged", {"D": 0.3, "L": 10.0, "Su": 10.0, "sigma_v": 500.0}, 100.6095),
    ("uniform_plugged", {"D": 2.0, "L": 60.0, "Su": 150.0, "sigma_v": 75.0}, 28016.9),
    ("uniform_open_lower_bound", {"D": 3.0, "L": 10.0, "Su": 10.0, "sigma_v": 10.0}, 942.478),
    ("uniform_wall", {"D": 3.0, "L": 10.0, "Su": 10.0, "sigma_v": 10.0, "t_D": 0.01}, 958.245),
    ("profile_plugged", {"D": 1.0, "L": 10.0, "su0": 10.0, "k": 2.0, "gamma": 8.0}, 644.940),
]


@pytest.mark.parametrize("name,point,hand", HAND)
def test_hand_calculations(name, point, hand):
    table = pc.build_table(name, {a: [v] for a, v in point.items()}, refine=False)
    assert len(table) == 1
    assert table[0]["Q_total_kn"] == pytest.approx(hand, rel=2e-6, abs=0)


def test_hand_cell_details():
    lb = pc.uniform_cell(3.0, 10.0, 10.0, 10.0, tip="open_lower_bound")
    assert lb["tip_is_shaft"] and lb["Q_tip_kn"] == pytest.approx(lb["Q_shaft_kn"], rel=1e-15)
    wall = pc.uniform_cell(3.0, 10.0, 10.0, 10.0, tip="wall", t_D=0.01)
    assert wall["unplugged"] and wall["Q_tip_kn"] == pytest.approx(487.007, rel=2e-6, abs=0)
    capped = pc.uniform_cell(0.3, 10.0, 10.0, 500.0)
    assert capped["alpha_capped"] and capped["alpha"] == 1.0 and capped["f_kpa"] == 10.0
    prof = pc.profile_cell(1.0, 10.0, 10.0, 2.0, 8.0)
    assert prof["layers"] == 10 and prof["Su_tip_layer"] == 29.0
    assert prof["Q_shaft_kn"] == pytest.approx(439.951, rel=2e-6, abs=0)


def test_deckhand_tool_matches_the_table():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    assert len(doc["cells"]) == 12
    for c in doc["cells"]:
        name, point = c["table"], c["inputs"]
        table = pc.build_table(name, {a: [v] for a, v in point.items()}, refine=False)
        row = table[0]
        for col, key in (("Q_total_kn", "total_capacity_kn"), ("Q_shaft_kn", "shaft_friction_kn"),
                         ("Q_tip_kn", "end_bearing_kn"), ("alpha", "alpha"),
                         ("f_kpa", "unit_shaft_friction_kpa")):
            assert row[col] == pytest.approx(c[key], rel=1e-12, abs=0), (name, point, col)
        # The tool's own arguments reach the module with the same result.
        direct = alpha_method_capacity(point["D"], point["L"], point["Su"], point["sigma_v"],
                                       **c["tool_args"])
        assert direct.total_capacity_kn == pytest.approx(c["total_capacity_kn"], rel=1e-12, abs=0)
        assert direct.tip_condition == c["tip_condition"]
        # The table's own tip basis, compared strictly (review round 2, point 4).
        assert row["tip_basis"] == c["tip_condition"], (name, point)


def test_deckhand_closed_call_is_an_equivalence_not_a_table_match():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    tools = [c["tool_args"].get("tip_condition") for c in doc["cells"]]
    assert "closed" not in tools
    (eq,) = doc["equivalences"]
    closed, plugged = eq["calls"]
    assert closed["tip_condition"].startswith("closed") and plugged["tip_condition"].startswith("plugged")
    for key in ("total_capacity_kn", "shaft_friction_kn", "end_bearing_kn", "alpha",
                "unit_shaft_friction_kpa"):
        assert closed[key] == plugged[key]
    cell = pc.uniform_cell(**eq["inputs"], tip="closed")
    assert cell["tip_basis"] == closed["tip_condition"]
    assert cell["Q_total_kn"] == pytest.approx(closed["total_capacity_kn"], rel=1e-12, abs=0)


def test_refinement_adds_nodes_at_the_alpha_regime_changes():
    t = pc.build_table("uniform_plugged", {"D": [1.0], "L": [40.0], "Su": [10.0, 200.0],
                                           "sigma_v": [100.0]}, max_cells=200)
    su = t.axes["Su"]
    assert len(su) > 2 and t.meta["refine_passes"] >= 1
    # Nodes now bracket psi = 0.25 (Su 25) and psi = 1 (Su 100) more tightly.
    lo25 = max(s for s in su if s <= 25.0)
    hi25 = min(s for s in su if s >= 25.0)
    assert hi25 / lo25 < 200.0 / 10.0


def test_profile_layers_partial_last_layer():
    layers = pc.profile_layers(10.5, 5.0, 1.0, 6.0)
    assert len(layers) == 11
    assert sum(t for t, _, _ in layers) == pytest.approx(10.5, rel=1e-15)
    assert layers[-1][0] == pytest.approx(0.5) and layers[-1][1] == pytest.approx(5.0 + 10.25)
    assert len(pc.profile_layers(10.0, 5.0, 1.0, 6.0)) == 10


@pytest.mark.parametrize("bad", [0.0, -1.0, math.nan, math.inf])
def test_profile_layers_refuse_bad_length(bad):
    with pytest.raises(ValueError):
        pc.profile_layers(bad, 5.0, 1.0, 6.0)


def test_numpy_scalars_give_the_float_result():
    a = pc.uniform_cell(np.int64(1), np.int64(40), np.int64(40), np.int64(100))
    b = pc.uniform_cell(1.0, 40.0, 40.0, 100.0)
    assert a["Q_total_kn"] == b["Q_total_kn"]
    c = pc.uniform_cell(np.float32(3), np.int32(10), np.int64(10), np.float64(10),
                        tip="wall", t_D=np.float64(0.01))
    assert c["Q_total_kn"] == pytest.approx(958.2454496053051, rel=1e-12, abs=0)
    p = pc.profile_cell(np.int64(1), np.int64(10), np.int64(10), np.int64(2), np.int64(8))
    assert p["Q_total_kn"] == pytest.approx(644.940, rel=2e-6, abs=0)


def test_tip_arguments_are_checked():
    with pytest.raises(ValueError, match="needs t_D"):
        pc.uniform_cell(1.0, 40.0, 40.0, 100.0, tip="wall")
    with pytest.raises(ValueError, match="only used"):
        pc.uniform_cell(1.0, 40.0, 40.0, 100.0, tip="plugged", t_D=0.02)
    with pytest.raises(ValueError, match="name must be one of"):
        pc.build_table("uniform_closed")


def test_lookup_capacity_refuses_non_finite_and_missing(small):
    t = small["uniform_plugged"]
    for bad in (math.nan, math.inf, -math.inf):
        with pytest.raises(ValueError, match="must be finite"):
            pc.lookup_capacity(t, D=bad, L=40.0, Su=40.0, sigma_v=100.0)
    with pytest.raises(KeyError):
        pc.lookup_capacity(t, D=1.0, L=40.0, Su=40.0)
    node = pc.lookup_capacity(t, D=np.int64(1), L=np.int64(40), Su=np.float32(40),
                              sigma_v=100)
    assert node.trusted and node.values["Q_total_kn"] == _row(
        t, {"D": 1.0, "L": 40.0, "Su": 40.0, "sigma_v": 100.0})["Q_total_kn"]
    out = pc.lookup_capacity(t, D=5.0, L=40.0, Su=40.0, sigma_v=100.0)
    assert out.outside_grid == ["D"] and not out.trusted


def test_zero_strength_is_not_a_table_input():
    # The module crashes at Su = 0 and sigma_v' = 0 (#5986); the axes stay above zero.
    assert min(pc.AXES["Su"]) > 0 and min(pc.AXES["sigma_v"]) > 0
    for name in pc.TABLES:
        for a, vals in pc._grid(name).items():
            assert all(math.isfinite(v) for v in vals)
            if a != "su0":
                assert min(vals) > 0, (name, a)


def test_summary_matches_a_rebuild():
    doc = json.loads(SUMMARY.read_text(encoding="utf-8"))
    # Each table with its default cap, as the README shows (the wall base grid is 20,160).
    tables = {name: pc.build_table(name) for name in pc.TABLES}
    assert doc["cells_refined_total"] == sum(len(t) for t in tables.values())
    r = pc.lookup_capacity(tables["uniform_wall"], ["Q_total_kn", "Q_tip_kn"], D=1.2, L=35,
                           Su=45, sigma_v=90, t_D=0.02)
    direct = pc.uniform_cell(1.2, 35, 45, 90, tip="wall", t_D=0.02)["Q_total_kn"]
    assert r.values["Q_total_kn"] == pytest.approx(direct, rel=0.02)
    total = 0
    for name, t in tables.items():
        assert doc["tables"][name]["refined"]["cells"] == len(t)
        assert doc["tables"][name]["refined"]["axes"] == {k: len(v) for k, v in t.axes.items()}
        assert doc["tables"][name]["flag_counts"] == {
            f: sum(1 for r in t if r.get(f)) for f in t.flags}
        total += len(check(t, pc.invariants(name)).violations)
    assert doc["violations_total"] == total == 0
    lb = tables["uniform_open_lower_bound"]
    assert sum(r["tip_is_shaft"] and r["Q_tip_kn"] != r["Q_shaft_kn"] for r in lb) == 0
    # Review round 2, point 6: the error statistics, all points and trusted only.
    spec = importlib.util.spec_from_file_location("build_pile_clay_table", BUILD)
    build = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(build)
    timing = build._timing("uniform_open_lower_bound", lb)
    saved = doc["tables"]["uniform_open_lower_bound"]["timing"]
    for key in ("rel_error_Q_median_all", "rel_error_Q_p99_all", "rel_error_Q_max_all",
                "trusted_points", "rel_error_Q_median_trusted", "rel_error_Q_p99_trusted",
                "rel_error_Q_max_trusted", "rel_error_Q_max_at_flag_boundary"):
        assert timing[key] == pytest.approx(saved[key], rel=1e-9), key


# Review round 2, point 1: the lower-bound flag follows the branch the module took.
def test_lower_bound_flag_is_the_module_branch():
    shaft = pc.uniform_cell(3.0, 10.0, 200.0, 250.0, tip="open_lower_bound")
    tip = pc.uniform_cell(3.0, 15.0, 200.0, 250.0, tip="open_lower_bound")
    assert shaft["tip_is_shaft"] and shaft["Q_tip_kn"] == shaft["Q_shaft_kn"]
    # At 15 m the plugged tip (12,723.45 kN) is below the shaft (15,805.83 kN).
    assert tip["Q_tip_kn"] == pytest.approx(12723.450247038661, rel=1e-15)
    assert tip["Q_shaft_kn"] == pytest.approx(15805.833145, rel=1e-9)
    assert not tip["tip_is_shaft"]
    assert tip["q_tip_plugged_kn"] == tip["Q_tip_kn"]


def test_lower_bound_flag_matches_the_tip_on_every_small_grid_cell(small):
    for r in small["uniform_open_lower_bound"]:
        assert r["tip_is_shaft"] == (r["Q_tip_kn"] == r["Q_shaft_kn"] < r["q_tip_plugged_kn"]), r


def test_lower_bound_change_of_branch_is_not_trusted_or_is_refined():
    t = pc.build_table("uniform_open_lower_bound",
                       {"D": [3.0], "L": [10.0, 15.0], "Su": [200.0], "sigma_v": [250.0]},
                       max_cells=50)
    r = pc.lookup_capacity(t, ["Q_total_kn"], D=3, L=12, Su=200, sigma_v=250)
    direct = pc.uniform_cell(3, 12, 200, 250, tip="open_lower_bound")["Q_total_kn"]
    assert direct == pytest.approx(25289.333032, rel=1e-9)
    err = abs(r.values["Q_total_kn"] - direct) / direct
    # Before the fix: trusted, no boundary, 24,056.38 kN (4.88 % low).
    assert len(t.axes["L"]) > 2
    assert (not r.trusted) or err < 0.01, (r.trusted, err)


# Review round 2, point 2: arguments that are not inputs, or that conflict.
def test_lookup_capacity_refuses_unexpected_and_conflicting_arguments(small):
    plug, wall = small["uniform_plugged"], small["uniform_wall"]
    p = dict(D=3, L=10, Su=10, sigma_v=10)
    with pytest.raises(TypeError, match="not an input"):
        pc.lookup_capacity(plug, ["Q_total_kn"], **p, tip="wall", t_D=0.01)
    with pytest.raises(TypeError, match="not an input"):
        pc.lookup_capacity(plug, ["Q_total_kn"], **p, t_D=0.01)
    with pytest.raises(ValueError, match="conflicts"):
        pc.lookup_capacity(plug, ["Q_total_kn"], **p, tip="wall")
    with pytest.raises(ValueError, match="conflicts"):
        pc.lookup_capacity(plug, ["Q_total_kn"], **p, tip="closed")
    with pytest.raises(TypeError, match="not an input"):
        pc.lookup_capacity(small["profile_plugged"], D=1, L=10, su0=10, k=2, gamma=8, Su=40)
    ok = pc.lookup_capacity(plug, ["Q_total_kn"], **p, tip="plugged")
    assert ok.trusted
    w = pc.lookup_capacity(wall, ["Q_total_kn"], **p, tip="wall", t_D=0.01)
    assert w.values["Q_total_kn"] == pytest.approx(958.245450, rel=1e-9)


# Review round 2, point 3: default outputs are numeric and finite; text is refused.
@pytest.mark.parametrize("name", pc.TABLES)
def test_default_outputs_are_numeric_and_finite(small, name):
    t = small[name]
    row = t[len(t) // 2]
    point = {a: row[a] for a in t.inputs}
    r = pc.lookup_capacity(t, **point)
    assert "tip_basis" not in r.values
    assert set(r.values) == set(pc.numeric_outputs(t)) and r.values
    for c, v in r.values.items():
        assert math.isfinite(v) and v == pytest.approx(row[c], rel=1e-12, abs=1e-12), c
    mid = {a: (t.axes[a][0] + t.axes[a][1]) / 2 if len(t.axes[a]) > 1 else t.axes[a][0]
           for a in t.inputs}
    assert all(math.isfinite(v) for v in pc.lookup_capacity(t, **mid).values.values())
    with pytest.raises(ValueError, match="cannot interpolate"):
        pc.lookup_capacity(t, ["tip_basis"], **point)
    with pytest.raises(ValueError, match="cannot interpolate"):
        pc.lookup_capacity(t, ["Q_total_kn", "no_such_column"], **point)


def test_lookup_capacity_input_types(small):
    t = small["uniform_plugged"]
    node = dict(D=1.0, L=40.0, Su=40.0, sigma_v=100.0)
    ref = pc.lookup_capacity(t, "Q_total_kn", **node).values["Q_total_kn"]
    typed = pc.lookup_capacity(t, ["Q_total_kn"], D=np.int32(1), L=np.int32(40),
                               Su=np.float32(40), sigma_v=np.int64(100))
    assert typed.values["Q_total_kn"] == ref
    for bad in ("1.0", True, np.bool_(True), None, [1.0]):
        with pytest.raises(TypeError, match="real number"):
            pc.lookup_capacity(t, ["Q_total_kn"], **{**node, "D": bad})
    with pytest.raises(ValueError, match="must be finite"):
        pc.lookup_capacity(t, ["Q_total_kn"], **{**node, "Su": np.float32("nan")})


# Review round 2, point 5: which limits the axes share with the module and the tool.
def test_axis_limits_against_the_module_and_the_tool():
    from digitalmodel.geotechnical import piles

    for axis, rng in (("D", piles._RANGE_PILE_DIAMETER_M), ("L", piles._RANGE_PILE_LENGTH_M),
                      ("Su", piles._RANGE_SU_KPA), ("sigma_v", piles._RANGE_SIGMA_V_KPA)):
        assert (pc.AXES[axis][0], pc.AXES[axis][-1]) == tuple(rng), axis
    walls = [td * d for td in pc.AXES["t_D"] for d in pc.AXES["D"]]
    assert min(walls) == pytest.approx(0.0015) and max(walls) == pytest.approx(0.24)
    assert 0.001 <= min(walls) and max(walls) <= 0.25  # the tool's wall limits


# Review round 2, point 7: H6 layer 1 (README, "Hand checks").
def test_h6_first_layer():
    from digitalmodel.geotechnical.piles import skin_friction_clay

    _t, su, sv = pc.profile_layers(10.0, 10.0, 2.0, 8.0)[0]
    sf = skin_friction_clay(su, sv)
    assert (su, sv) == (11.0, 4.0)
    assert sf.alpha == pytest.approx(0.388272678, rel=1e-9)
    assert sf.unit_friction_kpa == pytest.approx(4.270999455, rel=1e-9)
    total = sum(skin_friction_clay(s, v).unit_friction_kpa
                for _, s, v in pc.profile_layers(10.0, 10.0, 2.0, 8.0))
    assert total == pytest.approx(140.040777614, rel=1e-10)


# Round 3 of the second reader's review.

GEOMETRY = ("layers", "Su_tip_layer", "psi_tip_layer")
LAYER_OUTPUTS = ("alpha", "f_kpa", "layers", "Su_tip_layer", "psi_tip_layer",
                 "alpha_max_layer", "f_over_su_max_layer")

def test_repeating_an_output_leaves_its_value_unchanged(small):
    """``lookup`` adds one interpolation per name occurrence; the wrapper asks once."""
    t = small["uniform_plugged"]
    p = dict(D=1, L=40, Su=40, sigma_v=100)  # H1: 3,973.835306 + 282.743339 kN
    once = pc.lookup_capacity(t, ["Q_total_kn"], **p)
    for names in (["Q_total_kn"] * 2, ["Q_total_kn", "alpha", "Q_total_kn"] * 3,
                  ("Q_total_kn", "Q_total_kn")):
        r = pc.lookup_capacity(t, names, **p)
        assert r.values["Q_total_kn"] == once.values["Q_total_kn"]
        assert r.values["Q_total_kn"] == pytest.approx(4256.578645, rel=1e-9)
    r = pc.lookup_capacity(t, ["alpha", "Q_total_kn", "alpha"], **p)
    assert list(r.values) == ["alpha", "Q_total_kn"]


def test_profile_layer_count_is_direct_not_interpolated():
    """Example of the review: L 10.5 m lies between the 10 and 12.5 m nodes (10 and 13 layers)."""
    t = pc.build_table("profile_plugged", refine=False)
    p = dict(D=1, L=10.5, su0=10, k=2, gamma=8)
    r = pc.lookup_capacity(t, **p)
    direct = pc.profile_cell(**p)
    assert direct["layers"] == 11  # ten 1 m layers and one of 0.5 m
    # Tip layer 10 to 10.5 m, mid-depth 10.25 m: Su 10 + 2 x 10.25 = 30.5 kPa,
    # sigma_v' 8 x 10.25 = 82 kPa, psi 30.5 / 82 = 0.371951.
    assert r.values["layers"] == 11
    assert r.values["Su_tip_layer"] == pytest.approx(30.5, rel=1e-12)
    assert r.values["psi_tip_layer"] == pytest.approx(30.5 / 82.0, rel=1e-12)
    # NumPy integer and float inputs give the same count.
    typed = pc.lookup_capacity(t, ["layers"], D=np.int32(1), L=np.float32(10.5),
                               su0=np.int32(10), k=np.int64(2), gamma=np.int32(8))
    assert typed.values == {"layers": 11}


@pytest.mark.parametrize("L", [10.0, 10.25, 10.5, 11.0, 12.49, 17.3, 33.0, 99.5, 100.0])
def test_profile_geometry_matches_a_direct_call_at_interior_points(L):
    t = pc.build_table("profile_plugged", refine=False)
    p = dict(D=2.0, L=L, su0=5.0, k=1.5, gamma=6.0)
    r = pc.lookup_capacity(t, list(GEOMETRY), **p)
    direct = pc.profile_cell(**p)
    for c in GEOMETRY:
        assert r.values[c] == pytest.approx(direct[c], rel=1e-12), c
    assert isinstance(r.values["layers"], int)


def test_profile_geometry_refuses_nan_length():
    t = pc.build_table("profile_plugged", refine=False)
    with pytest.raises(ValueError):
        pc.lookup_capacity(t, ["layers"], D=1, L=math.nan, su0=10, k=2, gamma=8)


# Round 4 of the second reader's review (on r3).

def _load_build():
    spec = importlib.util.spec_from_file_location("build_pile_clay_table", BUILD)
    build = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(build)
    return build


@pytest.fixture(scope="module")
def profile_refined():
    return pc.build_table("profile_plugged")


@pytest.mark.parametrize("gamma", [8.0, 10.0])
def test_profile_tip_friction_does_not_exceed_tip_strength(profile_refined, gamma):
    """Review example: L 12 m, su0 0, k 2. Tip layer 11 to 12 m, mid-depth 11.5 m.

    Su = 2 x 11.5 = 23 kPa. gamma' 8: sigma_v' 92 kPa, psi 0.25, alpha 0.5 / 0.5 = 1.
    gamma' 10: sigma_v' 115 kPa, psi 0.2, alpha 0.5 / sqrt(0.2) = 1.118, capped at 1.
    Either way f = 23 kPa. Interpolating f between the 10 and 12.5 m nodes gave
    0.2 x 19 + 0.8 x 24.5 = 23.4 kPa, f/Su 1.017, while the maximum read 1.
    """
    p = dict(D=1, L=12, su0=0, k=2, gamma=gamma)
    r = pc.lookup_capacity(profile_refined, **p)
    v = r.values
    assert r.trusted
    assert v["f_kpa"] == pytest.approx(23.0, rel=1e-12)
    assert v["alpha"] == 1.0 and v["Su_tip_layer"] == pytest.approx(23.0, rel=1e-12)
    assert v["f_kpa"] <= v["Su_tip_layer"] + 1e-10
    assert v["f_over_su_max_layer"] <= 1.0 + 1e-12
    direct = pc.profile_cell(**p)
    for c in LAYER_OUTPUTS:
        assert v[c] == pytest.approx(direct[c], rel=1e-12), c


def test_profile_layer_outputs_are_consistent_at_the_build_draws(profile_refined):
    """The build script's 1,000 draws (seed 146): r3 had 12 of 642 trusted rows with f > Su."""
    import random

    build = _load_build()
    rng = random.Random(146)
    n = 0
    for _ in range(1000):
        p = build._random_point("profile_plugged", profile_refined, rng)
        r = pc.lookup_capacity(profile_refined, **p)
        v = r.values
        n += r.trusted
        assert v["f_kpa"] <= v["Su_tip_layer"] + 1e-10, p
        assert v["f_kpa"] / v["Su_tip_layer"] <= v["f_over_su_max_layer"] + 1e-12, p
        assert v["alpha"] <= v["alpha_max_layer"] <= 1.0, p
    assert n == 642


def test_profile_out_of_grid_uses_one_clamped_point(profile_refined):
    """At L 101 m every output belongs to the clamped 100 m point, flagged outside the grid."""
    r = pc.lookup_capacity(profile_refined, ["Q_total_kn", "layers"],
                           D=1, L=101, su0=10, k=2, gamma=8)
    at_edge = pc.lookup_capacity(profile_refined, ["Q_total_kn", "layers"],
                                 D=1, L=100, su0=10, k=2, gamma=8)
    assert r.outside_grid == ["L"] and not r.trusted
    assert r.values == at_edge.values and r.values["layers"] == 100


def test_profile_capacity_alone_skips_the_layers_and_gamma_zero_is_clamped(profile_refined):
    """r3 built the layers for any request and divided by sigma_v' = 0 at gamma' 0."""
    r = pc.lookup_capacity(profile_refined, ["Q_total_kn"], D=1, L=50, su0=10, k=2, gamma=0)
    assert r.outside_grid == ["gamma"] and list(r.values) == ["Q_total_kn"]
    # Layer outputs at gamma' clamped to 4: tip layer 49 to 50 m, z 49.5 m,
    # Su 10 + 2 x 49.5 = 109 kPa, sigma_v' 4 x 49.5 = 198 kPa, psi 0.550505.
    r = pc.lookup_capacity(profile_refined, ["psi_tip_layer"], D=1, L=50, su0=10, k=2, gamma=0)
    assert r.values == {"psi_tip_layer": pytest.approx(109.0 / 198.0, rel=1e-12)}


def test_profile_layer_outputs_odd_inputs(profile_refined):
    typed = pc.lookup_capacity(profile_refined, ["f_kpa", "Q_total_kn"], D=np.int32(1),
                               L=np.int32(12), su0=np.int32(0), k=np.int64(2), gamma=np.int32(8))
    plain = pc.lookup_capacity(profile_refined, ["f_kpa", "Q_total_kn"],
                               D=1.0, L=12.0, su0=0.0, k=2.0, gamma=8.0)
    assert typed.values == plain.values and typed.values["f_kpa"] == pytest.approx(23.0)
    for bad in (math.nan, math.inf):
        with pytest.raises(ValueError):
            pc.lookup_capacity(profile_refined, ["f_kpa"], D=1, L=12, su0=0, k=2, gamma=bad)
    with pytest.raises(KeyError):
        pc.lookup_capacity(profile_refined, ["f_kpa"], D=1, L=12, su0=0, k=2)
    with pytest.raises(ValueError):
        pc.lookup_capacity(profile_refined, [], D=1, L=12, su0=0, k=2, gamma=8)


# Issue #6464: alpha in (0, 1], a wider pile never has less capacity, capacity never negative.
@pytest.mark.parametrize("name", pc.TABLES)
def test_issue_6464_invariants_are_declared(name):
    names = {inv.name for inv in pc.invariants(name)}
    every = "(every layer)" if name == "profile_plugged" else ""
    assert {f"alpha > 0 {every}".strip(), "Q non-decreasing in D", "capacity >= 0"} <= names


def _planted(table, column, value, row=0):
    out = copy.copy(table)
    out[row] = dict(out[row], **{column: value})
    return out


@pytest.mark.parametrize("name", pc.TABLES)
@pytest.mark.parametrize("column, value, rule", [
    ("Q_tip_kn", -1.0, "capacity >= 0"),
    ("Q_shaft_kn", -1e-9, "capacity >= 0"),
    ("Q_total_kn", -0.5, "capacity >= 0"),
])
def test_negative_capacity_is_a_violation(small, name, column, value, rule):
    report = check(_planted(small[name], column, value), pc.invariants(name))
    assert report.counts().get(rule, 0) >= 1, report.counts()


@pytest.mark.parametrize("name", pc.TABLES)
def test_zero_alpha_is_a_violation(small, name):
    col = "alpha_min_layer" if name == "profile_plugged" else "alpha"
    report = check(_planted(small[name], col, 0.0), pc.invariants(name))
    rule = "alpha > 0 (every layer)" if name == "profile_plugged" else "alpha > 0"
    assert report.counts().get(rule, 0) == 1, report.counts()


@pytest.mark.parametrize("name", pc.TABLES)
def test_capacity_falling_with_diameter_is_a_violation(small, name):
    t = small[name]
    # The cell at the widest D of the first grid line gets a capacity below its narrower neighbour.
    i = max(range(len(t)), key=lambda j: (t[j]["D"] == max(t.axes["D"]), -j))
    report = check(_planted(t, "Q_total_kn", 0.0, row=i), pc.invariants(name))
    assert report.counts().get("Q non-decreasing in D", 0) >= 1, report.counts()


def test_profile_alpha_min_layer_is_the_smallest_layer_alpha():
    row = pc.profile_cell(1.0, 10.0, 10.0, 2.0, 8.0)
    # H6 layers: layer 1 alpha 0.388273 is the smallest (README hand check H6).
    assert row["alpha_min_layer"] == pytest.approx(0.388273, abs=5e-7)
    assert 0.0 < row["alpha_min_layer"] <= row["alpha"] <= row["alpha_max_layer"] <= 1.0


def test_profile_alpha_min_layer_is_direct_not_interpolated(profile_refined):
    # Between L nodes the interpolated minimum would mix two layer sets; it comes from the layers.
    r = pc.lookup_capacity(profile_refined, ["alpha_min_layer"], D=1.0, L=np.int32(12),
                           su0=10.0, k=2.0, gamma=8.0)
    assert r.values["alpha_min_layer"] == pc.profile_cell(1.0, 12.0, 10.0, 2.0, 8.0)["alpha_min_layer"]
