"""Pile axial capacity in clay (API RP 2GEO alpha method) as lookup tables (P14 module 6).

Small grids run in well under a second. The hand-calculated cells are worked in
docs/lookup/pile_clay/README.md. The Deckhand cells are outputs of the MCP tool
``pile_axial_capacity_clay`` recorded in data/pile_clay_deckhand_cells.json.
"""

from __future__ import annotations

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
        total += len(check(t, pc.invariants(name)).violations)
    assert doc["violations_total"] == total == 0
