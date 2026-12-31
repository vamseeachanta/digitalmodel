"""Tank sloshing natural periods as lookup tables (P14 module 12).

Small grids run in well under a second. The hand-calculated cells are worked in
docs/lookup/sloshing/README.md. The Deckhand cells are outputs of the MCP tool
``tank_sloshing_period`` recorded in data/sloshing_deckhand_cells.json.
"""

from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics.sloshing import api650_convective_period
from digitalmodel.lookup import check
from digitalmodel.lookup import sloshing as sl

DATA = Path(__file__).parent / "data" / "sloshing_deckhand_cells.json"
SUMMARY = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "sloshing" / "summary.json"

SMALL = {
    "L": [1.0, 10.0, 50.0, 200.0],
    "D": [1.0, 10.0, 50.0, 200.0],
    "h": [0.1, 1.0, 5.0, 20.0, 100.0],
    "fill": [0.02, 0.2, 0.5, 0.8, 0.98],
}


def _small(name):
    return sl.build_table(name, {a: v for a, v in SMALL.items() if a in sl._grid(name)},
                          refine=False)


def _row(table, point):
    return table[table.index[tuple(float(point[a]) for a in table.inputs)]]


@pytest.mark.parametrize("name", ["rectangular", "upright_cylinder"])
def test_vertical_wall_tables_keep_every_invariant(name):
    report = check(_small(name), sl.invariants(name))
    assert report.ok, [(v.invariant, v.cells, v.detail) for v in report.violations[:5]]
    assert all(n > 0 for n in report.checked.values()), report.checked


def _known_horizontal_break(v) -> bool:
    """Modes 2-4 of the equivalent-rectangle method rise with fill below half fill (#6295)."""
    return (v.invariant in {f"T{i}_s non-increasing in fill" for i in (2, 3, 4)}
            and all(c["fill"] <= 0.5 for c in v.cells))


def test_horizontal_cylinder_breaks_have_a_known_cause():
    t = _small("horizontal_cylinder")
    report = check(t, sl.invariants("horizontal_cylinder"))
    unknown = [(v.invariant, v.cells, v.detail) for v in report.violations
               if not _known_horizontal_break(v)]
    assert unknown == []
    # The first mode keeps every invariant, at every fill.
    assert report.counts()["T1_s non-increasing in fill"] == 0
    assert report.counts()["T1 > T2 > T3 > T4"] == 0


def test_mode_2_stops_rising_one_interval_before_half_fill():
    # README "Why the horizontal cylinder breaks": in 0.4875 -> 0.5 the width b_s barely
    # grows, so T2 (n = 3) falls while T3 and T4 still rise. T scales with sqrt(D).
    for D in (1.0, 2.0, 37.0, 200.0):
        a, b = (sl.horizontal_cylinder_cell(D, f) for f in (0.4875, 0.5))
        assert b["T2_s"] < a["T2_s"]
        assert b["T3_s"] > a["T3_s"] and b["T4_s"] > a["T4_s"]
    a, b = (sl.horizontal_cylinder_cell(2.0, f)["T2_s"] for f in (0.4875, 0.5))
    assert a == pytest.approx(0.924836227605, rel=1e-11, abs=0)
    assert b == pytest.approx(0.924834120710, rel=1e-11, abs=0)


# Hand calculations (README, section "Hand checks"), to 7 figures.
HAND = [
    ("rectangular", {"L": 10.0, "h": 5.0}, "T1_s", 3.737867),
    ("rectangular", {"L": 10.0, "h": 5.0}, "T3_s", 1.600883),
    ("rectangular", {"L": 200.0, "h": 0.1}, "T1_s", 403.9242),
    ("upright_cylinder", {"D": 30.0, "h": 15.0}, "T1_s", 5.872827),
    ("upright_cylinder", {"D": 30.0, "h": 15.0}, "T4_s", 2.271228),
    ("upright_cylinder", {"D": 20.0, "h": 10.0}, "Tc_api650_s", 4.771686),
    ("horizontal_cylinder", {"D": 2.0, "fill": 0.5}, "T1_s", 1.742925),
]


@pytest.mark.parametrize("name,point,col,hand", HAND)
def test_hand_calculations(name, point, col, hand):
    table = sl.build_table(name, {a: [v] for a, v in point.items()}, refine=False)
    assert len(table) == 1
    assert table[0][col] == pytest.approx(hand, rel=5e-7, abs=0)


def test_hand_cell_details():
    r = sl.rectangular_cell(200.0, 0.1)
    # Shallow water: the period sits on the shallow-water limit 2 L / sqrt(g h).
    assert r["T1_s"] == pytest.approx(2 * 200.0 / math.sqrt(sl.G * 0.1), rel=1e-6, abs=0)
    assert r["T1_naval_s"] == pytest.approx(r["T1_s"], rel=1e-12, abs=0)
    deep = sl.rectangular_cell(1.0, 100.0)
    assert deep["T1_s"] == pytest.approx(deep["T1_deep_s"], rel=1e-12, abs=0)
    h = sl.horizontal_cylinder_cell(2.0, 0.5)
    # omega1^2 R / g = (pi / 2) tanh(pi^2 / 8) for the half-full equivalent rectangle.
    assert h["lambda1"] == pytest.approx(math.pi / 2 * math.tanh(math.pi ** 2 / 8), rel=1e-12,
                                         abs=0)


def test_api650_ratio_band():
    t = _small("upright_cylinder")
    ratios = [r["api650_over_T1"] for r in t]
    deep = 1.8 * 0.578 / (2 * math.pi / math.sqrt(2 * 1.84118378 * sl.G))
    assert min(ratios) == pytest.approx(deep, rel=1e-9, abs=0)
    assert sl.API_RATIO_BAND[0] < min(ratios) <= max(ratios) < sl.API_RATIO_BAND[1]


def test_deckhand_tool_matches_the_table():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    assert len(doc["cells"]) == 14
    for c in doc["cells"]:
        D, h = c["inputs"]["D"], c["inputs"]["h"]
        assert c["tool_args"] == {"tank_diameter_m": D, "liquid_height_m": h}
        row = sl.upright_cylinder_cell(D, h)
        assert row["Tc_api650_s"] == pytest.approx(c["convective_period_s"], rel=1e-12, abs=0)
        assert api650_convective_period(D, h) == pytest.approx(c["convective_period_s"],
                                                               rel=1e-12, abs=0)
        # The tool's Ks times 1.8 sqrt(D) gives its period.
        assert 1.8 * c["sloshing_period_coefficient_ks"] * math.sqrt(D) == pytest.approx(
            c["convective_period_s"], rel=1e-12, abs=0)
        assert D in sl.AXES["D"] and h in sl.AXES["h"]


def test_refinement_adds_nodes_where_the_period_bends():
    t = sl.build_table("rectangular", {"L": [10.0], "h": [0.1, 100.0]}, max_cells=200)
    hs = t.axes["h"]
    assert len(hs) > 2 and t.meta["refine_passes"] >= 1
    # Nodes crowd where tanh(pi h / L) turns over (h about L / 10 to L / 2).
    assert sum(1 for x in hs if 1.0 <= x <= 5.0) >= 3


@pytest.mark.parametrize("cell,args", [
    (sl.rectangular_cell, (10.0, 5.0)),
    (sl.upright_cylinder_cell, (10.0, 5.0)),
    (sl.horizontal_cylinder_cell, (10.0, 0.5)),
])
@pytest.mark.parametrize("bad", [0.0, -1.0, math.nan, math.inf])
def test_cells_never_give_a_finite_period_for_a_bad_input(cell, args, bad):
    # Every cell raises for a zero, negative, NaN or infinite input, the NaN
    # diameter of the horizontal cylinder included since #6298 was fixed.
    for i in range(2):
        a = list(args)
        a[i] = bad
        with pytest.raises(ValueError):
            cell(*a)


def test_numpy_scalars_give_the_float_result():
    a = sl.rectangular_cell(np.int64(10), np.int32(5))
    assert a == sl.rectangular_cell(10.0, 5.0)
    b = sl.upright_cylinder_cell(np.float32(30), np.int64(15))
    assert b == sl.upright_cylinder_cell(30.0, 15.0)
    c = sl.horizontal_cylinder_cell(np.int64(2), np.float64(0.5))
    assert c == sl.horizontal_cylinder_cell(2.0, 0.5)


def test_lookup_period_refuses_non_finite_and_missing():
    t = _small("rectangular")
    for bad in (math.nan, math.inf, -math.inf):
        with pytest.raises(ValueError, match="must be finite"):
            sl.lookup_period(t, L=bad, h=5.0)
    with pytest.raises(KeyError):
        sl.lookup_period(t, L=10.0)
    node = sl.lookup_period(t, L=np.int64(10), h=np.float32(5))
    assert node.trusted and node.values["T1_s"] == _row(t, {"L": 10.0, "h": 5.0})["T1_s"]
    out = sl.lookup_period(t, L=500.0, h=5.0)
    assert out.outside_grid == ["L"] and not out.trusted


def test_build_table_refuses_an_unknown_name():
    with pytest.raises(ValueError, match="name must be one of"):
        sl.build_table("spherical")


def test_summary_matches_a_rebuild():
    doc = json.loads(SUMMARY.read_text(encoding="utf-8"))
    tables = sl.build_all()
    assert doc["cells_refined_total"] == sum(len(t) for t in tables.values())
    total = 0
    for name, t in tables.items():
        assert doc["tables"][name]["refined"]["cells"] == len(t)
        assert doc["tables"][name]["refined"]["axes"] == {k: len(v) for k, v in t.axes.items()}
        report = check(t, sl.invariants(name))
        assert all(_known_horizontal_break(v) for v in report.violations)
        total += len(report.violations)
    assert doc["violations_total"] == total
    r = sl.lookup_period(tables["upright_cylinder"], ["T1_s"], D=37.0, h=12.3)
    assert r.values["T1_s"] == pytest.approx(sl.upright_cylinder_cell(37.0, 12.3)["T1_s"],
                                             rel=1e-3)


BOOLS = [True, False, np.bool_(True), np.bool_(False)]


@pytest.mark.parametrize("cell,args", [
    (sl.rectangular_cell, (10.0, 5.0)),
    (sl.upright_cylinder_cell, (10.0, 5.0)),
    (sl.horizontal_cylinder_cell, (10.0, 0.5)),
])
@pytest.mark.parametrize("flag", BOOLS)
def test_cells_refuse_a_boolean_input(cell, args, flag):
    # float(True) is 1.0, so a bool would otherwise give a 1 m tank or a full fill.
    for i in range(2):
        a = list(args)
        a[i] = flag
        with pytest.raises(TypeError, match="must be a real scalar"):
            cell(*a)
    with pytest.raises(TypeError, match="must be a real scalar"):
        cell(*args, g=flag)
    # The valid NumPy scalars still give the float result.
    assert cell(np.int32(args[0]), np.float64(args[1])) == cell(*args)


@pytest.mark.parametrize("flag", BOOLS)
def test_grid_overrides_refuse_a_boolean_node(flag):
    with pytest.raises(TypeError, match="must be a real scalar"):
        sl.build_table("rectangular", {"L": [flag, 10.0], "h": [1.0]}, refine=False)
    t = sl.build_table("rectangular", {"L": [np.int32(1), np.int64(10)], "h": [np.int32(1)]},
                       refine=False)
    assert t.axes["L"] == [1.0, 10.0] and all(type(x) is float for x in t.axes["L"])


@pytest.mark.parametrize("flag", BOOLS)
def test_lookup_period_refuses_a_boolean_input(flag):
    t = _small("rectangular")
    with pytest.raises(TypeError, match="must be a real scalar"):
        sl.lookup_period(t, L=flag, h=1.0)
    with pytest.raises(TypeError, match="must be a real scalar"):
        sl.lookup_period(t, L=10.0, h=flag)
    ok = sl.lookup_period(t, L=np.int32(1), h=np.int32(1))
    assert ok.trusted and ok.values["T1_s"] == _row(t, {"L": 1.0, "h": 1.0})["T1_s"]


def test_unusual_inputs_none_string_and_empty_axis():
    t = _small("rectangular")
    for bad in (None, "10"):
        with pytest.raises(TypeError, match="must be a real scalar"):
            sl.lookup_period(t, L=bad, h=1.0)
        with pytest.raises(TypeError, match="must be a real scalar"):
            sl.rectangular_cell(bad, 1.0)
    with pytest.raises(ValueError, match="no nodes"):
        sl.build_table("rectangular", {"L": [], "h": [1.0]}, refine=False)


@pytest.mark.parametrize("name,point,extra", [
    ("rectangular", {"L": 10.0, "h": 5.0}, {"g": 1.62}),
    ("rectangular", {"L": 10.0, "h": 5.0}, {"g": sl.G}),
    ("rectangular", {"L": 10.0, "h": 5.0}, {"fill": 0.9}),
    ("upright_cylinder", {"D": 10.0, "h": 5.0}, {"g": np.int32(3)}),
    ("horizontal_cylinder", {"D": 10.0, "fill": 0.5}, {"h": 0.3}),
    ("horizontal_cylinder", {"D": 10.0, "fill": 0.5}, {"g": math.nan}),
])
def test_lookup_period_refuses_an_input_the_table_does_not_cover(name, point, extra):
    # The tables are built at standard gravity with no other input; a key the
    # table does not hold must not be dropped to give the default-grid value.
    t = _small(name)
    with pytest.raises(ValueError, match="neither swept nor fixed"):
        sl.lookup_period(t, **point, **extra)
    assert sl.lookup_period(t, **point).trusted


def test_build_table_refuses_a_grid_key_that_is_not_an_axis():
    # {"H": [1.0]} once built the default grid silently; a typo must raise.
    with pytest.raises(ValueError, match="not an axis"):
        sl.build_table("rectangular", {"H": [1.0]}, refine=False)
    with pytest.raises(ValueError, match="not an axis"):
        sl.build_table("horizontal_cylinder", {"D": [1.0], "fill": [0.5], "h": [1.0]},
                       refine=False)
    # build_all still spreads one grid over the three tables.
    assert set(sl.build_all(refine=False, grid={"L": [1.0], "D": [1.0], "h": [1.0],
                                                "fill": [0.5]})) == set(sl.TABLES)
