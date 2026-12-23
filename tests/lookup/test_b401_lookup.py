"""Galvanic anode design (DNV-RP-B401) as lookup tables (P14 module 9).

Small grids run in a few seconds. The hand-calculated cells are worked in
docs/lookup/b401/README.md. The Deckhand cells are outputs of the MCP tool
``cathodic_protection_anode_design`` recorded in data/b401_deckhand_cells.json.
"""

from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.lookup import b401
from digitalmodel.lookup import check

DATA = Path(__file__).parent / "data" / "b401_deckhand_cells.json"
SUMMARY = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "b401" / "summary.json"

SMALL = {
    "area_m2": [10.0, 1000.0, 100000.0],
    "design_life_years": [1.0, 9.0 * (1 - 1e-9), 9.0, 25.0, 100.0],
    "depth_m": [0.0, 30.0, 30.0 + 5e-7, 1000.0],
    "temperature_c": [-2.0, 7.0, 20.0, 20.0 + 1e-8],
}


@pytest.fixture(scope="module")
def small():
    return {n: b401.build_table(n, SMALL, refine=False) for n in b401.TABLES}


def _row(table, point):
    return table[table.index[tuple(float(point[a]) for a in table.inputs)]]


@pytest.mark.parametrize("name", b401.TABLES)
def test_small_grid_keeps_every_invariant(small, name):
    report = check(small[name], b401.invariants())
    assert report.ok, [(v.invariant, v.cells, v.detail) for v in report.violations[:5]]
    assert all(n > 0 for n in report.checked.values()), report.checked


def test_invariants_catch_planted_breaks(small):
    t = b401.build_table("stand_off", SMALL, refine=False)
    i = t.index[(1000.0, 25.0, 0.0, 7.0)]
    t[i] = dict(t[i], mass_II=t[i]["mass_I"] + 1.0, I_cf_III=t[i]["I_cm_III"] - 1.0)
    j = t.index[(100000.0, 25.0, 0.0, 7.0)]
    t[j] = dict(t[j], n_IV=0)
    names = {v.invariant for v in check(t, b401.invariants()).violations}
    assert "more breakdown never less: mass" in names
    assert "I_cf >= I_cm (III)" in names
    assert "mass equals Eq. 2 (II)" in names
    assert "n_IV non-decreasing in area" in names and "count meets every case (IV)" in names


# Hand calculations (README, section "Hand checks").
HAND = [
    ("stand_off", (1000.0, 25.0, 100.0, 7.0), "bare", 9733.333, (54, 49, 54, 51), "initial"),
    ("stand_off", (1000.0, 25.0, 100.0, 7.0), "I", 7056.667, (51, 36, 6, 51), "final"),
    ("stand_off", (10000.0, 20.0, 0.0, 30.0), "III", 9538.667, (119, 48, 10, 119), "final"),
    ("flush_mount", (100.0, 40.0, 1000.0, -2.0), "II", 793.553, (32, 32, 2, 14), "mass"),
    ("bracelet", (1000.0, 10.0, 30.0, 12.0), "bare", 4380.0, (98, 98, 82, 57), "mass"),
    ("stand_off", (100000.0, 50.0, 300.0, 20.0), "IV", 282266.667, (1412, 1412, 102, 1356),
     "mass"),
]


@pytest.mark.parametrize("name,point,cat,mass,counts,gov", HAND)
def test_hand_calculations(name, point, cat, mass, counts, gov):
    r = b401.b401_cell(*point, anode=name)
    assert r[f"mass_{cat}"] == pytest.approx(mass, rel=0, abs=1e-3)
    assert (r[f"n_{cat}"], r[f"n_mass_{cat}"], r[f"n_initial_{cat}"],
            r[f"n_final_{cat}"]) == counts
    assert r[f"governing_{cat}"] == gov


def test_hand_cell_details():
    r = b401.b401_cell(1000.0, 25.0, 100.0, 7.0)
    assert (r["climate"], r["depth_band"]) == ("temperate", ">30-100")
    assert (r["i_ci_A_m2"], r["i_cm_A_m2"], r["i_cf_A_m2"]) == (0.17, 0.08, 0.11)
    assert r["f_cm_I"] == pytest.approx(0.725, rel=1e-12) and r["f_cf_I"] == 1.0
    assert r["R_initial_ohm"] == pytest.approx(0.078994, rel=0, abs=2e-6)
    assert r["R_final_ohm"] == pytest.approx(0.114118, rel=0, abs=2e-6)
    f = b401.b401_cell(100.0, 40.0, 1000.0, -2.0, anode="flush_mount")
    assert f["u_II"] == 0.85 and f["R_initial_ohm"] == pytest.approx(0.25, rel=1e-12)
    assert f["R_final_ohm"] == pytest.approx(0.311813, rel=0, abs=2e-6)
    br = b401.b401_cell(1000.0, 10.0, 30.0, 12.0, anode="bracelet")
    assert br["u_bare"] == 0.80 and br["depth_band"] == "0-30" and br["climate"] == "subtropical"


def test_band_edges_follow_the_table_rows():
    # Exactly 30 m is the "0-30" row and 7 deg C is temperate; just past each is the next.
    at, past = b401.b401_cell(100.0, 25.0, 30.0, 7.0), b401.b401_cell(100.0, 25.0, 30.0 + 5e-7,
                                                                    7.0 - 1e-8)
    assert (at["depth_band"], at["climate"]) == ("0-30", "temperate")
    assert (past["depth_band"], past["climate"]) == (">30-100", "arctic")
    hot = b401.b401_cell(100.0, 25.0, 30.0, 20.0 + 1e-8)
    assert b401.b401_cell(100.0, 25.0, 30.0, 20.0)["climate"] == "subtropical"
    assert hot["climate"] == "tropical"


def test_cap_probes_bracket_the_breakdown_cap():
    lives = b401.AXES["design_life_years"]
    assert 9.0 in lives and 9.0 * (1 - 1e-9) in lives
    below, at = b401.b401_cell(100.0, 9.0 * (1 - 1e-9), 0.0, 7.0), b401.b401_cell(
        100.0, 9.0, 0.0, 7.0)
    assert not below["cf_capped_I"] and at["cf_capped_I"]


def test_deckhand_tool_matches_the_table():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    assert len(doc["cells"]) == 12
    for c in doc["cells"]:
        cat, p = c["category"], c["inputs"]
        r = b401.b401_cell(p["area_m2"], p["design_life_years"], p["depth_m"],
                           p["temperature_c"], anode=c["table"])
        by_case = c["number_of_anodes_by_case"]
        assert (r[f"n_{cat}"], r[f"n_mass_{cat}"], r[f"n_initial_{cat}"], r[f"n_final_{cat}"]) == (
            c["number_of_anodes"], by_case["mass"], by_case["initial_current"],
            by_case["final_current"]), (c["table"], cat, p)
        assert r[f"governing_{cat}"] == c["governing_case"]
        # The tool rounds the mass to 2 decimals, the module to 3.
        assert r[f"mass_{cat}"] == pytest.approx(c["required_total_net_anode_mass_kg"],
                                                 rel=0, abs=5e-3)
        cur = c["current_demand_a"]
        assert (r[f"I_ci_{cat}"], r[f"I_cm_{cat}"], r[f"I_cf_{cat}"]) == (
            cur["initial"], cur["mean"], cur["final"])
        assert (r["R_initial_ohm"], r["R_final_ohm"]) == (
            c["one_anode"]["initial_resistance_ohm"], c["one_anode"]["final_resistance_ohm"])
        # The tool was given the cell's own densities, factors and utilisation.
        a = c["tool_args"]
        assert a["mean_coating_breakdown_factor"] == r[f"f_cm_{cat}"]
        assert a["anode_utilisation_factor"] == r[f"u_{cat}"]


def test_editions_agree_for_bare_and_categories_one_to_three(small):
    out = b401.edition_check(small["stand_off"], editions=("2005", "2021"))
    assert out["cells"] == len(small["stand_off"]) and out["differences"] == []


def test_refinement_adds_nodes_where_the_governing_case_changes():
    t = b401.build_table("stand_off", {"area_m2": [1000.0], "design_life_years": [1.0, 100.0],
                                       "depth_m": [0.0], "temperature_c": [7.0]}, max_cells=200)
    assert len(t.axes["design_life_years"]) > 2 and t.meta["refine_passes"] >= 1


def test_numpy_scalars_give_the_float_result():
    a = b401.b401_cell(np.int64(1000), np.int64(25), np.int64(100), np.int64(7))
    b = b401.b401_cell(1000.0, 25.0, 100.0, 7.0)
    assert all(a[k] == b[k] for k in b)
    c = b401.b401_cell(np.float32(1000), np.int32(25), np.float64(100), 7, anode="flush_mount")
    assert c["mass_bare"] == b401.b401_cell(1000.0, 25.0, 100.0, 7.0, anode="flush_mount")[
        "mass_bare"]


@pytest.mark.parametrize("bad", [
    (math.nan, 25.0, 100.0, 7.0), (1000.0, math.nan, 100.0, 7.0), (1000.0, 25.0, math.nan, 7.0),
    (1000.0, 25.0, 100.0, math.nan), (0.0, 25.0, 100.0, 7.0), (1000.0, 0.0, 100.0, 7.0),
    (1000.0, 25.0, -1.0, 7.0), (math.inf, 25.0, 100.0, 7.0),
])
def test_cell_refuses_nan_zero_and_negative(bad):
    with pytest.raises(ValueError):  # pydantic ValidationError is a ValueError
        b401.b401_cell(*bad)


def test_unknown_anode_is_refused():
    with pytest.raises(ValueError, match="anode must be one of"):
        b401.b401_cell(1000.0, 25.0, 100.0, 7.0, anode="sled")
    with pytest.raises(ValueError, match="anode must be one of"):
        b401.build_table("sled")


def test_lookup_refuses_non_finite_and_reports_outside(small):
    t = small["stand_off"]
    for bad in (math.nan, math.inf, -math.inf):
        with pytest.raises(ValueError, match="must be finite"):
            b401.lookup_anodes(t, area_m2=bad, design_life_years=25.0, depth_m=0.0,
                               temperature_c=7.0)
    node = b401.lookup_anodes(t, ["mass_III"], area_m2=np.int64(1000),
                              design_life_years=np.float32(25), depth_m=0, temperature_c=7)
    assert node.trusted and node.values["mass_III"] == _row(
        t, {"area_m2": 1000.0, "design_life_years": 25.0, "depth_m": 0.0,
            "temperature_c": 7.0})["mass_III"]
    out = b401.lookup_anodes(t, ["mass_III"], area_m2=1e6, design_life_years=25.0, depth_m=0.0,
                             temperature_c=7.0)
    assert out.outside_grid == ["area_m2"] and not out.trusted


def test_summary_matches_a_base_rebuild():
    doc = json.loads(SUMMARY.read_text(encoding="utf-8"))
    assert doc["violations_total"] == 0
    assert all(h["match"] for h in doc["hand_checks"]) and len(doc["hand_checks"]) == 6
    assert doc["deckhand"]["all_counts_match"] and doc["deckhand"]["all_currents_match"]
    base = b401.build_table("stand_off", refine=False)
    assert doc["tables"]["stand_off"]["base"]["cells"] == len(base)
    assert doc["tables"]["stand_off"]["base"]["axes"] == {k: len(v) for k, v in base.axes.items()}
    assert check(base, b401.invariants()).ok
    assert doc["cells_refined_total"] == sum(t["refined"]["cells"] for t in doc["tables"].values())
