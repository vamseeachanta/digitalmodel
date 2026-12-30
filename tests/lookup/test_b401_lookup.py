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
    overcounts = []
    for c in doc["cells"]:
        cat, p = c["category"], c["inputs"]
        r = b401.b401_cell(p["area_m2"], p["design_life_years"], p["depth_m"],
                           p["temperature_c"], anode=c["table"])
        by_case = dict(c["number_of_anodes_by_case"])
        # The tool rounds a whole-number ratio up by one where binary arithmetic
        # lands just above it: 10000 m2 x 0.14 A/m2 x 0.02 = 28 A at 1 A per
        # anode is 28 anodes, the tool says 29. The table counts 28 (review
        # round 2, point 2). Only that recorded case is allowed to differ.
        demand, output = c["current_demand_a"]["initial"], c["one_anode"]["initial_current_output_a"]
        if (demand / output).is_integer() and by_case["initial_current"] == demand / output + 1:
            by_case["initial_current"] -= 1
            overcounts.append((c["table"], cat))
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
    assert overcounts == [("flush_mount", "III")]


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
    assert doc["deckhand"]["all_currents_match"]
    assert not doc["deckhand"]["all_counts_match"]
    mismatches = [c for c in doc["deckhand"]["cells"] if not c["counts_and_governing_match"]]
    assert [(c["table"], c["category"]) for c in mismatches] == [("flush_mount", "III")]
    assert mismatches[0]["tool_initial_count_one_over_whole_ratio"]
    base = b401.build_table("stand_off", refine=False)
    assert doc["tables"]["stand_off"]["base"]["cells"] == len(base)
    assert doc["tables"]["stand_off"]["base"]["axes"] == {k: len(v) for k, v in base.axes.items()}
    assert check(base, b401.invariants()).ok
    assert doc["cells_refined_total"] == sum(t["refined"]["cells"] for t in doc["tables"].values())


# ---------------------------------------------------------------------------
# Review round 2: band edges, whole-number counts, label columns
# ---------------------------------------------------------------------------
EDGES = {
    "area_m2": [1000.0, 10000.0],
    "design_life_years": [1.0, 25.0],
    "depth_m": [0.0, 30.0, 100.0, 100.0 + 5e-7, 300.0],
    "temperature_c": [-2.0, 7.0 - 1e-8, 7.0, 12.0, 20.0],
}


@pytest.fixture(scope="module")
def edges():
    return b401.build_table("stand_off", EDGES, refine=False)


def test_lookup_between_depth_edge_and_probe_is_untrusted(edges):
    # Between 100 m (">30-100") and 100.0000005 m (">100-300"): the direct
    # count is 506 (initial 1600 A / 3.164791 A); the blend gives 474.5.
    p = dict(area_m2=10000, design_life_years=1, depth_m=100.00000025, temperature_c=12)
    r = b401.lookup_anodes(edges, ["mass_bare", "n_bare"], **p)
    assert not r.trusted and "depth_band" in r.flag_boundary
    assert b401.b401_cell(**p)["n_bare"] == 506
    assert math.ceil(r.values["n_bare"]) < 506  # why the blend must not be trusted


def test_lookup_between_climate_edge_and_probe_is_untrusted(edges):
    p = dict(area_m2=10000, design_life_years=1, depth_m=0, temperature_c=6.999999995)
    r = b401.lookup_anodes(edges, ["n_bare"], **p)
    assert not r.trusted and "climate" in r.flag_boundary
    assert b401.b401_cell(**p)["n_bare"] == 790


@pytest.mark.parametrize("depth,temp,node", [
    (100.0, 12.0, True), (100.0 + 5e-7, 12.0, True), (0.0, 7.0, True),
    (0.0, 7.0 - 1e-8, True),  # nodes on each side of an edge
    (200.0, 15.0, False), (15.0, 3.0, False),  # inside one band and one climate
])
def test_lookup_on_a_node_or_inside_a_band_keeps_the_band(edges, depth, temp, node):
    r = b401.lookup_anodes(edges, ["n_bare", "climate", "depth_band"], area_m2=np.int32(1000),
                           design_life_years=np.int32(25), depth_m=depth, temperature_c=temp)
    direct = b401.b401_cell(1000, 25, depth, temp)
    assert "climate" not in r.flag_boundary and "depth_band" not in r.flag_boundary
    if node:
        assert r.trusted and r.values["n_bare"] == direct["n_bare"]
    assert (r.values["climate"], r.values["depth_band"]) == (direct["climate"],
                                                             direct["depth_band"])


def test_lookup_returns_labels_at_a_trusted_node():
    t = b401.build_table("stand_off", {"area_m2": [1000.0], "design_life_years": [25.0],
                                       "depth_m": [100.0], "temperature_c": [7.0]},
                         refine=False)
    r = b401.lookup_anodes(t, area_m2=1000, design_life_years=25, depth_m=100, temperature_c=7)
    assert r.trusted
    assert (r.values["climate"], r.values["depth_band"], r.values["governing_bare"]) == (
        "temperate", ">30-100", "initial")
    nan = [k for k, v in r.values.items() if isinstance(v, float) and math.isnan(v)]
    assert nan == []


def test_lookup_label_across_an_edge_is_none(edges):
    r = b401.lookup_anodes(edges, ["depth_band"], area_m2=1000, design_life_years=25,
                           depth_m=100.00000025, temperature_c=12)
    assert r.values == {"depth_band": None} and not r.trusted


def test_lookup_refuses_an_unknown_column(edges):
    with pytest.raises(KeyError, match="unknown output columns"):
        b401.lookup_anodes(edges, ["mass_V"], area_m2=1000, design_life_years=25, depth_m=0,
                           temperature_c=7)
    with pytest.raises(KeyError):  # a missing axis
        b401.lookup_anodes(edges, ["mass_bare"], area_m2=1000, design_life_years=25, depth_m=0)


def test_exact_whole_number_ratios_give_that_count():
    # 10000 m2 x 0.07 A/m2 = 700 A; 700 x 30 x 8760 / (2000 x 0.9) = 102,200 kg = 511 x 200 kg.
    r = b401.b401_cell(10000, 30, 0, 30)
    assert (r["n_bare"], r["n_mass_bare"], r["n_initial_bare"], r["n_final_bare"]) == (
        511, 511, 474, 457)
    assert r["mass_check_ok_bare"] and r["governing_bare"] == "mass"
    # 100 m2 x 0.14 A/m2 = 14 A at 1 A per anode (0.25 V / 0.25 ohm): 14 anodes.
    f = b401.b401_cell(100, 1, 100, 12, anode="flush_mount")
    assert (f["n_bare"], f["n_mass_bare"], f["n_initial_bare"], f["n_final_bare"]) == (
        14, 2, 14, 12)


NODE = dict(area_m2=1000, design_life_years=25, depth_m=100, temperature_c=7)
ONE = {k: [v] for k, v in NODE.items()}


@pytest.mark.parametrize("bad", [True, np.bool_(False), "1", "", None, [], math.nan, math.inf])
@pytest.mark.parametrize("axis", NODE)
def test_numeric_inputs_are_checked_before_conversion(edges, axis, bad):
    point = {**NODE, axis: bad}
    with pytest.raises(ValueError, match=axis):
        b401.b401_cell(**point)
    with pytest.raises(ValueError, match=axis):
        b401.lookup_anodes(edges, **point)
    with pytest.raises(ValueError, match=axis):
        b401.build_table(grid={**ONE, axis: [bad]})


@pytest.mark.parametrize("bad", [True, "0.3", None, math.inf, 0, -1, 1e308, 1e100, 1e-100])
def test_resistivity_requires_a_positive_number(bad):
    with pytest.raises(ValueError, match="resistivity_ohm_m"):
        b401.b401_cell(**NODE, resistivity_ohm_m=bad)


@pytest.mark.parametrize("axis", ["area_m2", "design_life_years"])
@pytest.mark.parametrize("bad", [0, -1])
def test_invalid_physical_inputs_are_not_clamped(edges, axis, bad):
    with pytest.raises(ValueError, match=axis):
        b401.lookup_anodes(edges, **{**NODE, axis: bad})


@pytest.mark.parametrize("kw", [
    {"grid": {**ONE, "depth": [30]}}, {"grid": {**ONE, "depth_m": "30"}},
    {"max_cells": math.nan}, {"max_cells": True}, {"max_cells": 1.5}, {"refine": "False"},
])
def test_bad_sweep_inputs_do_not_silently_change_the_table(kw):
    with pytest.raises(ValueError):
        b401.build_all(**{"grid": ONE, **kw})


def test_missing_edition_does_not_select_another_standard(edges):
    with pytest.raises(ValueError, match="edition"):
        b401.b401_cell(**NODE, edition=None)
    for editions in ([], [None], "2010"):
        with pytest.raises(ValueError, match="edition"):
            b401.edition_check(edges, editions)


def test_fixed_anode_and_boolean_flags(edges):
    r = b401.lookup_anodes(edges, ["gov_initial_bare"], anode="stand_off", **NODE)
    assert r.values["gov_initial_bare"] is True
    with pytest.raises(ValueError, match="anode"):
        b401.lookup_anodes(edges, anode="bracelet", **NODE)


def test_mixed_flag_is_not_a_fractional_boolean():
    t = b401.build_table(grid={**ONE, "design_life_years": [25, 100]}, refine=False)
    mixed = b401.lookup_anodes(t, ["gov_initial_bare"], **{**NODE, "design_life_years": 50})
    assert mixed.values == {"gov_initial_bare": None}
    assert "gov_initial_bare" in mixed.flag_boundary and not mixed.trusted


def test_bad_options_cannot_silently_omit_checks_or_outputs(edges):
    with pytest.raises(ValueError, match="with_axes"):
        b401.invariants(with_axes=None)
    for bad in ("", {}, []):
        with pytest.raises(ValueError, match="outputs"):
            b401.lookup_anodes(edges, bad, **NODE)


def test_positive_area_cannot_underflow_to_zero_demand():
    with pytest.raises(ValueError, match="area_m2"):
        b401.b401_cell(**{**NODE, "area_m2": math.ulp(0.0)})


def test_published_trusted_sample_counts_match_summary():
    doc = json.loads(SUMMARY.read_text(encoding="utf-8"))
    counts = [str(doc["tables"][name]["timing"]["trusted_points"]) for name in b401.TABLES]
    readme = SUMMARY.with_name("README.md").read_text(encoding="utf-8")
    assert f"{counts[0]}, {counts[1]} and {counts[2]} were trusted" in readme


def test_readme_interpolation_example():
    # The 16 contributing nodes from the refined stand-off table.
    grid = dict(area_m2=[10**3.25, 10**3.5], design_life_years=[26.25, 27.5],
                depth_m=[30.0000005, 100], temperature_c=[7, 12 - 1e-8])
    table = b401.build_table(grid=grid, refine=False)
    point = dict(area_m2=2500, design_life_years=27, depth_m=80, temperature_c=9)
    result = b401.lookup_anodes(table, ["mass_III", "n_III", "governing_III"], **point)
    assert not result.trusted and result.values["governing_III"] == "final"
    assert result.values["mass_III"] == pytest.approx(3365.300, abs=0.0005)
    assert result.values["n_III"] == pytest.approx(30.2565, abs=0.00005)
    assert b401.b401_cell(**point)["n_III"] == 30
    readme = SUMMARY.with_name("README.md").read_text(encoding="utf-8")
    assert json.dumps(result.flag_boundary) in readme


def test_depth_grid_requires_coordinates():
    with pytest.raises(ValueError, match="depth_m"):
        b401.build_table(grid=dict(ONE, depth_m=np.array(0.0)))


@pytest.mark.parametrize("temperature", [-999, -273.15])
def test_surface_water_requires_positive_kelvin(temperature):
    point = dict(NODE, temperature_c=temperature)
    with pytest.raises(ValueError, match="temperature_c"):
        b401.b401_cell(**point)
    with pytest.raises(ValueError, match="temperature_c"):
        b401.build_table(grid=dict(ONE, temperature_c=[temperature]))
    with pytest.raises(ValueError, match="temperature_c"):
        b401.lookup_anodes(b401.build_table(grid=ONE), **point)


def test_assumed_category_iv_breakdown_at_30_m():
    # One year isolates the assumed 2021 annual slope on either side of 30 m.
    for depth, b in ((30.0, 0.008), (math.nextafter(30.0, math.inf), 0.005)):
        row = b401.b401_cell(0.01, 1, depth, 30)
        assert row["f_ci_IV"] == pytest.approx(0.02)
        assert row["f_cm_IV"] == pytest.approx(0.02 + b / 2)
        assert row["f_cf_IV"] == pytest.approx(0.02 + b)


@pytest.mark.parametrize("area", [0.01, 0.1])
def test_small_coated_component_retains_demand_and_mass(area):
    # B401 Eqs. 1 and 2, tropical shallow water, category IV, one year.
    row = b401.b401_cell(area, 1, 0, 30)
    mean = area * 0.07 * 0.024
    assert row["I_ci_IV"] == pytest.approx(area * 0.15 * 0.02)
    assert row["I_cm_IV"] == pytest.approx(mean)
    assert row["I_cf_IV"] == pytest.approx(area * 0.10 * 0.028)
    assert row["mass_IV"] == pytest.approx(mean * 8760 / (2000 * 0.9))
    assert row["n_IV"] == 1
