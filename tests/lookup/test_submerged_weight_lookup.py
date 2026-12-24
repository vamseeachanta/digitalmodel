"""Submerged weight lookup table (P14 module 17): invariants, hand cells, Deckhand tool."""

from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.lookup import check
from digitalmodel.lookup import submerged_weight as swl

DATA = Path(__file__).parent / "data" / "submerged_weight_deckhand_cells.json"
SUMMARY = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "submerged_weight" / "summary.json"

SMALL = {
    "concrete_m": [0.0, 0.05, 0.15],
    "steel_od_m": [0.1143, 0.508, 1.524],
    "wall_m": [0.005, 0.02, 0.04],
    "corrosion_coating_m": [0.0, 0.005, 0.010],
    "corrosion_coating_density_kg_m3": [900.0, 1450.0],
    "concrete_density_kg_m3": [2250.0, 3400.0],
    "contents_density_kg_m3": [0.0, 625.0, 1250.0],
    "water_density_kg_m3": [1000.0, 1050.0],
}


@pytest.fixture(scope="module")
def small():
    return swl.build_table(SMALL, refine=False)


def _row(table, **kw):
    return next(r for r in table if all(r[k] == v for k, v in kw.items()))


def test_no_invariant_breaks(small):
    rep = check(small, swl.invariants())
    assert rep.ok, rep.violations[:3]
    assert all(n > 0 for n in rep.checked.values()), rep.checked


def test_concrete_invariant_catches_a_planted_break(small):
    table = swl.build_table(SMALL, refine=False)
    r = _row(table, concrete_m=0.15, steel_od_m=0.508, wall_m=0.02, corrosion_coating_m=0.005,
             contents_density_kg_m3=625.0)
    r["submerged_weight_n_m"] = -1e6
    rep = check(table, swl.invariants()[1:2])
    assert not rep.ok


def test_sg_invariant_catches_a_planted_break():
    table = swl.build_table(SMALL, refine=False)
    r = _row(table, contents_density_kg_m3=1250.0, steel_od_m=0.508)
    r["specific_gravity"] = 0.0
    rep = check(table, [swl.RisesWithMass("specific_gravity", "contents_density_kg_m3")])
    assert not rep.ok


def test_sg_unchanged_by_density_of_an_absent_layer(small):
    """With no concrete, the concrete density must not move SG (RisesWithMass checks b == a)."""
    a = swl.cell(0.0, 0.508, 0.02, 0.005, 900.0, 2250.0, 625.0, 1025.0)
    b = swl.cell(0.0, 0.508, 0.02, 0.005, 900.0, 3400.0, 625.0, 1025.0)
    assert a["specific_gravity"] == b["specific_gravity"]


def test_light_coating_under_concrete_still_adds_weight():
    """Physics, not a break: under concrete, a thicker 900 kg/m3 coating pushes the
    concrete ring outward, so the weight rises although the coating is lighter than water."""
    a = swl.cell(0.04, 0.1143, 0.005, 0.0, 900.0, 2250.0, 0.0, 1000.0)["submerged_weight_n_m"]
    b = swl.cell(0.04, 0.1143, 0.005, 0.003, 900.0, 2250.0, 0.0, 1000.0)["submerged_weight_n_m"]
    assert b > a
    # Without concrete the same coating lowers the weight.
    c = swl.cell(0.0, 0.1143, 0.005, 0.0, 900.0, 2250.0, 0.0, 1000.0)["submerged_weight_n_m"]
    d = swl.cell(0.0, 0.1143, 0.005, 0.003, 900.0, 2250.0, 0.0, 1000.0)["submerged_weight_n_m"]
    assert d < c


@pytest.mark.parametrize("inputs, w, sg", [
    ((0.0, 0.508, 0.02, 0.0, 900.0, 2250.0, 0.0, 1025.0), 323.202, 1.15859),
    ((0.05, 0.3239, 0.0127, 0.0, 900.0, 3400.0, 0.0, 1025.0), 1496.02, 2.05421),
    ((0.1, 0.762, 0.02, 0.005, 900.0, 2250.0, 625.0, 1025.0), 4792.21, 1.64227),
    ((0.0, 1.524, 0.005, 0.0, 900.0, 2250.0, 0.0, 1050.0), -16952.2, 0.0977908),
    ((0.0, 0.1143, 0.005, 0.01, 1450.0, 2250.0, 1250.0, 1000.0), 153.564, 2.10504),
])
def test_hand_cells(inputs, w, sg):
    row = swl.cell(*inputs)
    assert row["submerged_weight_n_m"] == pytest.approx(w, rel=5e-6, abs=0)
    assert row["specific_gravity"] == pytest.approx(sg, rel=5e-6, abs=0)
    assert row["f109_submerged_weight_n_m"] == pytest.approx(row["submerged_weight_n_m"], rel=1e-12, abs=0)


def test_hand_cell_masses_bare_20_in():
    row = swl.cell(0.0, 0.508, 0.02, 0.0, 900.0, 2250.0, 0.0, 1025.0)
    assert row["steel_mass_kg_m"] == pytest.approx(240.696, rel=5e-6, abs=0)
    assert row["buoyancy_n_m"] / swl.G == pytest.approx(207.750, rel=5e-6, abs=0)
    assert row["sinks"] is True
    assert swl.cell(0.0, 1.524, 0.005, 0.0, 900.0, 2250.0, 0.0, 1050.0)["sinks"] is False


def test_deckhand_tool_matches_the_table():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    assert len(doc["cells"]) == 24
    for c in doc["cells"]:
        row = swl.cell(**c["inputs"])
        # The tool is a port of the F109 function: equal to the last bit.
        assert c["submerged_weight_n_per_m"] == row["f109_submerged_weight_n_m"]
        assert c["submerged_weight_n_per_m"] == pytest.approx(row["submerged_weight_n_m"], rel=1e-12, abs=0)
        assert c["coated_diameter_m"] == pytest.approx(row["outer_diameter_m"], rel=1e-15, abs=0)
        assert (c["submerged_weight_n_per_m"] < 0) == (not row["sinks"]) == bool(c["warnings"])
    live = doc["live_check"]
    assert swl.cell(**live["inputs"])["f109_submerged_weight_n_m"] == live["submerged_weight_n_per_m"]


def test_every_accepted_probe_has_a_known_cause():
    for p in swl.range_probes():
        if not p["refused"]:
            assert (p["function"], p["input"], repr(p["value"])) in swl.KNOWN_CAUSES, p


def test_numpy_inputs_equal_floats():
    a = swl.cell(np.float64(0.05), np.float64(0.508), np.float32(0.02), np.int64(0),
                 np.int64(900), np.int32(2825), np.int64(625), np.int64(1025))
    b = swl.cell(0.05, 0.508, float(np.float32(0.02)), 0.0, 900.0, 2825.0, 625.0, 1025.0)
    assert a == b


def test_nan_input_is_refused():
    with pytest.raises(ValueError):
        swl.cell(0.05, math.nan, 0.02, 0.0, 900.0, 2825.0, 625.0, 1025.0)


def test_zero_contents_and_zero_layers_are_valid():
    row = swl.cell(0.0, 0.508, 0.02, 0.0, 900.0, 2825.0, 0.0, 1025.0)
    assert row["contents_mass_kg_m"] == 0.0 and row["equivalent_coating_density_kg_m3"] == 0.0
    assert math.isfinite(row["submerged_weight_n_m"])


POINT = {"concrete_m": 0.05, "steel_od_m": 0.508, "wall_m": 0.02, "corrosion_coating_m": 0.005,
         "corrosion_coating_density_kg_m3": 1175.0, "concrete_density_kg_m3": 2825.0,
         "contents_density_kg_m3": 625.0, "water_density_kg_m3": 1025.0}


@pytest.mark.parametrize("axis, bad", [
    ("steel_od_m", math.nan), ("steel_od_m", math.inf), ("steel_od_m", 0.0), ("wall_m", -1.0),
    ("water_density_kg_m3", True), ("concrete_m", np.float64("nan")), ("concrete_m", -0.01),
    ("steel_od_m", np.bool_(True)),
])
def test_lookup_refuses_bad_inputs(small, axis, bad):
    point = dict(POINT, **{axis: bad})
    with pytest.raises(ValueError):
        swl.lookup_weight(small, **point)


def test_lookup_accepts_numpy_and_zero_thickness(small):
    res = swl.lookup_weight(small, ["specific_gravity"], **dict(
        POINT, concrete_m=np.int64(0), corrosion_coating_m=0, contents_density_kg_m3=np.float32(0),
        steel_od_m=np.float64(0.508), water_density_kg_m3=np.int64(1025),
        corrosion_coating_density_kg_m3=900.0, concrete_density_kg_m3=2250.0))
    assert not res.outside_grid
    assert math.isfinite(res.values["specific_gravity"])


def test_lookup_is_exact_on_nodes_and_linear_in_densities(small):
    """SG is linear in each layer density, so interpolation along a density axis is exact."""
    p = dict(POINT, concrete_m=0.05, corrosion_coating_m=0.005, wall_m=0.02,
             corrosion_coating_density_kg_m3=1175.0, concrete_density_kg_m3=3000.0,
             contents_density_kg_m3=900.0, water_density_kg_m3=1000.0)
    res = swl.lookup_weight(small, ["specific_gravity"], **p)
    assert res.values["specific_gravity"] == pytest.approx(swl.cell(**p)["specific_gravity"], rel=1e-12, abs=0)


def test_published_summary():
    s = json.loads(SUMMARY.read_text(encoding="utf-8"))
    assert s["breaks_total"] == 0
    assert s["cells"] == s["cells_that_sink"] + s["cells_that_float"]
    assert s["deckhand"]["cells"] == s["deckhand"]["equal_to_f109_column"] == 24
    assert s["deckhand"]["cells_not_table_nodes"] == 0
    for h in s["hand_cells"]:
        assert h["rel_diff_w"] < 5e-6 and h["rel_diff_sg"] < 5e-6
    for p in s["range_probes"]:
        assert p["refused"] or p["known_cause_issue"] is not None


# --- Review round: equivalent density, F109 tolerance, NaN coverage, booleans ---

@pytest.mark.parametrize("concrete_m, coating_m", [
    (0.025, 0.0),     # first concrete interval, no coating
    (0.0, 0.0025),    # first coating interval, no concrete
    (0.025, 0.0025),  # both first intervals: a bare corner in the cell
])
def test_equivalent_density_is_not_interpolated_from_the_bare_placeholder(small, concrete_m, coating_m):
    p = dict(POINT, concrete_m=concrete_m, corrosion_coating_m=coating_m,
             corrosion_coating_density_kg_m3=900.0, concrete_density_kg_m3=2250.0)
    res = swl.lookup_weight(small, **p)
    key = "equivalent_coating_density_kg_m3"
    assert res.values[key] == pytest.approx(swl.cell(**p)[key], rel=1e-12, abs=0)


def test_equivalent_density_on_the_review_point():
    """The reviewer's point: 2.5 mm of 900 kg/m3 coating only must give 900, not 450."""
    table = swl.build_table({"concrete_m": [0.0, 0.025], "steel_od_m": [0.2191, 0.3239],
                             "wall_m": [0.005, 0.0127], "corrosion_coating_m": [0.0, 0.005]},
                            refine=False)
    p = dict(zip(swl.AXES, (0, .3239, .005, .0025, 900, 2250, 625, 1050)))
    res = swl.lookup_weight(table, **p)
    assert res.values["equivalent_coating_density_kg_m3"] == pytest.approx(900.0, rel=1e-12)


def test_equivalent_density_helper_equals_the_cell_column(small):
    for r in small:
        rho = swl.equivalent_coating_density(r["steel_od_m"], r["corrosion_coating_m"],
                                             r["corrosion_coating_density_kg_m3"], r["concrete_m"],
                                             r["concrete_density_kg_m3"])
        assert rho == pytest.approx(r["equivalent_coating_density_kg_m3"], rel=1e-12, abs=0)


def test_f109_rule_uses_the_buoyancy_limit_only():
    """At the maximum-SG node W = 629.686 N/m and B = 100.659 N/m: an error of 2e-12 B must fail."""
    r = swl.cell(0, .1143, .04, 0, 900, 2250, 1250, 1000)
    w, b = r["submerged_weight_n_m"], r["buoyancy_n_m"]
    assert w > 6 * b
    assert not swl._close(w + 2e-12 * b, w, b)
    assert swl._close(w + 0.5e-12 * b, w, b)
    rule = next(i for i in swl.invariants() if i.name.startswith("single-coating"))
    table = swl.build_table(SMALL, refine=False)
    row = _row(table, concrete_m=0.0, steel_od_m=0.1143, wall_m=0.04, corrosion_coating_m=0.0,
               contents_density_kg_m3=1250.0, water_density_kg_m3=1000.0)
    row["f109_submerged_weight_n_m"] = row["submerged_weight_n_m"] + 2e-12 * row["buoyancy_n_m"]
    assert not check(table, [rule]).ok


@pytest.mark.parametrize("column", [
    "steel_mass_kg_m", "corrosion_coating_mass_kg_m", "concrete_mass_kg_m",
    "contents_mass_kg_m", "equivalent_coating_density_kg_m3", "outer_diameter_m",
])
@pytest.mark.parametrize("bad", [math.nan, math.inf, None])
def test_no_nan_covers_every_numeric_output(column, bad):
    table = swl.build_table(SMALL, refine=False)
    table[0][column] = bad
    assert not check(table, swl.invariants()).ok


def test_no_nan_flags_a_fully_missing_column():
    table = swl.build_table(SMALL, refine=False)
    for r in table:
        del r["concrete_mass_kg_m"]
    rep = check(table, swl.invariants())
    assert not rep.ok
    assert sum(v.invariant == "no NaN" for v in rep.violations) == len(table)


def test_bookkeeping_rules_report_a_missing_weight_instead_of_raising():
    table = swl.build_table(SMALL, refine=False)
    del table[0]["submerged_weight_n_m"]
    del table[1]["outer_diameter_m"]
    rep = check(table, swl.invariants()[:1] + swl.invariants()[-3:])
    names = {v.invariant for v in rep.violations}
    assert {"no NaN", "single-coating F109 function = layered build-up",
            "outer diameter = OD + 2 coating + 2 concrete", "sinks = W > 0"} <= names


@pytest.mark.parametrize("bad", [True, np.bool_(True)])
def test_cell_refuses_booleans(bad):
    with pytest.raises(ValueError):
        swl.cell(0, bad, .02, 0, 900, 2250, 0, 1025)


def test_equivalent_density_accepts_numpy_integers():
    a = swl.equivalent_coating_density(np.float64(0.508), np.int32(0), np.int32(900),
                                       np.float32(0.05), np.int64(2250))
    assert a == pytest.approx(2250.0, rel=1e-12)
    assert swl.equivalent_coating_density(0.508, 0, 900, 0, 2250) == 0.0
