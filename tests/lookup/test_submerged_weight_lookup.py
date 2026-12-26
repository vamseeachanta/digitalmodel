"""Submerged weight lookup table (P14 module 17): invariants, hand cells, Deckhand tool."""

from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.lookup import check
from digitalmodel.lookup import submerged_weight as swl
from digitalmodel.subsea.on_bottom_stability import dnv_rp_f109 as f109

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
    n_equal = 0
    for c in doc["cells"]:
        row = swl.cell(**c["inputs"])
        ta = c["tool_arguments"]
        # The tool is a port of the F109 function: equal to the last bit at its own arguments.
        assert c["submerged_weight_n_per_m"] == f109.submerged_weight_per_meter(
            ta["outside_diameter_m"], ta["wall_thickness_m"], ta["steel_density_kg_m3"],
            ta["coating_density_kg_m3"], ta["coating_thickness_m"], ta["contents_density_kg_m3"],
            ta["water_density_kg_m3"])
        # The table's equivalent density can differ from the one the tool was given in
        # the last bit (both layers); the F109 column then differs by under 1e-15 B.
        assert abs(c["submerged_weight_n_per_m"] - row["f109_submerged_weight_n_m"]) <= 1e-15 * row["buoyancy_n_m"]
        if c["kind"] != "both":
            assert c["submerged_weight_n_per_m"] == row["f109_submerged_weight_n_m"]
        n_equal += c["submerged_weight_n_per_m"] == row["f109_submerged_weight_n_m"]
        assert c["submerged_weight_n_per_m"] == pytest.approx(row["submerged_weight_n_m"], rel=1e-12, abs=0)
        assert c["coated_diameter_m"] == pytest.approx(row["outer_diameter_m"], rel=1e-15, abs=0)
        assert (c["submerged_weight_n_per_m"] < 0) == (not row["sinks"]) == bool(c["warnings"])
    assert n_equal == 20
    live = doc["live_check"]
    assert swl.cell(**live["inputs"])["f109_submerged_weight_n_m"] == live["submerged_weight_n_per_m"]


def test_every_probe_is_refused_with_value_error():
    for p in swl.range_probes():
        assert p["refused"] and p["error"] is None and p["weight_n_m"] is None, p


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
    assert s["deckhand"]["cells"] == s["deckhand"]["equal_to_f109_at_tool_arguments"] == 24
    assert s["deckhand"]["equal_to_f109_column"] == 20
    assert s["deckhand"]["cells_not_table_nodes"] == 0
    for h in s["hand_cells"]:
        assert h["rel_diff_w"] < 5e-6 and h["rel_diff_sg"] < 5e-6
    for p in s["range_probes"]:
        assert p["refused"] and p["error"] is None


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


# --- Review round 3: wrapped booleans, dropped inputs, tiny layers, probes ---

import datetime  # noqa: E402
from decimal import Decimal  # noqa: E402

WRAPPED = [np.array(True), np.array(True, dtype=object), np.array([True]), np.timedelta64(1),
           np.complex128(1 + 3j), Decimal("1"), "1", np.array([1.0]), [1.0],
           datetime.date(2026, 12, 24),
           # Review round 4: ``.item()`` ignores a mask and turns 0-d time arrays into ints.
           np.ma.masked, np.ma.array(0.508, mask=True), np.ma.array(0.508),
           np.array(np.timedelta64(1, "ns")), np.array(np.timedelta64(1)),
           np.array(np.datetime64(1, "ns")), np.array(1 + 0j), np.array(np.int32(1)).view(np.matrix)]


@pytest.mark.parametrize("bad", [True, np.bool_(True)] + WRAPPED)
def test_cell_refuses_wrapped_booleans_and_non_numbers(bad):
    with pytest.raises((ValueError, TypeError)):
        swl.cell(0.05, bad, 0.02, 0.005, 1175, 2825, 625, 1025)


@pytest.mark.parametrize("bad", [True, np.bool_(True)] + WRAPPED)
def test_lookup_refuses_wrapped_booleans_and_non_numbers(small, bad):
    with pytest.raises((ValueError, TypeError)):
        swl.lookup_weight(small, **dict(POINT, steel_od_m=bad))


def test_zero_d_float_array_is_unwrapped_in_cell_and_lookup(small):
    assert swl.cell(0.05, np.array(0.508), 0.02, 0.005, 1175, 2825, 625, 1025) == \
        swl.cell(0.05, 0.508, 0.02, 0.005, 1175, 2825, 625, 1025)
    a = swl.lookup_weight(small, **dict(POINT, steel_od_m=np.array(0.508)))
    b = swl.lookup_weight(small, **POINT)
    assert a.values == b.values


@pytest.mark.parametrize("key, value", [
    ("steel_density_kg_m3", 9000.0), ("marine_growth_m", 0.1), ("water_density", 1050.0),
])
def test_lookup_refuses_an_input_the_table_does_not_cover(small, key, value):
    with pytest.raises(ValueError):
        swl.lookup_weight(small, **dict(POINT, **{key: value}))


def test_lookup_accepts_a_held_input_at_its_held_value(small):
    a = swl.lookup_weight(small, **dict(POINT, steel_density_kg_m3=7850.0, marine_growth_m=0))
    assert a.values == swl.lookup_weight(small, **POINT).values and a.trusted


@pytest.mark.parametrize("od", [0.1143, 0.508, 1.524])
@pytest.mark.parametrize("layer", ["corrosion_coating_m", "concrete_m"])
@pytest.mark.parametrize("t", [5e-324, 3e-18, 5e-17])
def test_tiny_layer_does_not_crash(od, layer, t):
    p = dict(POINT, steel_od_m=od, wall_m=0.005, concrete_m=0.0, corrosion_coating_m=0.0)
    p[layer] = t
    row = swl.cell(**p)
    want = p["corrosion_coating_density_kg_m3" if layer == "corrosion_coating_m" else "concrete_density_kg_m3"]
    assert row["equivalent_coating_density_kg_m3"] == want
    assert row["f109_submerged_weight_n_m"] == pytest.approx(row["submerged_weight_n_m"], rel=1e-12)


def test_lookup_tiny_coating_density(small):
    res = swl.lookup_weight(small, **dict(POINT, steel_od_m=0.1143, concrete_m=0.0,
                                          corrosion_coating_m=5e-324))
    assert res.values["equivalent_coating_density_kg_m3"] == POINT["corrosion_coating_density_kg_m3"]


@pytest.mark.parametrize("args", [
    (0.508, -0.005, 900, 0, 2250), (0.508, 0, 900, -0.01, 2250), (0.508, -0.508, 900, 0, 2250),
    (0.0, 0.005, 900, 0, 2250), (0.508, 0.005, -900, 0, 2250), (0.508, np.array(True), 900, 0, 2250),
    (0.508, np.timedelta64(1), 900, 0, 2250), (math.nan, 0.005, 900, 0, 2250),
])
def test_equivalent_density_refuses_bad_inputs(args):
    with pytest.raises(ValueError):
        swl.equivalent_coating_density(*args)


def test_all_range_probes_are_refused():
    """#6334, #6335 and #6336 are fixed on main (#6427): every probe is now refused."""
    assert all(p["refused"] and p["error"] is None for p in swl.range_probes())


# --- Review round 4: masked values, 0-d time arrays, buoyancy underflow ---

MASKED_OR_TIME = [np.ma.masked, np.ma.array(0.05, mask=True), np.ma.array(625.0, mask=True),
                  np.array(np.timedelta64(1025, "ns")), np.array(np.datetime64(1, "ns"))]


@pytest.mark.parametrize("axis", ["concrete_m", "contents_density_kg_m3", "water_density_kg_m3",
                                  "corrosion_coating_m"])
@pytest.mark.parametrize("bad", MASKED_OR_TIME)
def test_masked_and_time_arrays_are_refused_on_every_kind_of_axis(small, axis, bad):
    with pytest.raises(ValueError):
        swl.cell(**dict(POINT, **{axis: bad}))
    with pytest.raises(ValueError):
        swl.lookup_weight(small, **dict(POINT, **{axis: bad}))


@pytest.mark.parametrize("bad", [np.ma.masked, np.ma.array(0.0, mask=True)])
def test_masked_held_input_is_refused(small, bad):
    with pytest.raises(ValueError):
        swl.cell(**dict(POINT, marine_growth_m=bad))
    with pytest.raises(ValueError):
        swl.lookup_weight(small, **dict(POINT, marine_growth_m=bad))


def test_masked_equivalent_density_input_is_refused():
    with pytest.raises(ValueError):
        swl.equivalent_coating_density(0.508, np.ma.masked, 900, 0.05, 2250)


def test_numpy_int32_and_object_0d_are_accepted():
    a = swl.cell(**dict(POINT, contents_density_kg_m3=np.array(np.int32(625)),
                        water_density_kg_m3=np.array(1025.0, dtype=object)))
    assert a == swl.cell(**POINT)


@pytest.mark.parametrize("od", [1e-170, 1e-300, 1.6e-162, 2e-162, 1e-160,
                                1.4916681462400412e-154])
def test_cell_refuses_an_od_whose_square_is_subnormal(od):
    # Below 2**-511 m, D**2 is subnormal and the build-up's areas lose their
    # resolution: at 2e-162 the old code gave sinks False and SG 0.
    with pytest.raises(ValueError, match="steel_od_m"):
        swl.cell(0.0, od, od / 10, 0.0, 900, 2250, 0, 1025)


@pytest.mark.parametrize("od", [2.0**-511, 1e-150])
def test_cell_accepts_an_od_at_or_above_the_bound(od):
    row = swl.cell(0.0, od, od / 10, 0.0, 900, 2250, 0, 1025)
    # Bare, empty pipe with wall = OD/10: SG = (1 - 0.8**2) * 7850 / 1025.
    assert row["specific_gravity"] == pytest.approx(2.757073170731707, rel=1e-12)
    assert row["sinks"] is True


def test_cell_refuses_a_subnormal_buoyancy_from_a_tiny_water_density():
    with pytest.raises(ValueError, match="buoyancy"):
        swl.cell(0.0, 0.508, 0.0254, 0.0, 900, 2250, 0, 1e-310)


@pytest.mark.parametrize("rw", [1.119072228267322e-308, 1e-307, 1e-306,
                                6.60596823824275e-306])
def test_cell_refuses_a_specific_gravity_that_overflows(rw):
    # The buoyancy is normal here, but W/B exceeds the float maximum: the old
    # code returned SG inf. At OD 0.508 m bare, SG = 2361.23 / (1.98832 * rw).
    with pytest.raises(ValueError, match="specific_gravity overflows"):
        swl.cell(0.0, 0.508, 0.02, 0.0, 900, 2250, 0, rw)


@pytest.mark.parametrize("rw", [6.605968238242752e-306, 1e-305])
def test_cell_accepts_a_finite_specific_gravity_just_above_overflow(rw):
    row = swl.cell(0.0, 0.508, 0.02, 0.0, 900, 2250, 0, rw)
    # Bare, empty pipe: SG = (OD**2 - ID**2) * 7850 / (OD**2 * rw).
    exact = (0.508**2 - 0.468**2) * 7850 / (0.508**2 * rw)
    assert math.isfinite(row["specific_gravity"])
    assert row["specific_gravity"] == pytest.approx(exact, rel=1e-12)
    assert row["sinks"] is True


# The six inputs of review r6 point 1: a held term at another value, or a key
# the table does not hold. ``cell`` used to accept them, and its F109 column
# then ignored the extra terms.
HELD_CASES = [
    {"steel_density_kg_m3": 9000.0},
    {"marine_growth_m": 0.1, "marine_growth_density_kg_m3": 1300.0},
    {"corrosion_allowance_m": 0.003},
    {"added_mass_kg_m": 50.0},
    {"absorption_mass_fraction": 0.03},
    {"field_joint_fraction": 0.05, "field_joint_m": 0.05, "field_joint_density_kg_m3": 1000.0},
    {"water_density": 1050.0},
    {"steel_density_kg_m3": np.int32(9000)},
    {"steel_density_kg_m3": np.float64("nan")},
    {"marine_growth_m": None},
]


@pytest.mark.parametrize("extra", HELD_CASES)
def test_cell_and_lookup_refuse_a_held_input_off_its_value_or_an_unknown_key(small, extra):
    with pytest.raises(ValueError):
        swl.cell(**dict(POINT, **extra))
    with pytest.raises(ValueError):
        swl.lookup_weight(small, **dict(POINT, **extra))


def test_cell_accepts_held_inputs_at_their_held_values():
    held = dict(swl.FIXED, steel_density_kg_m3=np.int32(7850), marine_growth_m=np.array(0.0))
    assert swl.cell(**dict(POINT, **held)) == swl.cell(**POINT)
