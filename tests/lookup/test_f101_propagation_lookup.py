"""Propagating buckle and buckle arrestor lookup table (pilot P14).

The small grids below run in well under a second. On main, the only
invariants that break are "propagation below collapse" for the DNV formula
and for the API RP 1111 formula. Both break only below D/t 15, outside the
range DNV states for its formula (see docs/lookup/f101_propagation/README.md).
The tests check that every break has that cause, not that the break exists,
so they stay green when the modules gain a range check that warns.
"""

from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.lookup import f101_propagation as fp
from digitalmodel.lookup.invariants import check
from digitalmodel.lookup.table import lookup, spread

DOCS = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "f101_propagation"
KNOWN = {fp.PPR_BELOW_PC, fp.API_PP_BELOW_PC}

# Hand calculation in docs/lookup/f101_propagation/README.md (Table 4), written
# without the repository: f_y = 0.96 SMYS, p_pr = 35 f_y alpha_fab (t/D)^2.5,
# p_pr / (1.15 x 1.14), p_e = 1025 x 9.81 x h, p_c the root of the collapse cubic
# with f0 = 0.005, API p_p = 24 SMYS (t/D)^2.4 and 0.80 p_p.
HAND = [
    # D/t, SMYS, alpha_fab, depth: p_pr, DNV util, DNV arrestor depth, p_c, API p_p,
    # API util, API arrestor depth
    ((20.0, 450.0, 1.0, 1000.0),
     (8.452336955, 1.559619880, 641.1818755, 37.35988733, 8.146138054, 1.542947396, 648.1102353)),
    ((30.0, 360.0, 0.93, 150.0),
     (2.282031264, 0.866493349, 173.1115422, 13.97903574, 2.462763629, 0.765546215, 195.9385299)),
    ((45.0, 555.0, 0.85, 500.0),
     (1.166863088, 5.648663020, 88.5165212, 4.714176087, 1.434809329, 4.380046270, 114.1540452)),
    ((15.0, 245.0, 1.0, 2000.0),
     (9.446636713, 2.790926157, 716.6079958, 29.88538695, 8.846231581, 2.841676116, 703.8099763)),
    ((12.0, 450.0, 0.85, 4000.0),
     (25.76425576, 2.046623488, 1954.438627, 58.88077907, 27.75803794, 1.811232124, 2208.441396)),
    ((6.0, 450.0, 1.0, 0.0),
     (171.4642820, 0.0, 13007.02877, 141.7028175, 146.5078026, 0.0, 11656.22357)),
]
HAND_COLS = ("p_pr_mpa", "util", "dnv_arrestor_depth_m", "p_c_mpa", "api_p_p_mpa", "api_util",
             "api_arrestor_depth_m")


@pytest.fixture(scope="module")
def table():
    return fp.build_table([5.0, 6.0, 8.0, 15.0, 30.0, 45.0, 80.0], [245.0, 555.0],
                          [0.85, 1.0], [0.0, 500.0, 2000.0, 4000.0], refine=False)


def _broken(report):
    return {name for name, n in report.counts().items() if n}


def test_only_known_invariants_break(table):
    report = check(table, fp.invariants())
    assert _broken(report) <= KNOWN


def test_every_break_is_below_the_dnv_range_and_has_ratio_above_one(table):
    report = check(table, fp.invariants())
    for v in report.violations:
        (c,) = v.cells
        assert c["D_t"] < fp.DT_RANGE[0]
        row = table[table.index[table.key(c)]]
        ratio = row["ppr_over_pc"] if v.invariant == fp.PPR_BELOW_PC else row["api_pp_over_pc"]
        assert ratio > 1.0


def test_no_break_inside_the_dnv_range(table):
    inside = [r for r in table if r["in_dnv_dt_range"]]
    assert inside
    assert all(r["ppr_over_pc"] < 1.0 and r["api_pp_over_pc"] < 1.0 for r in inside)


@pytest.mark.parametrize("inputs, expected", HAND)
def test_hand_cells(inputs, expected):
    row = fp.cell(*inputs)
    for col, want in zip(HAND_COLS, expected):
        assert row[col] == pytest.approx(want, rel=2e-9, abs=0), col


def test_flags_follow_the_hand_utilisations():
    assert fp.cell(30.0, 360.0, 0.93, 150.0)["dnv_arrestor_needed"] is False
    assert fp.cell(30.0, 360.0, 0.93, 150.0)["api_arrestor_needed"] is False
    assert fp.cell(20.0, 450.0, 1.0, 1000.0)["dnv_arrestor_needed"] is True
    assert fp.cell(20.0, 450.0, 1.0, 1000.0)["api_arrestor_needed"] is True


def test_modules_agree_where_both_apply():
    r = fp.cell(27.0, 413.0, 1.0, 733.0)
    assert r["p_pr_st_mpa"] == pytest.approx(r["p_pr_mpa"], rel=1e-12)
    assert r["util_sub"] == pytest.approx(r["util"], rel=1e-12)
    # pipeline_pressure_dnv takes no fabrication factor: seamless p_pr for a UOE pipe.
    uoe = fp.cell(27.0, 413.0, 0.85, 733.0)
    assert uoe["p_pr_sub_mpa"] == pytest.approx(uoe["p_pr_mpa"] / 0.85, rel=1e-12)


def test_crossings_are_below_the_dnv_range():
    dnv = fp.dt_below_crossing(lambda x: fp.cell(x, 450.0, 1.0, 0.0)["ppr_over_pc"])
    api = fp.dt_below_crossing(lambda x: fp.cell(x, 450.0, 1.0, 0.0)["api_pp_over_pc"])
    assert 6.8 < dnv < 6.85
    assert 5.88 < api < 5.93
    assert fp.cell(dnv * 1.001, 450.0, 1.0, 0.0)["ppr_over_pc"] < 1.0
    assert fp.cell(dnv * 0.999, 450.0, 1.0, 0.0)["ppr_over_pc"] > 1.0


def test_crossing_refuses_a_bracket_without_a_sign_change():
    with pytest.raises(ValueError):
        fp.dt_below_crossing(lambda x: 0.5)


def test_deckhand_capture_matches_cells_except_at_the_limit():
    doc = json.loads((DOCS / "deckhand_capture.json").read_text(encoding="utf-8"))
    res = fp.tool_check(doc["cases"])
    assert res["cases"] == 37
    assert res["max_rel_difference"] <= 1e-12
    for m in res["mismatches"]:
        # Only the arrestor verdict at a ratio of exactly 1 differs.
        assert m["field"] == "depth_exceeds_arrestor_limit"
        assert m["case"]["result"]["external_to_arrestor_limit_ratio"] == pytest.approx(1.0)


def test_numpy_integer_inputs_match_floats():
    a = fp.cell(np.int64(20), np.int64(450), np.int64(1), np.int64(1000))
    b = fp.cell(20.0, 450.0, 1.0, 1000.0)
    for col in HAND_COLS:
        assert a[col] == b[col]


@pytest.mark.parametrize("args", [
    (math.nan, 450.0, 1.0, 100.0),
    (0.0, 450.0, 1.0, 100.0),
    (-20.0, 450.0, 1.0, 100.0),
    (2.0, 450.0, 1.0, 100.0),
    (20.0, math.nan, 1.0, 100.0),
    (20.0, 0.0, 1.0, 100.0),
    (20.0, 450.0, 0.0, 100.0),
    (20.0, 450.0, 1.0, math.nan),
    (20.0, 450.0, 1.0, -1.0),
    (20.0, 450.0, 1.0, math.inf),
])
def test_unusual_inputs_are_refused(args):
    with pytest.raises(ValueError):
        fp.cell(*args)


def test_zero_depth_gives_zero_utilisation():
    r = fp.cell(20.0, 450.0, 1.0, 0.0)
    assert r["util"] == 0.0 and r["api_util"] == 0.0
    assert not r["dnv_arrestor_needed"] and not r["api_arrestor_needed"]


def test_lookup_on_a_node_and_nan_point(table):
    pt = {"D_t": 30.0, "smys_mpa": 555.0, "alpha_fab": 1.0, "depth_m": 500.0}
    lr = lookup(table, pt, ["util"])
    assert lr.values["util"] == pytest.approx(fp.cell(**pt)["util"], rel=1e-12)
    with pytest.raises(ValueError):
        lookup(table, dict(pt, depth_m=math.nan), ["util"])
    s = spread(table, pt, "util", hold=("smys_mpa", "alpha_fab"))
    assert s["min"] <= s["value"] <= s["max"]


def test_summary_hand_cells_and_crossings_match_the_code():
    doc = json.loads((DOCS / "summary.json").read_text(encoding="utf-8"))
    for row in doc["hand_cells"]:
        inputs = {k: row[k] for k in ("D_t", "smys_mpa", "alpha_fab", "depth_m")}
        direct = fp.cell(**inputs)
        for col in HAND_COLS:
            assert row[col] == pytest.approx(direct[col], rel=1e-12, abs=0), col
    first = doc["crossings"][0]
    got = fp.dt_below_crossing(
        lambda x: fp.cell(x, first["smys_mpa"], first["alpha_fab"], 0.0)["ppr_over_pc"])
    assert got == pytest.approx(first["dnv_D_t"], rel=1e-9)


# --- Review round: boolean columns are flags, and the tool comparison refuses bad evidence.
def test_seamless_arrestor_flag_is_a_lookup_boundary_not_a_fraction():
    # UOE pipe at D/t 25, X65: the DNV limit (367.034 x 0.85 = 311.98 m) is below both
    # nodes and the API limit (379.4 m) above both; only the seamless limit, 367.034 m,
    # lies between 312.5 and 375 m. The fraction would be (350 - 312.5) / 62.5 = 0.6.
    t = fp.build_table([25.0], [450.0], [0.85], [312.5, 375.0], refine=False)
    pt = {"D_t": 25.0, "smys_mpa": 450.0, "alpha_fab": 0.85, "depth_m": 350.0}
    lr = lookup(t, pt)
    assert lr.flag_boundary == ["sub_arrestors_required"]
    assert not lr.trusted
    assert "sub_arrestors_required" not in lr.values
    assert fp.cell(**pt)["sub_arrestors_required"] is False
    # Beyond the seamless limit the flag is uniform and reported as a boolean.
    on = lookup(t, dict(pt, depth_m=375.0))
    assert on.trusted and on.flags["sub_arrestors_required"] is True


@pytest.mark.parametrize("lo, hi, x, inside", [(15.0, 16.0, 15.5, True), (40.0, 45.0, 44.0, True),
                                               (45.0, 50.0, 47.0, False)])
def test_dnv_range_flag_is_a_lookup_boundary_at_both_ends(lo, hi, x, inside):
    t = fp.build_table([lo, hi], [450.0], [1.0], [250.0], refine=False)
    pt = {"D_t": x, "smys_mpa": 450.0, "alpha_fab": 1.0, "depth_m": 250.0}
    lr = lookup(t, pt)
    assert "in_dnv_dt_range" not in lr.values
    if lo == 15.0 or hi == 45.0:  # strict range: 15 and 45 are outside it
        assert lr.flag_boundary == ["in_dnv_dt_range"] and not lr.trusted
    else:
        assert lr.trusted and lr.flags["in_dnv_dt_range"] is False
    assert fp.cell(**pt)["in_dnv_dt_range"] is inside


def test_lookup_flags_do_not_change_refinement():
    grid = ([15.0, 30.0, 45.0], [245.0, 555.0], [0.85, 1.0], [0.0, 1000.0, 4000.0])
    t = fp.build_table(*grid, max_cells=400)
    assert t.flags == list(fp.FLAGS) + list(fp.LOOKUP_FLAGS)
    assert not set(fp.LOOKUP_FLAGS) & set(t.outputs)
    from digitalmodel.lookup.table import sweep
    ref = sweep(fp.cell, dict(zip(("D_t", "smys_mpa", "alpha_fab", "depth_m"), grid)),
                flags=fp.FLAGS, refine_tol={"ppr_over_pc": 0.02, "api_pp_over_pc": 0.02},
                axis_scale={"D_t": "log"}, max_cells=400)
    assert t.axes == ref.axes


def _capture():
    return json.loads((DOCS / "deckhand_capture.json").read_text(encoding="utf-8"))


def test_tool_check_counts_218_of_219():
    res = fp.tool_check(_capture()["cases"])
    # 36 depth cases x 5 numbers + 3 numbers for the depth-free case = 183; 36 flags.
    assert (res["numbers_compared"], res["numbers_agree"]) == (183, 183)
    assert (res["flags_compared"], res["flags_agree"]) == (36, 35)
    assert res["values_compared"] == 219 and len(res["mismatches"]) == 1
    (m,) = res["mismatches"]
    assert m["case"]["depth_m"] == pytest.approx(648.1102352968627, rel=1e-15)
    assert m["tool"] is False and m["module"] is True


def _bad(mutate):
    doc = _capture()
    case = doc["cases"][0]
    assert case["depth_m"] is not None
    mutate(case["result"])
    return fp.tool_check([case])


@pytest.mark.parametrize("mutate", [
    lambda r: r.pop("depth_exceeds_arrestor_limit"),
    lambda r: r.update(depth_exceeds_arrestor_limit=None),
    lambda r: r.update(depth_exceeds_arrestor_limit="false"),
    lambda r: r.update(depth_exceeds_arrestor_limit=0),
    lambda r: r.update(propagating_buckle_pressure_mpa=float("nan")),
    lambda r: r.update(arrestor_water_depth_limit_m=float("inf")),
    lambda r: r.update(external_pressure_mpa=None),
    lambda r: r.update(transition_water_depth_m=""),
    lambda r: r.update(external_to_arrestor_limit_ratio=True),
    lambda r: r.pop("transition_water_depth_m"),
], ids=["flag-missing", "flag-none", "flag-string", "flag-int", "number-nan", "number-inf",
        "number-none", "number-empty-string", "number-bool", "number-missing"])
def test_tool_check_refuses_missing_or_invalid_evidence(mutate):
    res = _bad(mutate)
    assert len(res["mismatches"]) == 1
    assert res["values_compared"] == 5
    assert res["max_rel_difference"] == 0.0


def test_tool_check_column_missing_from_every_case():
    cases = _capture()["cases"]
    for c in cases:
        c["result"].pop("arrestor_water_depth_limit_m")
    res = fp.tool_check(cases)
    missing = [m for m in res["mismatches"] if m.get("detail") == "missing"]
    assert len(missing) == 37
    assert res["numbers_compared"] == 183 - 37


def test_tool_check_accepts_numpy_types_and_refuses_nan_depth():
    case = _capture()["cases"][0]
    res = dict(case["result"])
    for k in fp.TOOL_FIELDS:
        res[k] = np.float64(res[k])
    res["depth_exceeds_arrestor_limit"] = np.bool_(res["depth_exceeds_arrestor_limit"])
    ok = fp.tool_check([dict(case, D_t=np.int32(case["D_t"]), smys_mpa=np.int32(case["smys_mpa"]),
                             result=res)])
    assert ok["values_compared"] == 6 and not ok["mismatches"]
    bad = fp.tool_check([dict(case, depth_m=math.nan)])
    assert bad["values_compared"] == 0 and len(bad["mismatches"]) == 1


def test_fabricated_pipe_can_reverse_the_depth_order():
    # Seamless at D/t 15, SMYS 245: DNV 716.61 m is deeper than API 703.81 m.
    # UOE: 716.607996 x 0.85 = 609.116796 m, shallower than API.
    r = fp.cell(15.0, 245.0, 0.85, 625.0)
    assert r["dnv_arrestor_depth_m"] == pytest.approx(716.6079958 * 0.85, rel=1e-9)
    assert r["dnv_arrestor_depth_m"] < r["api_arrestor_depth_m"]
    assert r["dnv_arrestor_needed"] and not r["api_arrestor_needed"]
