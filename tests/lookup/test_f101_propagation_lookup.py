"""Propagating buckle and buckle arrestor lookup table (pilot P14).

The small grids below run in well under a second. On main, the only
invariants that break are "propagation below collapse" for the DNV formula
and for the API RP 1111 formula. Both break only below D/t 15, outside the
range DNV states for its formula (see docs/lookup/f101_propagation/README.md).
The tests check that every break has that cause, not that the break exists,
and the modules warn about extrapolation (#6435).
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


def test_every_break_is_below_the_dnv_range_and_has_ratio_at_least_one(table):
    report = check(table, fp.invariants())
    for v in report.violations:
        (c,) = v.cells
        assert c["D_t"] < fp.DT_RANGE[0]
        row = table[table.index[table.key(c)]]
        ratio = row["ppr_over_pc"] if v.invariant == fp.PPR_BELOW_PC else row["api_pp_over_pc"]
        assert ratio >= 1.0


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


@pytest.mark.parametrize("axis", list(fp.axes()))
def test_cell_and_sweep_reject_non_numeric_axes_before_conversion(axis):
    point = dict(D_t=20, smys_mpa=450, alpha_fab=1, depth_m=1000)
    for value in (True, np.bool_(True), str(point[axis]), "", None, [], 10**400, 1e308):
        bad = dict(point, **{axis: value})
        with pytest.raises(ValueError, match=axis):
            fp.cell(**bad)
        with pytest.raises(ValueError, match=axis):
            fp.build_table(**{key: [v] for key, v in bad.items()}, refine=False)


def test_fabrication_factor_cannot_increase_strength():
    with pytest.raises(ValueError, match="alpha_fab"):
        fp.cell(20, 450, 1.2, 0)


@pytest.mark.parametrize("option", [
    {"refine": "False"}, {"ratio_tol": math.nan}, {"ratio_tol": -1},
    {"max_cells": True}, {"max_cells": math.inf},
])
def test_invalid_sweep_controls(option):
    with pytest.raises(ValueError, match=next(iter(option))):
        fp.build_table([20], [450], [1], [0], **option)


def test_custom_grid_cannot_hide_both_dnv_boundaries():
    # Both endpoints are outside, but a trusted False at D/t 30 would be wrong.
    with pytest.raises(ValueError, match="D_t"):
        fp.build_table([15, 45], [450], [1], [0], refine=False)


@pytest.mark.parametrize("code,needed", [("dnv", False), ("api", True)])
def test_depth_rules_detect_inverted_verdict_at_equality(code, needed):
    # Table 4, D/t 20. The DNV and API modules treat equality differently.
    depth = fp.cell(20, 450, 1, 0)[f"{code}_arrestor_depth_m"]
    t = fp.build_table([20], [450], [1], [depth], refine=False)
    flag = f"{code}_arrestor_needed"
    assert t[0][flag] is needed
    assert check(t, fp.invariants()).ok
    t[0][flag] = not needed
    assert any(v.invariant.startswith(f"{code.upper()} arrestor flag")
               for v in check(t, fp.invariants()).violations)


@pytest.mark.parametrize("key", ["p_pr_mpa", "api_p_p_mpa"])
def test_propagation_at_collapse_is_flagged_like_the_modules(key):
    t = fp.build_table([20], [450], [1], [0], refine=False)
    t[0][key] = t[0]["p_c_mpa" if key == "p_pr_mpa" else "api_p_c_mpa"]
    assert _broken(check(t, fp.invariants())) & KNOWN


@pytest.mark.parametrize("change", [
    lambda c: c["result"].update(external_pressure_mpa=str(c["result"]["external_pressure_mpa"])),
    lambda c: c["result"].update(external_pressure_mpa=10**400),
    lambda c: c["result"].update(depth_exceeds_arrestor_limit=np.array([False])),
    lambda c: c.update(is_error=True),
    lambda c: c.update(result=True),
])
def test_invalid_capture_cannot_pass(change):
    case = _capture()["cases"][0]
    change(case)
    assert fp.tool_check([case])["mismatches"]


def test_tool_check_rejects_non_boolean_module_flag(monkeypatch):
    case = _capture()["cases"][0]
    row = fp.cell(case["D_t"], case["smys_mpa"], 1, case["depth_m"])
    monkeypatch.setattr(fp, "cell", lambda *args: dict(row, api_arrestor_needed=0))
    assert fp.tool_check([case])["flags_compared"] == 0


@pytest.mark.parametrize("rel", [math.nan, math.inf, True, -1, "0", 1e308])
def test_tool_check_requires_valid_tolerance(rel):
    with pytest.raises(ValueError, match="rel"):
        fp.tool_check(_capture()["cases"][:1], rel=rel)


def test_empty_capture_is_not_evidence():
    with pytest.raises(ValueError, match="cases"):
        fp.tool_check([])


@pytest.mark.parametrize("options", [{"iters": 0}, {"iters": True}, {"iters": -1},
                                     {"lo": True}, {"hi": math.inf}])
def test_invalid_crossing_controls(options):
    with pytest.raises(ValueError):
        fp.dt_below_crossing(lambda x: 6 / x, **options)


@pytest.mark.parametrize("bad", [math.nan, math.inf, True, None, "1"])
def test_non_numeric_midpoint_cannot_create_a_crossing(bad):
    with pytest.raises(ValueError, match="func"):
        fp.dt_below_crossing(lambda x: bad if 3 < x < 14 else 6 / x)


def test_invalid_invariant_option_cannot_disable_axis_checks():
    with pytest.raises(ValueError, match="with_axes"):
        fp.invariants(with_axes=None)


def test_bisection_must_converge_before_reporting_a_crossing():
    with pytest.raises(ValueError, match="converge"):
        fp.dt_below_crossing(lambda x: 6 / x, iters=1)


def test_captured_error_with_result_cannot_pass():
    case = _capture()["cases"][0]
    case["error"] = "invalid"
    assert fp.tool_check([case])["mismatches"]


def test_depth_free_case_needs_explicit_null_depth():
    case = _capture()["cases"][-2]
    assert case.pop("depth_m") is None
    assert fp.tool_check([case])["mismatches"]


@pytest.mark.parametrize("column", ["t_m", "ppr_over_pc", "api_pp_over_pc", "api_transition_depth_m"])
def test_every_numeric_output_is_checked(column):
    t = fp.build_table([20], [450], [1], [0], refine=False)
    t[0][column] = math.nan
    assert not check(t, fp.invariants()).ok


def test_missing_module_value_is_a_mismatch(monkeypatch):
    case = _capture()["cases"][0]
    row = fp.cell(case["D_t"], case["smys_mpa"], 1, case["depth_m"])
    del row["api_util"]
    monkeypatch.setattr(fp, "cell", lambda *args: row)
    result = fp.tool_check([case])
    assert result["numbers_compared"] == 4
    assert len(result["mismatches"]) == 1


@pytest.mark.parametrize("duration", [np.timedelta64(500, "ns"), np.timedelta64(500, "s"),
                                      np.timedelta64("NaT")])
def test_duration_is_neither_depth_nor_iteration_count(duration):
    with pytest.raises(ValueError, match="depth_m"):
        fp.cell(20, 450, 1, duration)
    with pytest.raises(ValueError, match="iters"):
        fp.dt_below_crossing(lambda x: 6 / x, iters=duration)


@pytest.mark.parametrize("axis", [b"1000", bytearray(b"1000"), memoryview(b"1000")])
def test_binary_axis_cannot_give_a_shallow_water_pass(axis):
    # Table 4. At 1000 m the water pressure exceeds the DNV design resistance.
    assert fp.cell(20, 450, 1, 1000)["dnv_arrestor_needed"]
    with pytest.raises(ValueError, match="depth_m"):
        fp.build_table([20], [450], [1], axis, refine=False)


@pytest.mark.skipif(np.finfo(np.longdouble).eps == np.finfo(float).eps,
                    reason="longdouble has no extra precision")
@pytest.mark.parametrize("axis,value", [("alpha_fab", np.nextafter(np.longdouble(1), 2)),
                                        ("depth_m", np.nextafter(np.longdouble(0), -1))])
def test_wide_inputs_cannot_round_into_range(axis, value):
    point = dict(D_t=20, smys_mpa=450, alpha_fab=1, depth_m=500)
    with pytest.raises(ValueError, match=axis):
        fp.cell(**{**point, axis: value})


@pytest.mark.skipif(np.finfo(np.longdouble).eps == np.finfo(float).eps,
                    reason="longdouble has no extra precision")
def test_wide_diameter_ratio_inside_open_interval():
    for limit in (15, 45):
        inside = np.nextafter(np.longdouble(limit), 30)
        assert fp.cell(inside, 450, 1, 500)["in_dnv_dt_range"]


@pytest.mark.parametrize("change", [{"in_dnv_dt_range": True}, {"sub_arrestors_required": 1}])
def test_invalid_propagation_flags_cannot_pass(change):
    table = fp.build_table([50], [450], [1], [100], refine=False)
    table[0].update(change)
    assert not check(table, fp.invariants()).ok
