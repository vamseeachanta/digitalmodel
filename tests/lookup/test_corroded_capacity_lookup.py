"""Corroded-pipe remaining-strength lookup table (pilot P14, module 27).

The small grids below run in a few seconds. On main the only invariant break
is at a through-wall defect (d = t): DNV-RP-F101 Part B returns a positive
capacity (issue #6035, d/t clamped at 0.999). The tests check that every break
has that cause, not that the break exists, so they stay green after the module
fix. Original and Modified B31G return 0 at d = t since #6571 (issue #6406), and
a positive B31G pressure there fails the tests.
"""

from __future__ import annotations

import json
import math
from decimal import Decimal
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.asset_integrity import dnv_rp_f101 as f101
from digitalmodel.lookup import corroded_capacity as cc
from digitalmodel.lookup.invariants import check
from digitalmodel.lookup.table import lookup, spread

DOCS = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "corroded_capacity"

# Hand calculation in docs/lookup/corroded_capacity/README.md (Table 3), written
# without the repository code. Inputs: d/t, L/sqrt(Dt), D/t, D (in), SMYS (psi).
HAND = [
    ((0.5, 1.0, 50.0, 24.0, 52_000.0), "b31g_pf_psi", 2029.5886999358),
    ((0.6, 5.0, 40.0, 48.0, 60_000.0), "b31g_pf_psi", 1320.0),
    ((0.4, 3.0, 30.0, 24.0, 65_000.0), "mb31g_pf_psi", 3813.5709632971),
    ((0.7, 10.0, 15.0, 4.5, 42_000.0), "mb31g_pf_psi", 3090.9398814564),
    ((0.5, 2.0, 20.0, 24.0, 70_000.0), "dnvb_cap_psi", 6536.2341490939),
    ((0.3, 2.0, 30.0, 24.0, 65_000.0), "dnva_normal_psi", 3013.4151659058),
    # Through-wall (d = t): 0 since #6571 (#6406). The area formulas alone give
    # 829.0762 (Modified B31G) and 1412.9737 (B31G) here.
    ((1.0, 2.0, 50.0, 24.0, 65_000.0), "mb31g_pf_psi", 0.0),
    ((1.0, 2.0, 50.0, 24.0, 65_000.0), "b31g_pf_psi", 0.0),
]


@pytest.fixture(scope="module")
def table():
    return cc.build_table(
        [0.0, 0.3, 0.8, 0.8 * (1 + cc.PROBE), 0.85 * (1 + cc.PROBE), 0.999, 1.0],
        [0.05, 1.0, math.sqrt(20.0) * (1 - cc.PROBE), math.sqrt(20.0) * (1 + cc.PROBE), 10.0],
        [5.0, 30.0, 150.0], [4.5, 48.0], [42_000.0, 65_000.0, 80_000.0], refine=False)


def test_every_break_has_a_known_cause(table):
    report = check(table, cc.invariants())
    for v in report.violations:
        assert v.invariant in cc.KNOWN_CAUSES, v.invariant
        (c,) = v.cells
        assert c["d_t"] == 1.0


def test_b31g_through_wall_is_zero(table):
    rows = [r for r in table if r["d_t"] == 1.0]
    assert rows
    for r in rows:
        assert r["b31g_pf_psi"] == 0.0 and not r["b31g_refused"]
        assert r["mb31g_pf_psi"] == 0.0 and not r["mb31g_refused"]


def test_part_a_is_zero_at_and_beyond_the_depth_limit(table):
    for r in table:
        for sc in cc.SAFETY_CLASSES:
            if r["d_t"] == 1.0 or r[f"dnva_limit_{sc}"]:
                assert r[f"dnva_{sc}_psi"] == 0.0


def test_zero_depth_gives_intact(table):
    rows = [r for r in table if r["d_t"] == 0.0]
    assert rows
    for r in rows:
        assert r["b31g_pf_psi"] == pytest.approx(r["b31g_intact_psi"], rel=1e-12, abs=0)
        assert r["mb31g_pf_psi"] == pytest.approx(r["mb31g_intact_psi"], rel=1e-12, abs=0)
        assert r["dnvb_cap_psi"] == pytest.approx(r["dnvb_intact_psi"], rel=1e-12, abs=0)


def test_part_a_zero_depth_is_gamma_m_intact_without_sizing_allowance():
    # epsilon_d = 0 at StD[d/t] <= 0.04, so a zero-depth reading has no allowance.
    r = f101.dnv_f101_psf(24.0, 0.8, 0.0, 5.0, 77_600.0, std_rel_depth=0.04, edition="2010",
                          safety_class="normal", measurement_method="relative")
    assert r.allowable_pressure_psi == pytest.approx(0.74 * r.intact_pressure_psi, rel=1e-12)


def test_ratios_do_not_depend_on_size_or_grade(table):
    by_key = {}
    for r in table:
        k = (r["d_t"], r["L_ratio"])
        by_key.setdefault(k, []).append(r)
    for rows in by_key.values():
        for col in cc.RATIOS:
            vals = [r[col] for r in rows]
            assert max(vals) - min(vals) <= 1e-12 * max(abs(vals[0]), 1.0)


def test_flags_flip_at_the_validity_limits():
    inside = cc.cell(0.8, 1.0, 30.0, 24.0, 65_000.0)
    above = cc.cell(0.8 * (1 + cc.PROBE), 1.0, 30.0, 24.0, 65_000.0)
    assert not inside["b31g_flagged"] and above["b31g_flagged"]
    inside = cc.cell(0.85, 1.0, 30.0, 24.0, 65_000.0)
    above = cc.cell(0.85 * (1 + cc.PROBE), 1.0, 30.0, 24.0, 65_000.0)
    assert not inside["dnv_flagged"] and above["dnv_flagged"]
    r = math.sqrt(20.0)
    assert not cc.cell(0.5, r * (1 - cc.PROBE), 30.0, 24.0, 65_000.0)["b31g_long"]
    assert cc.cell(0.5, r * (1 + cc.PROBE), 30.0, 24.0, 65_000.0)["b31g_long"]


@pytest.mark.parametrize("inputs, col, expected", HAND)
def test_hand_cells(inputs, col, expected):
    got = cc.cell(*inputs)[col]
    if expected == 0.0:
        assert got == 0.0
    else:
        assert got == pytest.approx(expected, rel=1e-10, abs=0)


def test_summary_matches_the_code():
    doc = json.loads((DOCS / "summary.json").read_text(encoding="utf-8"))
    for row in doc["hand_cells"]:
        inputs = {k: row[k] for k in ("d_t", "L_ratio", "D_t", "D_in", "smys_psi")}
        direct = cc.cell(**inputs)
        for col in ("b31g_pf_psi", "mb31g_pf_psi", "dnvb_cap_psi", "dnva_normal_psi"):
            assert row[col] == pytest.approx(direct[col], rel=1e-12, abs=0), col
    assert doc["total_cells"] == doc["full_table"]["cells"] + doc["ratio_table"]["cells"]
    for name in doc["full_table"]["violations"]:
        assert name in cc.KNOWN_CAUSES


def test_deckhand_capture_matches_the_module():
    doc = json.loads((DOCS / "deckhand_capture.json").read_text(encoding="utf-8"))
    res = cc.tool_check(doc["cases"])
    assert res["cases"] == 43
    assert res["mismatches"] == []
    assert res["max_rel_difference"] <= 1e-12
    # The tool refuses d/t above 0.85, where the module returns a flagged number.
    refused = [c for c in doc["cases"] if c.get("refused")]
    assert len(refused) == 3
    for c in refused:
        a = c["args"]
        assert a["defect_depth_in"] / a["wall_thickness_in"] > 0.85


def _capture_with(field, value):
    doc = json.loads((DOCS / "deckhand_capture.json").read_text(encoding="utf-8"))
    case = next(c for c in doc["cases"] if "result" in c)
    case = json.loads(json.dumps(case))
    case["result"][field] = value
    return [case]


@pytest.mark.parametrize("field", sorted(cc.TOOL_FIELDS))
@pytest.mark.parametrize("value", [math.nan, math.inf, -math.inf])
def test_tool_check_counts_a_non_finite_capture_as_a_mismatch(field, value):
    res = cc.tool_check(_capture_with(field, value))
    assert [m["field"] for m in res["mismatches"]] == [field]
    assert res["max_rel_difference"] == math.inf


def test_tool_check_reads_json_nan_as_a_mismatch():
    case = _capture_with("Q", 1.0)[0]
    text = json.dumps([case]).replace('"Q": 1.0', '"Q": NaN')
    res = cc.tool_check(json.loads(text))
    assert len(res["mismatches"]) == 1


def test_range_probes_behave_as_expected():
    unexpected = [p for p in cc.run_range_probes() if p["expected"] != p["got"]]
    assert unexpected == []


def test_range_probe_every_method_refuses_two_t_at_least_d():
    got = {p["method"]: p["got"] for p in cc.run_range_probes() if p["probe"] == "D/t 1.01"}
    assert got == {"b31g": "refuse", "mb31g": "refuse", "dnvb": "refuse", "dnva": "refuse"}


def test_numpy_inputs_match_floats():
    assert all(v == 0.0 for v in cc.numpy_probe().values())
    b = cc.cell(0.4, 3.0, 30.0, 24.0, 65_000.0)
    for typ in (np.int64, np.int32):
        a = cc.cell(np.float64(0.4), typ(3), typ(30), typ(24), typ(65_000))
        for col in ("b31g_pf_psi", "mb31g_pf_psi", "dnvb_cap_psi", "dnva_normal_psi"):
            assert a[col] == b[col]
    a = cc.cell(np.float32(0.5), 3, 30, 24, 65_000)
    assert a["dnvb_cap_psi"] == cc.cell(0.5, 3.0, 30.0, 24.0, 65_000.0)["dnvb_cap_psi"]


_NOT_REAL = [np.True_, np.False_, np.array(True), np.array(0.5), np.array([0.5]), "0.5",
             Decimal("0.5"), 0.5 + 0j, np.complex128(0.5), None,
             np.timedelta64(30), np.timedelta64(30, "ns"), np.timedelta64(30, "s"),
             np.timedelta64(30, "D"), np.datetime64("2026-01-01"), 10**400]


@pytest.mark.parametrize("pos", range(5))
@pytest.mark.parametrize("bad", _NOT_REAL, ids=lambda b: f"{type(b).__name__}:{b!r}")
def test_cell_refuses_non_real_inputs(pos, bad):
    args = [0.5, 1.0, 30.0, 24.0, 65_000.0]
    args[pos] = bad
    with pytest.raises(ValueError):
        cc.cell(*args)


@pytest.mark.parametrize("n", [0, 1, -3, 2.0, True])
def test_depth_axis_needs_two_steps(n):
    with pytest.raises(ValueError):
        cc.depth_axis(n)


@pytest.mark.parametrize("args", [
    (math.nan, 1.0, 30.0, 24.0, 65_000.0),
    (-0.1, 1.0, 30.0, 24.0, 65_000.0),
    (1.1, 1.0, 30.0, 24.0, 65_000.0),
    (True, 1.0, 30.0, 24.0, 65_000.0),
    (0.5, 0.0, 30.0, 24.0, 65_000.0),
    (0.5, math.inf, 30.0, 24.0, 65_000.0),
    (0.5, 1.0, 1.0, 24.0, 65_000.0),
    (0.5, 1.0, math.nan, 24.0, 65_000.0),
    (0.5, 1.0, 30.0, 0.0, 65_000.0),
    (0.5, 1.0, 30.0, 24.0, 64_000.0),
    (0.5, 1.0, 30.0, 24.0, math.nan),
])
def test_unusual_cell_inputs_are_refused(args):
    with pytest.raises(ValueError):
        cc.cell(*args)


def test_lookup_on_a_node_and_nan_point(table):
    pt = {"d_t": 0.3, "L_ratio": 1.0, "D_t": 30.0, "D_in": 48.0, "smys_psi": 65_000.0}
    lr = lookup(table, pt, ["mb31g_pf_psi"])
    assert lr.values["mb31g_pf_psi"] == pytest.approx(cc.cell(**pt)["mb31g_pf_psi"], rel=1e-12)
    with pytest.raises(ValueError):
        lookup(table, dict(pt, d_t=math.nan), ["mb31g_pf_psi"])
    s = spread(table, pt, "mb31g_pf_psi", hold=("smys_psi", "D_in"))
    assert s["min"] <= s["value"] <= s["max"]
    across = lookup(table, dict(pt, d_t=0.8 + 2e-9), ["b31g_pf_psi"])
    assert "b31g_flagged" in across.flag_boundary


def test_ratio_table_is_two_dimensional():
    rt = cc.build_ratio_table(max_cells=1_000, max_passes=2)
    assert {k: len(v) for k, v in rt.axes.items() if len(v) > 1}.keys() == {"d_t", "L_ratio"}
    report = check(rt, cc.invariants())
    assert {v.invariant for v in report.violations} <= set(cc.KNOWN_CAUSES)


@pytest.mark.parametrize("z, key, fraction", [(20, "b31g", 1 / 3), (50, "mb31g", 0.425)])
def test_length_limit_uses_short_branch(z, key, fraction):
    # ORNL/TM-2019/1192, Table 3.1. Equality takes the square-root branch.
    m = math.sqrt(17 if z == 20 else 1 + 0.6275 * z - 0.003375 * z**2)
    limit = math.sqrt(z)
    for diameter in (4.5, 24, 48):
        for ratio in cc.SLENDERNESS_NODES:
            at = cc.cell(0.5, limit, ratio, diameter, 52_000)
            assert not at[f"{key}_long"]
            assert at[f"{key}_rsf"] == pytest.approx((1 - fraction) / (1 - fraction / m))
            above = cc.cell(0.5, math.nextafter(limit, math.inf), ratio, diameter, 52_000)
            assert above[f"{key}_long"]


@pytest.mark.parametrize("length, diameter", [(1e308, 24), (1e-308, 24), (1, 1e308), (1, 1e-308)])
def test_unrepresentable_geometry(length, diameter):
    with pytest.raises(ValueError):
        cc.cell(0.5, length, 30, diameter, 65_000)


def test_lookup_does_not_blend_grades_or_a_leak(table):
    pt = dict(d_t=0.3, L_ratio=1, D_t=30, D_in=48, smys_psi=60_000)
    assert "grade" in lookup(table, pt).flag_boundary
    assert "through_wall" in lookup(table, dict(pt, smys_psi=65_000, d_t=0.9995)).flag_boundary


def test_refused_dnv_columns_are_not_class_order_or_flag_failures():
    for ratio in (1.01, 2):
        t = cc.build_table([0.9], [1], [ratio], [24], [65_000], refine=False)
        assert t[0]["dnva_refused"] and t[0]["dnvb_refused"]
        assert not check(t, cc.invariants()).violations


@pytest.mark.parametrize("key, value", [
    ("d_t", [True]), ("L_ratio", ["1"]), ("D_t", [np.timedelta64(30)]),
    ("D_in", [np.array(24)]), ("smys_psi", ["65000"]), ("D_in", "4"),
    ("ratio_tol", math.nan), ("ratio_tol", -0.1), ("ratio_tol", True),
    ("max_passes", -1), ("max_passes", True), ("max_cells", math.inf),
    ("max_cells", True), ("refine", "false"),
])
def test_sweep_rejects_invalid_axes_and_controls(key, value):
    inputs = dict(d_t=[0.5], L_ratio=[1], D_t=[30], D_in=[24], smys_psi=[65_000])
    with pytest.raises(ValueError, match=key):
        cc.build_table(**{**inputs, key: value})


@pytest.mark.parametrize("count", [np.timedelta64(3), 10**13, 10**400])
def test_impossible_axis_count(count):
    with pytest.raises(ValueError, match="n"):
        cc.depth_axis(count)


@pytest.mark.parametrize("rel", [math.nan, math.inf, -1, True, "1", None])
def test_invalid_comparison_tolerance(rel):
    with pytest.raises(ValueError, match="rel"):
        cc.tool_check(_capture_with("Q", 2), rel=rel)


@pytest.mark.parametrize("value", ["1.0", True, None, [], 10**400])
def test_tool_check_requires_numeric_results(value):
    case = _capture_with("Q", value)[0]
    case["args"].update(defect_depth_in=0, defect_length_in=0)
    assert "Q" in [m["field"] for m in cc.tool_check([case])["mismatches"]]


def test_tool_check_rejects_empty_evidence():
    with pytest.raises(ValueError, match="cases"):
        cc.tool_check([])


def test_tool_check_never_matches_two_infinities(monkeypatch):
    cases = _capture_with("Q", math.inf)
    monkeypatch.setattr(cc, "direct_dnvb", lambda *a, **kw: dict.fromkeys(cc.TOOL_FIELDS.values(), math.inf))
    assert len(cc.tool_check(cases)["mismatches"]) == 3


@pytest.mark.parametrize("bad", [np.timedelta64(24), 10**400, 1e308, 1e-308])
def test_direct_dnvb_rejects_unusable_lengths(bad):
    with pytest.raises(ValueError):
        cc.direct_dnvb(24, 0.5, 0.25, bad, 77_600)


@pytest.mark.parametrize("depth", [0.8 * (1 + 1e-9), 0.85 * (1 + 1e-9)])
def test_flag_check_uses_the_solver_relative_tolerance(depth):
    t = cc.build_table([depth], [1], [30], [24], [65_000], refine=False)
    assert not check(t, cc.invariants()).violations


def test_axis_checks_cannot_be_disabled_by_invalid_switch():
    with pytest.raises(ValueError, match="with_axes"):
        cc.invariants(None)


def test_subnormal_geometry_does_not_change_normalised_length():
    with pytest.raises(ValueError):
        cc.cell(0.5, 1.5, 30, 1e-161, 65_000)


@pytest.mark.skipif(np.finfo(np.longdouble).eps == np.finfo(float).eps,
                    reason="longdouble has no extra precision")
def test_float_conversion_does_not_round_into_range():
    depth = np.nextafter(np.longdouble(1), np.longdouble(2))
    strength = np.nextafter(np.longdouble(65_000), np.longdouble(65_001))
    with pytest.raises(ValueError, match="d_t"):
        cc.cell(depth, 1, 30, 24, 65_000)
    with pytest.raises(ValueError, match="smys_psi"):
        cc.build_table([0.5], [1], [30], [24], [strength])


@pytest.mark.parametrize("change", [{"refused": True}, {"result": {"Q": 1}}, {"args": {}}])
def test_tool_check_requires_one_outcome_and_complete_inputs(change):
    cases = json.loads((DOCS / "deckhand_capture.json").read_text())["cases"]
    refusal = next(c for c in cases if "refused" in c)
    with pytest.raises(ValueError):
        cc.tool_check([{**refusal, **change}])


def test_tool_check_respects_temperature_limit():
    case = _capture_with("Q", math.sqrt(1 + 0.31 * 0.5**2))[0]
    case["args"]["pipe_temperature_c"] = 51
    assert cc.tool_check([case])["mismatches"]


@pytest.mark.skipif(np.finfo(np.longdouble).eps == np.finfo(float).eps,
                    reason="longdouble has no extra precision")
@pytest.mark.parametrize("limit", [20, 50])
def test_wide_length_just_above_branch(limit):
    # ORNL/TM-2019/1192 Table 3.1. A long original B31G defect retains 1 - d/t.
    length = np.nextafter(np.sqrt(np.longdouble(limit)), np.inf)
    for row in (cc.cell(0.5, length, 50, 24, 52_000),
                cc.build_table([0.5], [length], [50], [24], [52_000], refine=False)[0]):
        assert row["z"] > limit
        assert row["b31g_pf_psi"] == pytest.approx(2 * 1.1 * 52_000 / 50 * 0.5)
        if limit == 50:
            assert row["mb31g_long"]


@pytest.mark.skipif(np.finfo(np.longdouble).eps == np.finfo(float).eps,
                    reason="longdouble has no extra precision")
def test_wide_depth_cannot_round_to_through_wall():
    with pytest.raises(ValueError, match="d_t"):
        cc.cell(np.nextafter(np.longdouble(1), 0), 1, 48, 24, 65_000)


@pytest.mark.skipif(np.finfo(np.longdouble).eps == np.finfo(float).eps,
                    reason="longdouble has no extra precision")
def test_wide_depth_above_wall_is_refused():
    with pytest.raises(ValueError, match="d"):
        cc.direct_dnvb(24, 0.5, np.nextafter(np.longdouble(0.5), 1), 6, 77_600)


@pytest.mark.skipif(np.finfo(np.longdouble).eps == np.finfo(float).eps,
                    reason="longdouble has no extra precision")
def test_wide_temperature_requires_derating_above_50():
    with pytest.raises(ValueError, match="temperature"):
        cc.direct_dnvb(24, 0.5, 0.25, 6, 77_600,
                       temperature_c=np.nextafter(np.longdouble(50), 51))


@pytest.mark.parametrize("axis", [bytearray(b"20"), memoryview(b"20")])
def test_binary_axis_is_not_a_list_of_diameter_ratios(axis):
    with pytest.raises(ValueError, match="D_t"):
        cc.build_table([0.5], [1], axis, [24], [52_000], refine=False)


@pytest.mark.parametrize("error", [{"is_error": True}, {"error": "failed"}])
def test_error_with_numeric_capture_cannot_pass(error):
    case = _capture_with("Q", math.sqrt(1 + 0.31 * 0.5**2))[0]
    assert cc.tool_check([{**case, **error}])["mismatches"]


def test_tool_check_cannot_accept_total_loss_as_agreement():
    with pytest.raises(ValueError, match="rel"):
        cc.tool_check(_capture_with("capacity_pressure_psi", 0), rel=1)


@pytest.mark.parametrize("change", [
    {"t_in": 0}, {"d_in": None}, {"b31g_refused": "False", "b31g_pf_psi": math.nan},
    {"b31g_rsf": math.nan}, {"dnvb_rsf": 2.0}, {"through_wall": math.nan},
    {"mb31g_rsf": None}, {"dnva_normal_ratio": True},
])
def test_invalid_capacity_record_does_not_pass(change):
    table = cc.build_table([0.5], [1], [50], [24], [52_000], refine=False)
    table[0].update(change)
    assert not check(table, cc.invariants()).ok
