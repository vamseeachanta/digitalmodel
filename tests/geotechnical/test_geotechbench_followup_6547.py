"""Follow-up to #6547: the second reader's after-merge points (#5911).

Items here are synthetic, written for these tests; no benchmark item is copied.
"""
import numpy as np
import pytest

from digitalmodel.geotechnical import geotechbench as gtb
from digitalmodel.geotechnical import slope_stability


def _item(pid, method, answers, **extra):
    return {"problem_id": pid, "method": method, "answers": answers, **extra}


def _ans(name, value, tol=1.0):
    return {"name": name, "value": value, "tolerance_pct": tol, "unit": "-"}


def _causes(items):
    return {m["problem_id"]: m["cause"] for m in gtb.evaluate(items)["misses"]}


# Point 1: seepage has a tool on main.
def test_seepage_maps_to_run_seepage():
    assert callable(slope_stability.run_seepage)
    assert gtb.COVERAGE["seepage"] == "slope_stability.run_seepage (external solver)"
    assert _causes([_item("Z-1", "seepage", [_ans("q", 1.0)])])["Z-1"] == "not scripted"


def test_only_retaining_wall_and_settlement_lack_a_tool():
    missing = sorted(m for m, tool in gtb.COVERAGE.items() if tool is None)
    assert missing == ["retaining_wall", "shallow_settlement"]


# Point 2: a quantity the case does not produce is reported as missing.
def test_absent_quantity_is_reported_as_missing_not_formula():
    item = _item("GT-001", "shallow_bearing", [_ans("zz", 1.0)])
    assert _causes([item])["GT-001"] == "missing quantity: zz"


def test_missing_quantity_lists_only_absent_names():
    item = _item("GT-001", "shallow_bearing",
                 [_ans("q_ult_psf", 1.0), _ans("zz", 1.0), _ans("yy", np.int64(2))])
    assert _causes([item])["GT-001"] == "missing quantity: zz, yy"


def test_present_but_wrong_quantity_keeps_reviewed_cause(monkeypatch):
    # NaN is a given value, not a missing one: the reviewed cause stands.
    monkeypatch.setitem(gtb.CASES, "GT-001", lambda: {"q_ult_psf": float("nan")})
    item = _item("GT-001", "shallow_bearing", [_ans("q_ult_psf", 13425.0)])
    assert _causes([item])["GT-001"] == gtb.CAUSES["GT-001"]


# N1: an item with no answers cannot pass.
def test_empty_answers_fail():
    assert gtb.grade(_item("X", "seepage", []), {"a": 1.0}) == (False, [])
    report = gtb.evaluate([_item("GT-016", "pile_axial", [])])
    assert report["by_method"]["pile_axial"]["passed"] == 0
    assert report["misses"][0]["cause"] == "malformed item: no answers"


# N2: a malformed item is a miss, not a crash of the whole run.
@pytest.mark.parametrize("answers", [
    [{"name": "q_ult_psf", "value": 1.0, "unit": "-"}],            # tolerance missing
    [{"name": "q_ult_psf", "value": None, "tolerance_pct": 1.0}],  # ref None
    [{"name": "q_ult_psf", "value": 1.0, "tolerance_pct": None}],  # tolerance None
])
def test_malformed_scripted_item_is_a_miss(answers):
    cause = _causes([_item("GT-001", "shallow_bearing", answers)])["GT-001"]
    assert cause.startswith("malformed item:")


def test_item_without_answers_column_is_a_miss():
    item = {"problem_id": "GT-001", "method": "shallow_bearing"}
    assert _causes([item])["GT-001"].startswith("malformed item:")


@pytest.mark.parametrize("drop", ["method", "problem_id"])
def test_item_without_key_column_is_a_miss(drop):
    item = _item("GT-001", "shallow_bearing", [_ans("q_ult_psf", 1.0)])
    del item[drop]
    report = gtb.evaluate([item, _item("Z-1", "seepage", [_ans("q", 1.0)])])
    assert report["misses"][0]["cause"] == f"malformed item: missing {drop}"
    assert report["misses"][1]["problem_id"] == "Z-1"


# N3: a UTF-8 file with a byte-order mark loads.
def test_load_items_accepts_bom(tmp_path):
    path = tmp_path / "items.jsonl"
    path.write_text('{"problem_id": "Z-1"}\r\n\r\n', encoding="utf-8-sig")
    assert gtb.load_items(path) == [{"problem_id": "Z-1"}]


# N5: a misspelt method is flagged, not counted as a missing tool.
def test_unknown_method_is_flagged():
    assert _causes([_item("Z-1", "seepge", [_ans("q", 1.0)])])["Z-1"] == "unknown method: seepge"


# N6: a reused problem ID from another family is not graded with our script.
def test_other_family_is_not_scripted():
    item = _item("GT-001", "shallow_bearing", [_ans("q_ult_psf", 1.0)], family="x.other")
    report = gtb.evaluate([item])
    assert report["by_method"]["shallow_bearing"]["scripted"] == 0
    assert report["misses"][0]["cause"] == "not scripted"


def test_matching_family_is_scripted():
    item = _item("GT-001", "shallow_bearing", [_ans("q_ult_psf", 1.0)],
                 family="gt_cited.fhwa_ex_8_1")
    assert gtb.evaluate([item])["by_method"]["shallow_bearing"]["scripted"] == 1


# N8: Brinch Hansen with depth factors is a recognised method, not a wrong formula.
@pytest.mark.parametrize("pid", ["GT-001", "GT-002"])
def test_bearing_cause_says_different_method(pid):
    assert gtb.CAUSES[pid].startswith("different method")
    assert "wrong formula" not in gtb.CAUSES[pid]


# N9: an unreachable target raises instead of returning the search bound.
def test_unreachable_pile_target_raises():
    with pytest.raises(ValueError, match="not reached"):
        gtb._required_d2_ft(target_kn=1e9)


@pytest.mark.parametrize("target", [float("nan"), -1.0])
def test_bad_pile_target_raises(target):
    with pytest.raises(ValueError):
        gtb._required_d2_ft(target_kn=target)


def test_default_pile_target_unchanged():
    # 80 short tons = 80 x 8.896443 = 711.71544 kN. FHWA Ex. 9-3 takes adhesion =
    # cohesion (alpha = 1, #6704): D2 = 140 kips / (4 ft x 1100 psf) = 31.818 ft
    # (FHWA answer 32 ft; #6547 pinned 39.155 ft with the API alpha).
    assert gtb._required_d2_ft() == pytest.approx(31.818, rel=1e-4)
    # At the tip the extra resistance is 4 ft x 1100 psf = 4400 lbf/ft, so 712 kN adds
    # (712 - 711.71544) kN / 0.0044482 kN/lbf / 4400 lbf/ft = 0.014539 ft: 31.83272 ft.
    assert gtb._required_d2_ft(target_kn=np.int64(712)) == pytest.approx(31.83272, rel=1e-4)


def test_numpy_integer_ref_and_tolerance_grade():
    item = _item("X", "seepage", [_ans("a", np.int64(100), np.int32(1))])
    assert gtb.grade(item, {"a": np.int16(101)})[0]
    assert not gtb.grade(item, {"a": np.int64(102)})[0]

@pytest.mark.parametrize("target", [True, np.bool_(True), "712", None, 10**400])
def test_pile_target_requires_a_real_finite_scalar(target):
    with pytest.raises(ValueError, match="target"):
        gtb._required_d2_ft(target)


def test_pile_search_includes_both_endpoints():
    upper = gtb._clay_shaft_kn(0, 10, 500, 0, 120)
    maximum = upper + gtb._clay_shaft_kn(10, 500, 1100, 1200, 130)
    assert gtb._required_d2_ft(upper) == 0
    assert gtb._required_d2_ft(upper / 2) == 0
    assert gtb._required_d2_ft(maximum) == 500
    with pytest.raises(ValueError, match="not reached"):
        gtb._required_d2_ft(np.nextafter(maximum, np.inf))


@pytest.mark.parametrize("method, cause", [
    ("seepge", "unknown method: seepge"),
    ("seepage", "not scripted"),
    ("pile_group", "not scripted"),
    ("retaining_wall", "missing tool"),
])
def test_reused_id_cannot_credit_another_method(method, cause):
    q = gtb.CASES["GT-001"]()["q_ult_psf"]
    item = _item("GT-001", method, [_ans("q_ult_psf", q)], family="gt_cited.fhwa_ex_8_1")
    report = gtb.evaluate([item])
    assert report["by_method"][method] == {"items": 1, "scripted": 0, "passed": 0}
    assert report["misses"][0]["cause"] == cause


@pytest.mark.parametrize("bad", [
    None, "bad", {"problem_id": [], "method": "seepage"},
    {"problem_id": "GT-001", "method": {}},
    _item("GT-001", "shallow_bearing", [_ans(1, 1)]),
    _item("GT-001", "shallow_bearing", [_ans("", 1)]),
    _item("GT-001", "shallow_bearing", [_ans("q_ult_psf", 10**400)]),
])
def test_malformed_row_does_not_stop_batch(bad):
    report = gtb.evaluate([bad, _item("Z", "seepage", [])])
    first, second = report["misses"]
    assert first["cause"].startswith("malformed item:")
    assert second["problem_id"] == "Z"


@pytest.mark.parametrize("ref, tol, given", [
    (True, 1, 1), (np.bool_(False), 1, 0), (np.inf, 1, 1),
    (1, True, 1), (1, np.inf, 2), (1, -1, 1),
    ("true", 1, True), ("nan", 1, np.nan), ("", 1, ""),
    (1, 1, 10**400), (1e308, 2, 0), (1e308, 100, -1e308),
    (2**60, 0, 2**60 + 1),
])
def test_invalid_or_out_of_tolerance_values_never_pass(ref, tol, given):
    assert not gtb.grade({"answers": [_ans("a", ref, tol)]}, {"a": given})[0]


def test_large_numpy_integers_at_tolerance_limit():
    ref = np.int64(5 * 10**18)
    item = {"answers": [_ans("a", ref, np.int64(10))]}
    assert gtb.grade(item, {"a": 55 * 10**17})[0]
    assert not gtb.grade(item, {"a": 55 * 10**17 + 1})[0]



def test_grade_rejects_malformed_containers():
    item = {"answers": [_ans("a", 1)]}
    assert gtb.grade(item, "bad") == (False, [])
    assert gtb.grade({"answers": None}, {}) == (False, [])
    assert gtb.grade(None, {}) == (False, [])


def test_bad_json_line_is_a_miss_and_preserves_following_item(tmp_path):
    path = tmp_path / "items.jsonl"
    path.write_text('{"bad":\n{"problem_id": "Z", "method": "seepage"}\n', encoding="utf-8-sig")
    first, second = gtb.evaluate(gtb.load_items(path))["misses"]
    assert first["cause"] == "malformed item: invalid JSON on line 1"
    assert second["problem_id"] == "Z"


@pytest.mark.parametrize("limit, direction", [(0.99, 0), (1.01, 2)])
def test_decimal_tolerance_is_inclusive(limit, direction):
    item = {"answers": [_ans("a", 1)]}
    assert gtb.grade(item, {"a": limit})[0]
    assert not gtb.grade(item, {"a": np.nextafter(limit, direction)})[0]


@pytest.mark.parametrize("field", ["family", "answers"])
def test_array_field_is_a_miss(field):
    item = _item("GT-001", "shallow_bearing", [_ans("q_ult_psf", 1)])
    item[field] = np.array([1, 2])
    assert len(gtb.evaluate([item])["misses"]) == 1
