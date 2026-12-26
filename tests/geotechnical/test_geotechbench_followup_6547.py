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


def test_only_pile_group_retaining_wall_settlement_lack_a_tool():
    missing = sorted(m for m, tool in gtb.COVERAGE.items() if tool is None)
    assert missing == ["pile_group", "retaining_wall", "shallow_settlement"]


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
    # 80 short tons = 80 x 8.896443 = 711.71544 kN; D2 pinned at 39.155 ft in #6547.
    assert gtb._required_d2_ft() == pytest.approx(39.155, rel=1e-4)
    assert gtb._required_d2_ft(target_kn=np.int64(712)) == pytest.approx(39.155, rel=1e-3)


def test_numpy_integer_ref_and_tolerance_grade():
    item = _item("X", "seepage", [_ans("a", np.int64(100), np.int32(1))])
    assert gtb.grade(item, {"a": np.int16(101)})[0]
    assert not gtb.grade(item, {"a": np.int64(102)})[0]
