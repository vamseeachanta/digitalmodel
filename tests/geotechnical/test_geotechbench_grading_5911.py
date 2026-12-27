"""#5911: grade our geotechnical functions on GeoTechBench-format items.

Items here are synthetic, written for these tests; no benchmark item is copied.
"""
import json
import math

import numpy as np
import pytest

from digitalmodel.geotechnical import geotechbench as gtb


def _item(pid, method, answers):
    return {"problem_id": pid, "method": method, "answers": answers}


def _ans(name, value, tol=1.0):
    return {"name": name, "value": value, "tolerance_pct": tol, "unit": "-"}


def test_grade_uses_relative_tolerance_on_reference():
    item = _item("X", "seepage", [_ans("a", 100.0, 1.0)])
    assert gtb.grade(item, {"a": 100.99})[0]
    assert not gtb.grade(item, {"a": 101.01})[0]


def test_item_passes_only_if_every_quantity_passes():
    item = _item("X", "seepage", [_ans("a", 1.0), _ans("b", 2.0)])
    ok, detail = gtb.grade(item, {"a": 1.0, "b": 3.0})
    assert not ok and [d["pass"] for d in detail] == [True, False]


@pytest.mark.parametrize("given", [float("nan"), None, True, "abc", math.inf])
def test_unusable_answers_fail(given):
    assert not gtb.grade(_item("X", "seepage", [_ans("a", 5.0)]), {"a": given})[0]


def test_missing_quantity_fails():
    assert not gtb.grade(_item("X", "seepage", [_ans("a", 5.0)]), {})[0]


def test_numpy_numbers_are_accepted():
    item = _item("X", "seepage", [_ans("a", 32.0)])
    assert gtb.grade(item, {"a": np.int32(32)})[0]
    assert gtb.grade(item, {"a": np.float32(32.0)})[0]


def test_verdict_matches_after_normalisation():
    item = _item("X", "seepage", [_ans("v", "Not_Adequate")])
    assert gtb.grade(item, {"v": " not  adequate "})[0]


def test_every_benchmark_method_is_mapped():
    assert set(gtb.COVERAGE) == set(gtb.METHODS)
    assert gtb.COVERAGE["retaining_wall"] is None
    assert gtb.COVERAGE["pile_group"].startswith("pile_group.block_failure_kn")
    assert gtb.COVERAGE["seepage"].startswith("slope_stability.run_seepage")


def test_scripted_cases_call_our_functions():
    q1 = gtb.CASES["GT-001"]()["q_ult_psf"]
    q2 = gtb.CASES["GT-002"]()["q_ult_psf"]
    assert math.isfinite(q1) and q1 > q2 > 0
    d2 = gtb.CASES["GT-016"]()["d_2_ft"]
    assert gtb.CASES["GT-017"]()["total_length_ft"] == pytest.approx(10.0 + d2)
    # Regression pins of today's results; the FHWA references they miss are
    # 13425 psf and 32 ft (NHI-06-089 Ex. 8-1, 9-3), see CAUSES.
    assert q1 == pytest.approx(15887.2, rel=1e-4)
    assert d2 == pytest.approx(39.155, rel=1e-4)


def test_evaluate_reports_accuracy_and_cause_per_miss(tmp_path):
    items = [
        _item("GT-016", "pile_axial", [_ans("d_2_ft", gtb.CASES["GT-016"]()["d_2_ft"])]),
        _item("GT-001", "shallow_bearing", [_ans("q_ult_psf", 1.0)]),
        _item("Z-1", "retaining_wall", [_ans("h", 1.0)]),
    ]
    path = tmp_path / "items.jsonl"
    path.write_text("\n".join(json.dumps(i) for i in items), encoding="utf-8")
    report = gtb.evaluate(gtb.load_items(path))
    assert report["by_method"]["pile_axial"] == {"items": 1, "scripted": 1, "passed": 1}
    assert report["by_method"]["shallow_bearing"]["passed"] == 0
    causes = {m["problem_id"]: m["cause"] for m in report["misses"]}
    assert causes["GT-001"] == gtb.CAUSES["GT-001"]
    assert "missing tool" in causes["Z-1"]


def test_case_that_raises_is_a_miss_not_a_crash(monkeypatch):
    def boom():
        raise ValueError("bad input")

    monkeypatch.setitem(gtb.CASES, "GT-001", boom)
    report = gtb.evaluate([_item("GT-001", "shallow_bearing", [_ans("q_ult_psf", 1.0)])])
    assert "error: bad input" in report["misses"][0]["cause"]
