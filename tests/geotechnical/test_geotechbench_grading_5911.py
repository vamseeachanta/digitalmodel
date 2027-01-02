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


def test_seepage_maps_to_the_existing_solver():
    from digitalmodel.geotechnical import slope_stability

    assert callable(slope_stability.run_seepage)


def test_scripted_cases_call_our_functions():
    q1 = gtb.CASES["GT-001"]()["q_ult_psf"]
    q2 = gtb.CASES["GT-002"]()["q_ult_psf"]
    assert math.isfinite(q1) and q1 > q2 > 0
    d2 = gtb.CASES["GT-016"]()["d_2_ft"]
    assert gtb.CASES["GT-017"]()["total_length_ft"] == pytest.approx(10.0 + d2)
    # Regression pin of today's result; it misses the FHWA reference 13425 psf
    # (NHI-06-089 Ex. 8-1), see CAUSES. Ex. 9-3 (32 ft) is checked below.
    assert q1 == pytest.approx(16050.9, rel=1e-4)  # 15887.2 before dc = 1 + 0.4 k (#6300)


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


def test_clay_alpha_override_gives_adhesion_equal_to_cohesion():
    from digitalmodel.geotechnical.piles import skin_friction_clay

    r = skin_friction_clay(50.0, 100.0, alpha=1.0)
    assert r.unit_friction_kpa == 50.0 and r.alpha == 1.0
    assert skin_friction_clay(50.0, 100.0, alpha=np.int32(1)).unit_friction_kpa == 50.0
    assert skin_friction_clay(50.0, 100.0, alpha=0.4).unit_friction_kpa == pytest.approx(20.0)
    # Default path is unchanged: API alpha = 0.5 * (50/100)^-0.5 = 0.7071.
    assert skin_friction_clay(50.0, 100.0).alpha == pytest.approx(0.70711, rel=1e-4)


@pytest.mark.parametrize("bad", [float("nan"), math.inf, True, "1", 0.0, -0.5, 1.01])
def test_clay_alpha_override_refuses_bad_values(bad):
    from digitalmodel.geotechnical.piles import skin_friction_clay

    with pytest.raises(ValueError):
        skin_friction_clay(50.0, 100.0, alpha=bad)


def test_fhwa_ex_9_3_matches_with_alpha_one():
    # Hand check: 80 tons = 160 kips; upper 10 ft x 4 ft x 500 psf = 20 kips;
    # D2 = 140 kips / (4 ft x 1100 psf) = 31.82 ft, within 1 % of 32 ft.
    d2 = gtb.CASES["GT-016"]()["d_2_ft"]
    assert d2 == pytest.approx(140000.0 / 4400.0, rel=1e-6)
    # At 712 kN, subtract the upper 20 kips before dividing by 4,400 lbf/ft.
    expected_ft = (712 / (gtb.PSF_KPA * gtb.FT_M**2) - 20000) / 4400
    assert gtb._required_d2_ft(target_kn=np.int32(712), alpha=1.0) == pytest.approx(expected_ft)
    items = [_item("GT-016", "pile_axial", [_ans("d_2_ft", 32.0, 1.0)])]
    assert gtb.evaluate(items)["by_method"]["pile_axial"]["passed"] == 1


def test_method_rates_distinguish_coverage_from_scripted_accuracy(monkeypatch):
    monkeypatch.setitem(gtb.CASES, "GT-001", lambda: {"q": np.int32(10)})
    monkeypatch.setitem(gtb.CASES, "GT-002", lambda: {"q": float("nan")})
    items = [
        _item("GT-001", "shallow_bearing", [_ans("q", np.int32(10), 0)]),
        _item("other", "shallow_bearing", []),
        _item("GT-002", "shallow_bearing", [_ans("q", 10)]),
    ]
    report = gtb.evaluate(items)
    rates = report["rates_by_method"]
    assert set(rates) == set(gtb.METHODS)
    assert rates["shallow_bearing"] == {
        "coverage_pct": pytest.approx(200 / 3), "accuracy_pct": 50,
    }
    assert len(report["misses"]) == 2


def test_method_rates_distinguish_no_data_no_script_and_no_passes():
    report = gtb.evaluate([
        {"method": "pile_axial", "problem_id": "GT-016"},
        _item("other", "seepage", []),
        _item("other", "unknown", []),
    ])
    rates = report["rates_by_method"]
    assert rates["pile_axial"] == {"coverage_pct": 100, "accuracy_pct": 0}
    assert rates["seepage"] == {"coverage_pct": 0, "accuracy_pct": None}
    assert rates["pile_group"] == {"coverage_pct": None, "accuracy_pct": None}
    assert "unknown" not in rates
    assert report["misses"][0]["cause"] == "malformed item: invalid answers"


def test_method_rates_refuse_invalid_batch_containers():
    for bad in ("bad", {}, None, True, np.bool_(True), np.ma.masked, np.nan,
                np.datetime64("2000"), np.timedelta64(1, "ns"), 1j):
        with pytest.raises(ValueError, match="items"):
            gtb.evaluate(bad)


def test_elapsed_time_cannot_score_as_a_number(monkeypatch):
    duration = np.timedelta64(1, "ns")
    for ref, tol, given in [(duration, 0, 1), (1, duration, 1), (1, 0, duration)]:
        monkeypatch.setitem(gtb.CASES, "GT-001", lambda given=given: {"q": given})
        item = _item("GT-001", "shallow_bearing", [_ans("q", ref, tol)])
        assert gtb.evaluate([item])["by_method"]["shallow_bearing"]["passed"] == 0
    with pytest.raises(ValueError, match="target"):
        gtb._required_d2_ft(duration)
