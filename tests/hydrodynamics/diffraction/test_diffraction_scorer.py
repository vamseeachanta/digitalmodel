"""N-program diffraction scorer against benchmarks/hydrodynamics/diffraction_criteria.yaml.

Each test feeds a result that breaks one criterion by a stated margin and
checks that the scorer fails it, plus a result inside the limit that passes.
The last tests pin the committed Capytaine / pyHAMS / analytical cylinder
results (benchmarks/hydrodynamics/diffraction/cylinder_r1_t0.5_d10).
"""

from __future__ import annotations

import copy
import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics.diffraction import diffraction_scorer as ds

ROOT = Path(__file__).resolve().parents[3]
CYL = ROOT / "benchmarks" / "hydrodynamics" / "diffraction" / "cylinder_r1_t0.5_d10"
CRITERIA = ds.load_criteria()


def _result(solver: str = "a") -> dict:
    periods = [2.0, 3.0, 4.0, 5.0, 6.0]
    return {
        "solver": solver,
        "mesh": {"label": "m1", "panels": 400},
        "periods_s": periods,
        "headings_deg": [0.0, 90.0],
        "cog_m": [0.0, 0.0, -1.0],
        "hydrostatics": {"displacement_m3": 100.0, "waterplane_area_m2": 50.0,
                         "C33": 5.0e5, "C44": 2.0e6, "C55": 3.0e6},
        "added_mass": {"heave": [100.0, 120.0, 140.0, 150.0, 155.0]},
        "damping": {"heave": [80.0, 60.0, 40.0, 20.0, 10.0]},
        "excitation": {"heave": [[1.0e5, 2.0e5, 3.0e5, 3.5e5, 3.8e5]] * 2},
        "rao": {"heave": [[0.2, 0.6, 1.8, 1.2, 1.0]] * 2},
        "natural_periods_s": {"heave": 4.0},
    }


def _rows(a: dict, b: dict, criterion: str) -> list[dict]:
    return [r for r in ds.compare_pair(a, b, CRITERIA) if r["criterion"] == criterion]


def _verdicts(a: dict, b: dict, criterion: str) -> set[str]:
    return {r["verdict"] for r in _rows(a, b, criterion)}


def test_criteria_file_holds_the_stated_defaults():
    by_id = CRITERIA["by_id"]
    assert CRITERIA["agreement_band"] == 0.01
    assert "pending owner confirmation" in CRITERIA["status"]
    assert by_id["grid_identical"]["limit"] == 1.0e-6
    assert by_id["cog"]["limit"] == 0.001
    assert by_id["hydrostatics"]["limit"] == 0.02
    for cid in ("added_mass", "damping", "excitation", "rao", "rao_peak_amplitude",
                "mesh_convergence"):
        assert by_id[cid]["limit"] == 0.05, cid
    assert by_id["rao_peak_period"]["limit"] == 1
    assert by_id["natural_period"]["limit"] == 0.02


def test_identical_results_all_agree():
    out = ds.score([_result("a"), _result("b")], CRITERIA)
    assert out["passes"]
    assert {r["verdict"] for r in out["rows"]} <= {"agree", "pass"}
    assert all(r["verdict"] == "agree" for r in out["rows"]
               if r["criterion"] not in ("grid_identical", "cog", "rao_peak_period"))


@pytest.mark.parametrize("block", ["added_mass", "damping"])
@pytest.mark.parametrize("factor, verdict", [(1.06, "fail"), (1.04, "pass"), (1.005, "agree")])
def test_dynamic_series_judged_on_peak_relative_difference(block, factor, verdict):
    b = _result("b")
    b[block]["heave"] = [v * factor for v in b[block]["heave"]]
    assert _verdicts(_result("a"), b, block) == {verdict}


def test_excitation_and_rao_judged_per_heading():
    b = _result("b")
    b["excitation"]["heave"] = [b["excitation"]["heave"][0],
                                [v * 1.07 for v in b["excitation"]["heave"][1]]]
    rows = _rows(_result("a"), b, "excitation")
    assert [(r["quantity"], r["verdict"]) for r in rows] == [
        ("excitation.heave@0deg", "agree"), ("excitation.heave@90deg", "fail")]


def test_peak_normalisation_ignores_small_values():
    """A 20 % change on a value at 12.5 % of the peak is 2.5 % of the peak: pass."""
    b = _result("b")
    b["damping"]["heave"][-1] = 12.0  # 10 -> 12 is 2/10 = 20 % local; 2/80 = 2.5 % of the peak
    row = _rows(_result("a"), b, "damping")[0]
    assert row["verdict"] == "pass"
    assert row["difference"] == pytest.approx(2.0 / 80.0)


@pytest.mark.parametrize("factor, verdict", [(1.025, "fail"), (1.015, "pass"), (1.008, "agree")])
def test_hydrostatics_two_percent(factor, verdict):
    b = _result("b")
    b["hydrostatics"]["displacement_m3"] *= factor
    row = [r for r in _rows(_result("a"), b, "hydrostatics") if r["quantity"] == "displacement_m3"][0]
    assert row["verdict"] == verdict


@pytest.mark.parametrize("offset, verdict", [(0.0015, "fail"), (0.0005, "pass")])
def test_cog_within_one_millimetre(offset, verdict):
    b = _result("b")
    b["cog_m"] = [0.0, offset, -1.0]
    assert _verdicts(_result("a"), b, "cog") == {verdict}


def test_different_period_grid_fails_and_dynamic_quantities_are_not_compared():
    b = _result("b")
    b["periods_s"] = [2.0, 3.0, 4.0, 5.0, 6.5]
    rows = ds.compare_pair(_result("a"), b, CRITERIA)
    grid = [r for r in rows if r["criterion"] == "grid_identical" and r["quantity"] == "periods_s"]
    assert grid[0]["verdict"] == "fail"
    dynamic = [r for r in rows if r["criterion"] in ("added_mass", "damping", "excitation", "rao")]
    assert dynamic and all(r["verdict"] == "not_compared" for r in dynamic)
    assert ds.score([_result("a"), b], CRITERIA)["passes"] is False


@pytest.mark.parametrize("rao, verdict", [
    ([0.2, 0.6, 1.0, 1.2, 1.8], "fail"),   # peak moved two grid steps
    ([0.2, 0.6, 1.2, 1.8, 1.0], "pass"),   # peak moved one grid step
])
def test_rao_peak_period_within_one_grid_step(rao, verdict):
    b = _result("b")
    b["rao"]["heave"] = [rao, rao]
    assert _verdicts(_result("a"), b, "rao_peak_period") == {verdict}


@pytest.mark.parametrize("peak, verdict", [(1.92, "fail"), (1.86, "pass")])
def test_rao_peak_amplitude_five_percent(peak, verdict):
    b = _result("b")
    rao = [0.2, 0.6, peak, 1.2, 1.0]
    b["rao"]["heave"] = [rao, rao]
    assert _verdicts(_result("a"), b, "rao_peak_amplitude") == {verdict}


@pytest.mark.parametrize("period, verdict", [(4.1, "fail"), (4.06, "pass"), (4.02, "agree")])
def test_natural_period_two_percent(period, verdict):
    b = _result("b")
    b["natural_periods_s"]["heave"] = period
    assert _verdicts(_result("a"), b, "natural_period") == {verdict}


def test_non_finite_value_fails():
    b = _result("b")
    b["added_mass"]["heave"][2] = math.nan
    assert _verdicts(_result("a"), b, "added_mass") == {"fail"}


def test_quantity_reported_by_one_program_is_not_compared_and_does_not_fail():
    b = _result("b")
    del b["hydrostatics"]
    b["damping"]["surge"] = [1.0] * 5
    out = ds.score([_result("a"), b], CRITERIA)
    assert out["passes"]
    skipped = {r["quantity"] for r in out["rows"] if r["verdict"] == "not_compared"}
    assert {"displacement_m3", "C33", "damping.surge"} <= skipped


def test_three_results_give_three_pairs_and_one_bad_program_fails_its_pairs():
    bad = _result("c")
    bad["damping"]["heave"] = [v * 1.2 for v in bad["damping"]["heave"]]
    out = ds.score([_result("a"), _result("b"), bad], CRITERIA)
    assert out["pairs"] == {"a[m1] vs b[m1]": "pass", "a[m1] vs c[m1]": "fail",
                            "b[m1] vs c[m1]": "fail"}
    assert out["passes"] is False


def test_verdict_does_not_depend_on_order():
    b = _result("b")
    b["damping"]["heave"] = [v * 1.045 for v in b["damping"]["heave"]]
    ab = _rows(_result("a"), b, "damping")[0]["difference"]
    ba = _rows(b, _result("a"), "damping")[0]["difference"]
    assert ab == pytest.approx(ba)


def test_mesh_convergence_limit_and_panel_ratio():
    fine = _result("a")
    fine["mesh"] = {"label": "fine", "panels": 900}
    moved = copy.deepcopy(fine)
    moved["added_mass"]["heave"] = [v * 1.06 for v in moved["added_mass"]["heave"]]
    moved["mesh"] = {"label": "coarse", "panels": 400}
    rows = ds.mesh_convergence(moved, fine, CRITERIA)
    assert [r["verdict"] for r in rows if r["quantity"] == "added_mass.heave"] == ["fail"]
    same_count = copy.deepcopy(fine)
    same_count["mesh"] = {"label": "coarse", "panels": 800}
    rows = ds.mesh_convergence(same_count, fine, CRITERIA)
    assert [r["verdict"] for r in rows if r["quantity"] == "panel_ratio"] == ["fail"]
    with pytest.raises(ValueError):
        ds.mesh_convergence(_result("a"), _result("b"), CRITERIA)


@pytest.mark.parametrize("breakage", ["short_series", "bad_dof", "short_heading", "no_grid"])
def test_validate_result_rejects_schema_errors(breakage):
    r = _result("a")
    if breakage == "short_series":
        r["damping"]["heave"] = r["damping"]["heave"][:-1]
    elif breakage == "bad_dof":
        r["added_mass"]["heaving"] = r["added_mass"].pop("heave")
    elif breakage == "short_heading":
        r["rao"]["heave"] = r["rao"]["heave"][:1]
    else:
        del r["periods_s"]
    with pytest.raises(ValueError):
        ds.validate_result(r)


def test_score_needs_two_results_with_unique_labels():
    with pytest.raises(ValueError):
        ds.score([_result("a")], CRITERIA)
    with pytest.raises(ValueError):
        ds.score([_result("a"), _result("a")], CRITERIA)


# ---------------------------------------------------------------------------
# Committed cylinder results (Capytaine 3.1.0, pyHAMS 1.3.1, Yeung 1981)
# ---------------------------------------------------------------------------
def _load(name: str) -> dict:
    return json.loads((CYL / f"{name}.json").read_text(encoding="utf-8"))


def _by(rows, pair, quantity, criterion):
    hits = [r for r in rows if r["pair"] == pair and r["quantity"] == quantity
            and r["criterion"] == criterion]
    assert len(hits) == 1, (pair, quantity, criterion)
    return hits[0]


def test_cylinder_open_solvers_scored():
    out = ds.score([_load("analytical"), _load("capytaine_fine"), _load("pyhams_fine")], CRITERIA)
    rows, cp = out["rows"], "capytaine[fine] vs pyhams[fine]"
    for q in ("excitation.heave@0deg", "excitation.surge@0deg"):
        assert _by(rows, cp, q, "excitation")["verdict"] == "agree"
    for crit, q in (("added_mass", "added_mass.heave"), ("damping", "damping.heave"),
                    ("added_mass", "added_mass.surge"), ("damping", "damping.surge")):
        assert _by(rows, cp, q, crit)["verdict"] == "pass"
    assert _by(rows, cp, "rao.heave@0deg", "rao_peak_period")["difference"] == 0
    assert _by(rows, cp, "rao.heave@0deg", "rao_peak_amplitude")["verdict"] == "agree"
    # Finding: on the resonance flank (T = 1.93 s) the heave RAOs differ by 7.1 % of the peak,
    # driven by a 0.72 % shift in natural period.
    rao = _by(rows, cp, "rao.heave@0deg", "rao")
    assert rao["verdict"] == "fail" and rao["difference"] == pytest.approx(0.0710, abs=5e-4)
    assert _by(rows, "analytical vs pyhams[fine]", "damping.heave", "damping")["verdict"] == "pass"
    # Finding: Capytaine heave damping is 5.01 % of the peak below the Yeung solution
    # (60 eigenfunction modes; (1327.186314 - 1249.214921) / 1556.959596 = 5.00793 %;
    # with 120 modes the difference is 5.14920 %, so the fail does not hinge on truncation).
    cap = _by(rows, "analytical vs capytaine[fine]", "damping.heave", "damping")
    assert cap["verdict"] == "fail" and cap["difference"] == pytest.approx(0.0501, abs=5e-4)
    assert out["pairs"] == {"analytical vs capytaine[fine]": "fail",
                            "analytical vs pyhams[fine]": "pass", cp: "fail"}


@pytest.mark.parametrize("solver", ["capytaine", "pyhams"])
def test_cylinder_mesh_convergence_passes(solver):
    rows = ds.mesh_convergence(_load(f"{solver}_coarse"), _load(f"{solver}_fine"), CRITERIA)
    assert rows and all(r["verdict"] in ("agree", "pass") for r in rows)


def test_committed_analytical_file_matches_the_module():
    from digitalmodel.hydrodynamics.diffraction.analytical_cylinder import (
        CylinderGeometry,
        heave_added_mass_damping,
    )

    ref = _load("analytical")
    geometry = CylinderGeometry(1.0, 0.5, 10.0)
    for i in (0, 8, 16):
        omega = 2 * math.pi / ref["periods_s"][i]
        c = heave_added_mass_damping(omega, geometry, water_density=1000.0, gravity=9.81)
        assert ref["added_mass"]["heave"][i] == pytest.approx(c.added_mass, rel=1e-9)
        assert ref["damping"]["heave"][i] == pytest.approx(c.damping, rel=1e-9)


def test_committed_scores_page_is_current():
    import importlib.util

    path = ROOT / "benchmarks" / "hydrodynamics" / "diffraction" / "score_cylinder.py"
    spec = importlib.util.spec_from_file_location("score_cylinder", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    assert (CYL / "scores.md").read_text(encoding="utf-8") == module.render()


# ---------------------------------------------------------------------------
# Review round 1 (Codex, 23 Dec 2026): invalid inputs shall not pass
# ---------------------------------------------------------------------------
@pytest.mark.parametrize("key, index", [("periods_s", 1), ("headings_deg", 1)])
@pytest.mark.parametrize("bad", [math.nan, math.inf])
def test_non_finite_grid_point_fails_grid_and_skips_dynamic(key, index, bad):
    a, b = _result("a"), _result("b")
    b[key][index] = bad
    out = ds.score([a, b], CRITERIA)
    grid = [r for r in out["rows"] if r["criterion"] == "grid_identical" and r["quantity"] == key]
    assert [r["verdict"] for r in grid] == ["fail"]
    dynamic = [r for r in out["rows"] if r["criterion"] in ("added_mass", "damping", "excitation", "rao")]
    assert dynamic and all(r["verdict"] == "not_compared" for r in dynamic)
    assert out["passes"] is False


def _criteria_copy(tmp_path, old: str, new: str):
    text = ds.DEFAULT_CRITERIA_PATH.read_text(encoding="utf-8")
    assert text.count(old) == 1, old
    path = tmp_path / "criteria.yaml"
    path.write_text(text.replace(old, new), encoding="utf-8")
    return path


_DAMPING_LIMIT = "  - id: damping\n    applies_to: [damping]\n    measure: peak_relative\n    limit: 0.05\n"


@pytest.mark.parametrize("bad", [".nan", ".inf", "-.inf", "-0.01", "'0.05'", "true", "null"])
def test_load_criteria_rejects_invalid_limit(tmp_path, bad):
    path = _criteria_copy(tmp_path, _DAMPING_LIMIT, _DAMPING_LIMIT.replace("0.05", bad))
    with pytest.raises(ValueError):
        ds.load_criteria(path)


@pytest.mark.parametrize("bad", [".nan", ".inf", "-0.01", "null"])
def test_load_criteria_rejects_invalid_agreement_band(tmp_path, bad):
    path = _criteria_copy(tmp_path, "agreement_band: 0.01", f"agreement_band: {bad}")
    with pytest.raises(ValueError):
        ds.load_criteria(path)


def test_load_criteria_rejects_a_missing_criterion(tmp_path):
    path = _criteria_copy(tmp_path, "  - id: damping\n", "  - id: damping_renamed\n")
    with pytest.raises(ValueError, match="damping"):
        ds.load_criteria(path)


def test_nan_limit_handed_in_directly_fails_closed():
    """The reviewer's case: 5.00793 % damping difference with a NaN limit stays a fail."""
    criteria = copy.deepcopy(CRITERIA)
    criteria["by_id"]["damping"]["limit"] = math.nan
    out = ds.score([_load("analytical"), _load("capytaine_fine")], criteria)
    row = _by(out["rows"], "analytical vs capytaine[fine]", "damping.heave", "damping")
    assert row["difference"] == pytest.approx(0.0500793, abs=1e-7)
    assert row["verdict"] == "fail" and out["passes"] is False


def test_labels_that_could_collide_as_pair_keys_are_rejected():
    data = [("a", 100), ("b vs c", 108), ("a vs b", 104), ("c", 104)]
    results = [dict(solver=s, periods_s=[2.0], headings_deg=[0.0], damping={"heave": [v]})
               for s, v in data]
    with pytest.raises(ValueError, match="shall not contain"):
        ds.score(results, CRITERIA)


def test_overall_verdict_counts_every_row():
    """Six pairs of four one-point results; one 8/108 = 7.41 % damping row fails the set."""
    data = [("a", 100), ("b", 108), ("c", 104), ("d", 104)]
    out = ds.score([dict(solver=s, periods_s=[2.0], headings_deg=[0.0], damping={"heave": [v]})
                    for s, v in data], CRITERIA)
    assert len(out["pairs"]) == 6
    worst = _by(out["rows"], "a vs b", "damping.heave", "damping")
    assert worst["difference"] == pytest.approx(8 / 108) and worst["verdict"] == "fail"
    assert out["passes"] is False


def test_failure_table_reports_panel_ratio_against_its_minimum():
    fine = _result("a")
    fine["mesh"] = {"label": "fine", "panels": 900}
    coarse = copy.deepcopy(fine)
    coarse["mesh"] = {"label": "coarse", "panels": 800}
    rows = ds.mesh_convergence(coarse, fine, CRITERIA)
    ratio = [r for r in rows if r["quantity"] == "panel_ratio"]
    assert len(ratio) == 1 and ratio[0]["difference"] == pytest.approx(900 / 800)
    assert "| panel_ratio | 1.125 | >= 1.5 | fail |" in ds.format_table(ratio)


def test_passing_panel_ratio_is_reported():
    """384 -> 864 panels is 864 / 384 = 2.25 >= 1.5."""
    rows = ds.mesh_convergence(_load("capytaine_coarse"), _load("capytaine_fine"), CRITERIA)
    ratio = [r for r in rows if r["quantity"] == "panel_ratio"]
    assert ratio[0]["difference"] == 2.25 and ratio[0]["verdict"] == "pass"
    assert "| panel_ratio | 2.25 | >= 1.5 | pass |" in ds.format_table(ratio)


@pytest.mark.parametrize("panels", [None, 0, math.nan, True])
def test_missing_or_invalid_panel_count_fails(panels):
    fine = _result("a")
    fine["mesh"] = {"label": "fine", "panels": 900}
    coarse = copy.deepcopy(fine)
    coarse["mesh"] = {"label": "coarse", "panels": panels}
    rows = ds.mesh_convergence(coarse, fine, CRITERIA)
    assert [r["verdict"] for r in rows if r["quantity"] == "panel_ratio"] == ["fail"]


def test_failure_table_keeps_grid_and_cog_units():
    b = _result("b")
    b["periods_s"] = [1.0]
    b["headings_deg"] = [0.0]
    b["added_mass"] = b["damping"] = b["excitation"] = b["rao"] = {}
    del b["cog_m"]
    a = _result("a")
    a["periods_s"] = [1.0, 2.0]
    a["headings_deg"] = [0.0]
    a["added_mass"] = a["damping"] = a["excitation"] = a["rao"] = {}
    table = ds.format_table(ds.compare_pair(a, b, CRITERIA))
    assert "| periods_s | inf s | 1e-06 s | fail |" in table
    assert "| cog_m | - | 0.001 m | not_compared |" in table
    assert "%" not in "".join(line for line in table.splitlines() if "periods_s" in line or "cog_m" in line)


def test_one_sided_natural_period_is_not_compared():
    b = _result("b")
    del b["natural_periods_s"]
    rows = _rows(_result("a"), b, "natural_period")
    assert [(r["quantity"], r["verdict"]) for r in rows] == [("natural_period.heave", "not_compared")]


def _as_numpy(result: dict, dtype) -> dict:
    out = copy.deepcopy(result)
    out["periods_s"] = [dtype(v) for v in out["periods_s"]]
    out["headings_deg"] = [dtype(v) for v in out["headings_deg"]]
    out["cog_m"] = [dtype(v) for v in out["cog_m"]]
    out["mesh"]["panels"] = np.int32(out["mesh"]["panels"])
    out["hydrostatics"] = {k: dtype(v) for k, v in out["hydrostatics"].items()}
    for block in ("added_mass", "damping"):
        out[block] = {d: [dtype(v) for v in s] for d, s in out[block].items()}
    for block in ("excitation", "rao"):
        out[block] = {d: [[dtype(v) for v in r] for r in rows] for d, rows in out[block].items()}
    out["natural_periods_s"] = {d: dtype(v) for d, v in out["natural_periods_s"].items()}
    return out


@pytest.mark.parametrize("dtype", [np.int32, np.int64, np.float32, np.float64])
def test_numpy_scalars_score_like_python_numbers(dtype):
    a = _result("a")
    for block in ("rao",):  # integer-valued RAOs so int types keep the peak shape
        a[block]["heave"] = [[2.0, 6.0, 18.0, 12.0, 10.0]] * 2
    b = copy.deepcopy(a)
    b["solver"] = "b"
    b["damping"]["heave"] = [v * 2 for v in b["damping"]["heave"]]
    plain = ds.score([a, b], CRITERIA)
    typed = ds.score([_as_numpy(a, dtype), _as_numpy(b, dtype)], CRITERIA)
    assert [r["verdict"] for r in typed["rows"]] == [r["verdict"] for r in plain["rows"]]
    for p, t in zip(plain["rows"], typed["rows"]):
        if p["difference"] is not None:
            assert t["difference"] == pytest.approx(p["difference"], rel=1e-6)
    rows = ds.mesh_convergence(_as_numpy(a, dtype), _as_numpy(a, dtype) | {"mesh": {"label": "f", "panels": np.int32(900)}}, CRITERIA)
    assert [r["difference"] for r in rows if r["quantity"] == "panel_ratio"] == [pytest.approx(2.25)]
