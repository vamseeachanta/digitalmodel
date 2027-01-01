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
    """A 20 % rise on a value at 12.5 % of the peak (10 of 80) is 2.5 % of the peak: pass."""
    b = _result("b")
    # 10 -> 12 is a 20 % rise from 10; the scorer's symmetric local measure is
    # 2 / max(10, 12) = 2/12 = 16.67 %; the scored difference is 2/80 = 2.5 % of the peak.
    b["damping"]["heave"][-1] = 12.0
    row = _rows(_result("a"), b, "damping")[0]
    assert row["verdict"] == "pass"
    assert row["difference"] == pytest.approx(2.0 / 80.0)
    assert row["detail"].endswith("worst local relative 0.167")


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
    # (60 eigenfunction modes; (1327.186314 - 1249.214921) / 1556.959596 = 5.00793 %).
    # The fail persists at 120 modes (5.14920 %) but sits on the limit: with 59 modes it is
    # 4.99022 %, a pass (test_cylinder_damping_verdict_depends_on_mode_count).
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
        # Replay the published truncation even when the adaptive default refines it.
        assert "60 modes" in ref["version"]
        c = heave_added_mass_damping(omega, geometry, water_density=1000.0, gravity=9.81, modes=60)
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


def test_nan_limit_handed_in_directly_is_rejected():
    """The reviewer's case: a NaN damping limit cannot turn the 5.00793 % fail into a pass.

    Round 1 failed the row; round 2 rejects invalid criteria on every path before scoring.
    """
    criteria = copy.deepcopy(CRITERIA)
    criteria["by_id"]["damping"]["limit"] = math.nan
    with pytest.raises(ValueError, match="damping"):
        ds.score([_load("analytical"), _load("capytaine_fine")], criteria)
    row = _by(ds.score([_load("analytical"), _load("capytaine_fine")], CRITERIA)["rows"],
              "analytical vs capytaine[fine]", "damping.heave", "damping")
    assert row["difference"] == pytest.approx(0.0500793, abs=1e-7) and row["verdict"] == "fail"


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


# ---------------------------------------------------------------------------
# Review round 2 (Codex, 23 Dec 2026): more invalid inputs shall not pass
# ---------------------------------------------------------------------------
def test_cylinder_damping_verdict_depends_on_mode_count():
    """Point 1: the Capytaine B33 fail sits on the 5 % limit; one mode fewer passes.

    Worst point 3.25 rad/s, Capytaine 1249.214921 N s/m:
    59 modes (1326.902774 - 1249.214921) / 1556.802219 = 4.99022 % pass;
    60 modes (1327.186314 - 1249.214921) / 1556.959596 = 5.00793 % fail;
    120 modes (1329.446041 - 1249.214921) / 1558.128696 = 5.14920 % fail.
    """
    from digitalmodel.hydrodynamics.diffraction.analytical_cylinder import (
        CylinderGeometry,
        heave_added_mass_damping,
    )

    cap, geometry = _load("capytaine_fine"), CylinderGeometry(1.0, 0.5, 10.0)
    found = {}
    for modes in (59, 60, 120):
        ref = _load("analytical")
        ref["damping"]["heave"] = [
            heave_added_mass_damping(2 * math.pi / t, geometry, water_density=1000.0,
                                     gravity=9.81, modes=modes).damping
            for t in ref["periods_s"]]
        row = _by(ds.compare_pair(ref, cap, CRITERIA), "analytical vs capytaine[fine]",
                  "damping.heave", "damping")
        found[modes] = (round(100 * row["difference"], 5), row["verdict"])
    assert found == {59: (4.99022, "pass"), 60: (5.00793, "fail"), 120: (5.14920, "fail")}


@pytest.mark.parametrize("bad", [True, False, math.nan, math.inf, -0.01, "0.05", None])
def test_invalid_limit_handed_in_directly_is_rejected(bad):
    """Point 2: the reviewer's limit True (float 1.0) turned the 5.00793 % fail into a pass."""
    criteria = copy.deepcopy(CRITERIA)
    criteria["by_id"]["damping"]["limit"] = bad
    with pytest.raises(ValueError, match="damping"):
        ds.score([_load("analytical"), _load("capytaine_fine")], criteria)


@pytest.mark.parametrize("bad", [True, math.nan, -0.01, "0.01", None])
def test_invalid_agreement_band_handed_in_directly_is_rejected(bad):
    criteria = copy.deepcopy(CRITERIA)
    criteria["agreement_band"] = bad
    with pytest.raises(ValueError, match="agreement_band"):
        ds.compare_pair(_result("a"), _result("b"), criteria)


def test_missing_criterion_handed_in_directly_is_rejected():
    criteria = copy.deepcopy(CRITERIA)
    del criteria["by_id"]["rao"]
    with pytest.raises(ValueError, match="rao"):
        ds.compare_pair(_result("a"), _result("b"), criteria)


def test_invalid_mesh_limit_handed_in_directly_is_rejected():
    criteria = copy.deepcopy(CRITERIA)
    criteria["by_id"]["mesh_convergence"]["limit"] = True
    with pytest.raises(ValueError, match="mesh_convergence"):
        ds.mesh_convergence(_load("capytaine_coarse"), _load("capytaine_fine"), criteria)


@pytest.mark.parametrize("bad", [True, math.nan, math.inf, 0.5, 0, "1.5", None])
def test_invalid_min_panel_ratio_is_rejected(bad):
    """Point 2: min_panel_ratio=True (1.0) let 900/800 = 1.125 pass."""
    fine = _result("a")
    fine["mesh"] = {"label": "fine", "panels": 900}
    coarse = copy.deepcopy(fine)
    coarse["mesh"] = {"label": "coarse", "panels": 800}
    with pytest.raises(ValueError, match="min_panel_ratio"):
        ds.mesh_convergence(coarse, fine, CRITERIA, min_panel_ratio=bad)


def test_load_criteria_rejects_a_duplicate_id(tmp_path):
    """Point 2: a second damping entry with limit 0.06 silently replaced the 5 % rule."""
    path = _criteria_copy(tmp_path, _DAMPING_LIMIT,
                          _DAMPING_LIMIT + "  - id: damping\n    limit: 0.06\n")
    with pytest.raises(ValueError, match="duplicate"):
        ds.load_criteria(path)


def _drop(result: dict, key: str) -> dict:
    result.pop(key)
    return result


_ONE_SIDED = {
    "cog": (lambda a: _drop(a, "cog_m"), lambda b: b.__setitem__("cog_m", [math.nan, 0.0, -1.0])),
    "hydrostatics": (lambda a: _drop(a, "hydrostatics"),
                     lambda b: b["hydrostatics"].__setitem__("C33", math.nan)),
    "natural_period": (lambda a: _drop(a, "natural_periods_s"),
                       lambda b: b["natural_periods_s"].__setitem__("heave", math.nan)),
    "damping": (lambda a: a, lambda b: b["damping"].__setitem__("surge", [math.nan] * 5)),
    "added_mass": (lambda a: a, lambda b: b["added_mass"].__setitem__("surge", [1.0, math.inf, 1.0, 1.0, 1.0])),
    "excitation": (lambda a: a, lambda b: b["excitation"].__setitem__("surge", [[math.nan] * 5] * 2)),
    "rao": (lambda a: a, lambda b: b["rao"].__setitem__("surge", [[1.0] * 5, [-math.inf] * 5])),
}


@pytest.mark.parametrize("criterion", sorted(_ONE_SIDED))
def test_one_sided_non_finite_value_fails(criterion):
    """Point 3: a NaN reported by one program only was skipped as missing data."""
    drop_a, spoil_b = _ONE_SIDED[criterion]
    a, b = drop_a(_result("a")), _result("b")
    spoil_b(b)
    out = ds.score([a, b], CRITERIA)
    assert "fail" in {r["verdict"] for r in out["rows"] if r["criterion"] == criterion}
    assert out["passes"] is False


def test_one_sided_valid_values_are_still_not_compared():
    a, b = _drop(_drop(_result("a"), "cog_m"), "natural_periods_s"), _result("b")
    b["damping"]["surge"] = [np.float32(1.0)] * 5
    out = ds.score([a, b], CRITERIA)
    skipped = {r["quantity"] for r in out["rows"] if r["verdict"] == "not_compared"}
    assert {"cog_m", "natural_period.heave", "damping.surge"} <= skipped and out["passes"]


def test_non_finite_value_on_a_mismatched_grid_still_fails_its_row():
    a, b = _result("a"), _result("b")
    b["periods_s"] = [2.0, 3.0, 4.0, 5.0, 6.5]
    b["damping"]["heave"][0] = math.nan
    rows = _rows(a, b, "damping")
    assert [r["verdict"] for r in rows] == ["fail"]


@pytest.mark.parametrize("breakage", ["natural_period_dof", "hydrostatics_key", "block_name"])
def test_validate_result_rejects_misspelled_names(breakage):
    """Point 3: {"heaving": 8.0} skipped heave, which as "heave" is |8 - 4| / 8 = 50 % > 2 %."""
    b = _result("b")
    if breakage == "natural_period_dof":
        b["natural_periods_s"] = {"heaving": 8.0}
    elif breakage == "hydrostatics_key":
        b["hydrostatics"]["c33"] = b["hydrostatics"].pop("C33")
    else:
        b["dampng"] = b.pop("damping")
    with pytest.raises(ValueError):
        ds.score([_result("a"), b], CRITERIA)


def test_correctly_spelled_natural_period_fails_at_fifty_percent():
    b = _result("b")
    b["natural_periods_s"] = {"heave": 8.0}
    row = _rows(_result("a"), b, "natural_period")[0]
    assert row["difference"] == pytest.approx(0.5) and row["verdict"] == "fail"


_BAD_COUNTS = {"half": lambda n: n + 0.5, "float": float, "np.float64": np.float64,
               "str": str, "negative": lambda n: -n, "bool": lambda n: True}


@pytest.mark.parametrize("bad", sorted(_BAD_COUNTS))
@pytest.mark.parametrize("side", ["coarse", "fine"])
def test_non_integral_panel_count_fails(bad, side):
    """Point 4: 900 / 400.5 = 2.24719 passed the 1.5 minimum (and 900.5 / 400 = 2.25125 would)."""
    coarse, fine = _result("a"), _result("a")
    coarse["mesh"] = {"label": "coarse", "panels": 400}
    fine["mesh"] = {"label": "fine", "panels": 900}
    target = coarse if side == "coarse" else fine
    target["mesh"]["panels"] = _BAD_COUNTS[bad](target["mesh"]["panels"])
    rows = ds.mesh_convergence(coarse, fine, CRITERIA)
    assert rows[0]["quantity"] == "panel_ratio" and rows[0]["verdict"] == "fail"


@pytest.mark.parametrize("itype", [int, np.int32, np.int64, np.uint16])
def test_integral_panel_counts_of_any_integer_type_pass(itype):
    coarse, fine = _result("a"), _result("a")
    coarse["mesh"] = {"label": "coarse", "panels": itype(400)}
    fine["mesh"] = {"label": "fine", "panels": itype(900)}
    row = ds.mesh_convergence(coarse, fine, CRITERIA)[0]
    assert row["difference"] == pytest.approx(900 / 400) and row["verdict"] == "pass"


# --- Review round 3 -------------------------------------------------------
_DUPLICATE_KEYS = {
    # The reviewer's case: a second limit inside the damping criterion.
    "limit in one criterion": (_DAMPING_LIMIT, _DAMPING_LIMIT + "    limit: 0.06\n"),
    "top-level key": ("agreement_band: 0.01", "agreement_band: 0.01\nagreement_band: 0.5"),
    "applies_to in one criterion": (_DAMPING_LIMIT, _DAMPING_LIMIT + "    applies_to: [rao]\n"),
}


@pytest.mark.parametrize("case", sorted(_DUPLICATE_KEYS))
def test_load_criteria_rejects_a_repeated_mapping_key(tmp_path, case):
    """Round 3 point 1: PyYAML kept the second ``limit: 0.06``, so 5.00793 % passed."""
    path = _criteria_copy(tmp_path, *_DUPLICATE_KEYS[case])
    with pytest.raises(ValueError, match="repeats the key"):
        ds.load_criteria(path)


# --- Review round 4 -------------------------------------------------------
_MERGED_LIMITS = {
    # The second reader's two cases: PyYAML folded each into limit 0.06 and the fail became a pass.
    "repeat inside one merge": "<<: {limit: 0.05, limit: 0.06}",
    "two merge keys": "<<: {limit: 0.05}\n    <<: {limit: 0.06}",
    # A merge with no repeat is rejected too: the file needs no merges.
    "single merge": "<<: {limit: 0.05}",
}


@pytest.mark.parametrize("case", sorted(_MERGED_LIMITS))
def test_load_criteria_rejects_a_merge_key(tmp_path, case):
    """Round 4 point 1: a ``<<`` merge hid a second damping limit from the repeated-key check."""
    path = _criteria_copy(tmp_path, _DAMPING_LIMIT,
                          _DAMPING_LIMIT.replace("limit: 0.05", _MERGED_LIMITS[case]))
    with pytest.raises(ValueError, match="merge key"):
        ds.load_criteria(path)


def test_load_criteria_rejects_a_merge_through_an_alias(tmp_path):
    """An anchored mapping merged by alias is rejected the same way."""
    path = _criteria_copy(tmp_path, _DAMPING_LIMIT,
                          _DAMPING_LIMIT.replace("limit: 0.05", "limit: 0.05\n    extra: &lim {limit: 0.06}")
                          + "  - id: spare\n    <<: *lim\n")
    with pytest.raises(ValueError, match="merge key"):
        ds.load_criteria(path)


def test_committed_damping_fail_needs_the_five_percent_limit():
    """5.00793 % exceeds 5 % and falls below 6 %: only the committed 5 % limit fails it."""
    pair = [_load("analytical"), _load("capytaine_fine")]
    assert ds.score(pair, CRITERIA)["passes"] is False
    assert CRITERIA["by_id"]["damping"]["limit"] == 0.05


_MESH_LISTS = {
    "misspelled": "[added_mass, dampng, excitation, rao]",
    "missing one": "[added_mass, excitation, rao]",
    "repeated": "[added_mass, added_mass, excitation, rao]",
    "extra": "[added_mass, damping, excitation, rao, hydrostatics]",
    "empty": "[]",
    "string": "added_mass damping excitation rao",
    "nan": ".nan",
    "integer": "4",
    "nested": "[[added_mass, damping], excitation, rao]",
}


@pytest.mark.parametrize("case", sorted(_MESH_LISTS))
def test_load_criteria_rejects_a_wrong_mesh_quantity_list(tmp_path, case):
    """Round 3 point 2: 'dampng' dropped damping.heave, a 50 % change, from the mesh check."""
    path = _criteria_copy(tmp_path, "[added_mass, damping, excitation, rao]", _MESH_LISTS[case])
    with pytest.raises(ValueError, match="applies_to"):
        ds.load_criteria(path)


@pytest.mark.parametrize("bad", [["added_mass", "dampng", "excitation", "rao"], None,
                                 ("added_mass", "damping"), np.array(["added_mass"]), math.nan])
def test_wrong_mesh_quantity_list_handed_in_directly_is_rejected(bad):
    criteria = copy.deepcopy(CRITERIA)
    criteria["by_id"]["mesh_convergence"]["applies_to"] = bad
    with pytest.raises(ValueError, match="applies_to"):
        ds.mesh_convergence(_result("a"), _result("a"), criteria)


def test_absent_mesh_quantity_list_is_rejected():
    criteria = copy.deepcopy(CRITERIA)
    del criteria["by_id"]["mesh_convergence"]["applies_to"]
    with pytest.raises(ValueError, match="applies_to"):
        ds.compare_pair(_result("a"), _result("b"), criteria)


def test_mesh_change_of_fifty_percent_fails():
    """900/400 = 2.25 passes the panel ratio; |80 - 40|/80 = 50 % > 5 % fails damping.heave."""
    a, b = _result("a"), _result("a")
    b["mesh"] = {"label": "fine", "panels": np.int32(900)}
    b["damping"]["heave"][0] = 40.0
    rows = ds.mesh_convergence(a, b, CRITERIA)
    assert rows[0]["difference"] == pytest.approx(2.25) and rows[0]["verdict"] == "pass"
    failed = [r for r in rows if r["verdict"] == "fail"]
    assert [r["quantity"] for r in failed] == ["damping.heave"]
    assert failed[0]["difference"] == pytest.approx(0.5)
    assert {r["quantity"] for r in rows} >= {"added_mass.heave", "damping.heave",
                                             "excitation.heave@0deg", "rao.heave@90deg"}


@pytest.mark.parametrize("call", ["score", "compare_pair", "mesh_convergence"])
def test_empty_criteria_mapping_is_checked_not_replaced_by_defaults(call):
    """Round 3 note: ``{}`` selected the default file; only ``None`` does now."""
    a, b = _result("a"), _result("a")
    b["mesh"] = {"label": "m2", "panels": 900}
    with pytest.raises(ValueError):
        getattr(ds, call)(*([[a, b]] if call == "score" else [a, b]), {})
    assert getattr(ds, call)(*([[a, b]] if call == "score" else [a, b]), None)

# ---------------------------------------------------------------------------
# After-merge read of #5912 (the second reader, 24 Dec 2026)
# ---------------------------------------------------------------------------
from decimal import Decimal  # noqa: E402

_K = range(1, 2001)


def _one_period(solver: str, value: float, cog_z: float = -1.0, period: float = 2.0) -> dict:
    """A one-period, one-heading result whose every dimensionless quantity is ``value``."""
    return {"solver": solver, "periods_s": [period], "headings_deg": [0.0],
            "cog_m": [0.0, 0.0, cog_z], "hydrostatics": {"C33": value},
            "added_mass": {"heave": [value]}, "damping": {"heave": [value]},
            "excitation": {"heave": [[value]]}, "rao": {"heave": [[value]]},
            "natural_periods_s": {"heave": value}}


def _fails(rows, criterion: str) -> int:
    return sum(r["verdict"] == "fail" for r in rows if r["criterion"] == criterion)


@pytest.mark.parametrize("criterion", ["hydrostatics", "natural_period", "added_mass", "damping",
                                       "excitation", "rao", "rao_peak_amplitude"])
def test_a_difference_exactly_on_a_relative_limit_passes(criterion):
    """Point 1: k/100 against k/100 x (1 - limit), both from decimal strings, sits on the limit.

    On main 940 of 2000 failed at 5 % and 961 of 2000 at 2 % (float rounding put the
    difference a few ulp above the limit).
    """
    limit = Decimal(str(CRITERIA["by_id"][criterion]["limit"]))
    failed = [k for k in _K
              if _fails(ds.compare_pair(_one_period("a", float(Decimal(k) / 100)),
                                        _one_period("b", float(Decimal(k) / 100 * (1 - limit))),
                                        CRITERIA), criterion)]
    assert len(failed) == 0, f"{len(failed)} of {len(_K)} exact-limit cases fail, first k = {failed[:3]}"


@pytest.mark.parametrize("criterion", ["hydrostatics", "natural_period", "damping", "rao"])
def test_a_difference_just_above_a_relative_limit_still_fails(criterion):
    """The slack covers rounding only: 1e-6 of the limit above it fails for every k."""
    limit = Decimal(str(CRITERIA["by_id"][criterion]["limit"])) * (1 + Decimal("1e-6"))
    passed = [k for k in _K
              if not _fails(ds.compare_pair(_one_period("a", float(Decimal(k) / 100)),
                                            _one_period("b", float(Decimal(k) / 100 * (1 - limit))),
                                            CRITERIA), criterion)]
    assert passed == []


def test_mesh_convergence_exactly_on_its_limit_passes():
    limit = Decimal(str(CRITERIA["by_id"]["mesh_convergence"]["limit"]))
    failed = []
    for k in _K:
        coarse = _one_period("a", float(Decimal(k) / 100)) | {"mesh": {"label": "c", "panels": 400}}
        fine = _one_period("a", float(Decimal(k) / 100 * (1 - limit))) | {"mesh": {"label": "f", "panels": 900}}
        if _fails(ds.mesh_convergence(coarse, fine, CRITERIA), "mesh_convergence"):
            failed.append(k)
    assert len(failed) == 0, f"{len(failed)} of {len(_K)} exact-limit cases fail"


@pytest.mark.parametrize("step, verdict", [("0.001", "pass"), ("0.001000001", "fail")])
def test_cog_exactly_one_millimetre_apart_passes(step, verdict):
    """Point 1: k mm against k + 1 mm. On main 1460 of 2000 failed."""
    got = {k: {r["verdict"] for r in ds.compare_pair(
        _one_period("a", 1.0, cog_z=float(Decimal(k) / 1000)),
        _one_period("b", 1.0, cog_z=float(Decimal(k) / 1000 + Decimal(step))), CRITERIA)
        if r["criterion"] == "cog"} for k in _K}
    assert [k for k, v in got.items() if v != {verdict}] == []


@pytest.mark.parametrize("step, verdict", [("1e-6", "pass"), ("1.000001e-6", "fail")])
def test_period_grid_exactly_one_micro_second_apart_passes(step, verdict):
    """Point 1: T against T + 1e-6 s. On main 1219 of 2000 failed."""
    bad = [k for k in _K
           if {r["verdict"] for r in ds.compare_pair(
               _one_period("a", 1.0, period=float(Decimal(k) / 100)),
               _one_period("b", 1.0, period=float(Decimal(k) / 100 + Decimal(step))), CRITERIA)
               if r["quantity"] == "periods_s"} != {verdict}]
    assert bad == []


@pytest.mark.parametrize("itype", [int, np.int32, np.int64])
def test_integer_headings_against_headings_one_micro_degree_off_pass(itype):
    """Absolute limits scale the rounding slack by the magnitude compared (359 deg here)."""
    headings = list(range(0, 360))
    a = _one_period("a", 1.0) | {"headings_deg": [itype(h) for h in headings]}
    b = _one_period("b", 1.0) | {"headings_deg": [float(Decimal(h) + Decimal("1e-6")) for h in headings]}
    for x in (a, b):
        x["excitation"] = {"heave": [[1.0]] * 360}
        x["rao"] = {"heave": [[1.0]] * 360}
    rows = [r for r in ds.compare_pair(a, b, CRITERIA) if r["quantity"] == "headings_deg"]
    assert [r["verdict"] for r in rows] == ["pass"]


@pytest.mark.parametrize("a, b, criterion, verdict", [
    # The second reader's three repro cases.
    (1.00, 0.95, "damping", "pass"),
    (1.00, 0.98, "hydrostatics", "pass"),
    # The agreement band has the same rounding: 1.00 vs 0.99 is exactly 1 %.
    (1.00, 0.99, "damping", "agree"),
    (1.00, 0.99, "hydrostatics", "agree"),
    (1.00, 0.9499, "damping", "fail"),
    (np.float64(1.0), np.float64(0.95), "damping", "pass"),
    (np.int64(100), np.int64(95), "damping", "pass"),
    (1.00, math.nan, "damping", "fail"),
    (math.nan, math.nan, "hydrostatics", "fail"),
])
def test_named_limit_cases(a, b, criterion, verdict):
    assert _verdicts(_one_period("a", a), _one_period("b", b), criterion) == {verdict}


def test_cog_repro_case_passes():
    """0.009 m against 0.010 m: 0.0010000000000000009 against 0.001 failed on main."""
    assert _verdicts(_one_period("a", 1.0, cog_z=0.009), _one_period("b", 1.0, cog_z=0.010), "cog") == {"pass"}


def test_fully_missing_blocks_are_still_not_compared():
    a, b = _one_period("a", 1.0), _one_period("b", 0.95)
    for block in ("damping", "hydrostatics", "natural_periods_s", "cog_m"):
        del a[block], b[block]
    rows = ds.compare_pair(a, b, CRITERIA)
    assert not [r for r in rows if r["criterion"] in ("damping", "hydrostatics", "natural_period")]
    assert [r["verdict"] for r in rows if r["criterion"] == "cog"] == ["not_compared"]


_YAML_1_1_NUMBERS = {
    # The second reader's cases: PyYAML (YAML 1.1) reads each as a number; YAML 1.2 does not.
    "sexagesimal time": "12:30:00",   # 45000
    "sexagesimal minutes": "1:00",    # 60
    "underscore integer": "1_0",      # 10
    "sexagesimal float": "1:30.5",    # 90.5
    "underscore float": "0.0_5",      # 0.05 in YAML 1.1, a string in 1.2
    "leading-zero octal": "010",      # 8 in YAML 1.1, 10 in 1.2
    "binary": "0b1",                  # 1 in YAML 1.1, a string in 1.2
}


@pytest.mark.parametrize("case", sorted(_YAML_1_1_NUMBERS))
@pytest.mark.parametrize("criterion", ["damping", "cog", "grid_identical"])
def test_load_criteria_rejects_yaml_1_1_only_numbers(tmp_path, case, criterion):
    """Point 2: ``limit: 12:30:00`` loaded as 45000 and turned the committed damping fail into a pass."""
    old = {"damping": _DAMPING_LIMIT, "cog": "limit: 0.001 ", "grid_identical": "limit: 1.0e-6 "}[criterion]
    new = (old.replace("0.05", _YAML_1_1_NUMBERS[case]) if criterion == "damping"
           else f"limit: {_YAML_1_1_NUMBERS[case]} ")
    path = _criteria_copy(tmp_path, old, new)
    with pytest.raises(ValueError, match="YAML 1.2"):
        ds.load_criteria(path)


@pytest.mark.parametrize("text", ["5", "0x1", "1", "1.0", "1.5"])
def test_load_criteria_rejects_a_fractional_limit_of_one_or_more(tmp_path, text):
    """Point 2: ``limit: 5`` (meant as 5 %) and ``0x1`` loaded as 500 % and 100 % and passed the fail."""
    path = _criteria_copy(tmp_path, _DAMPING_LIMIT, _DAMPING_LIMIT.replace("0.05", text))
    with pytest.raises(ValueError, match="fraction"):
        ds.load_criteria(path)


@pytest.mark.parametrize("bad", [5, 1, 1.0, np.int64(5), np.float64(1.0), 45000])
@pytest.mark.parametrize("criterion", ["damping", "hydrostatics", "natural_period", "rao_peak_amplitude",
                                       "mesh_convergence"])
def test_fractional_limit_of_one_or_more_handed_in_directly_is_rejected(bad, criterion):
    criteria = copy.deepcopy(CRITERIA)
    criteria["by_id"][criterion]["limit"] = bad
    with pytest.raises(ValueError, match="fraction"):
        ds.score([_load("analytical"), _load("capytaine_fine")], criteria)


@pytest.mark.parametrize("bad", [1, 1.0, np.int64(2)])
def test_agreement_band_of_one_or_more_is_rejected(bad):
    criteria = copy.deepcopy(CRITERIA)
    criteria["agreement_band"] = bad
    with pytest.raises(ValueError, match="agreement_band"):
        ds.compare_pair(_result("a"), _result("b"), criteria)


@pytest.mark.parametrize("good", [0, 0.0, 0.999, np.float64(0.05), np.float32(0.05)])
def test_fractional_limits_below_one_are_accepted(good):
    criteria = copy.deepcopy(CRITERIA)
    criteria["by_id"]["damping"]["limit"] = good
    assert ds.compare_pair(_result("a"), _result("b"), criteria)


@pytest.mark.parametrize("text, value", [("0.05", 0.05), ("+0.05", 0.05), (".05", 0.05),
                                         ("5.0e-2", 0.05), ("0", 0), ("0x0", 0)])
def test_load_criteria_accepts_yaml_1_2_numbers(tmp_path, text, value):
    path = _criteria_copy(tmp_path, _DAMPING_LIMIT, _DAMPING_LIMIT.replace("0.05", text))
    assert ds.load_criteria(path)["by_id"]["damping"]["limit"] == value


def test_committed_criteria_and_scores_are_unchanged_by_the_slack():
    """5.00793 % is 1.6e-3 relative above 5 %, far beyond the 1e-9 slack: the fail stands."""
    out = ds.score([_load("analytical"), _load("capytaine_fine")], CRITERIA)
    row = _by(out["rows"], "analytical vs capytaine[fine]", "damping.heave", "damping")
    assert round(row["difference"], 7) == 0.0500793 and row["verdict"] == "fail"
