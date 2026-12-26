"""Semisubmersible heave natural period and RAO as lookup tables (P14 module 24).

Small grids run in a few seconds. The hand-calculated cells are worked in
docs/lookup/semisub_heave/README.md. The Deckhand cells are outputs of the MCP
tool ``semisub_heave`` recorded in data/semisub_heave_deckhand_cells.json.
"""

from __future__ import annotations

import json
import math
import random
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.lookup import check
from digitalmodel.lookup import semisub_heave as sh
from digitalmodel.naval_architecture.semisub_heave import HeaveInput, Member, heave_screen
from scripts.lookup import build_semisub_heave_table as builder

DATA = Path(__file__).parent / "data" / "semisub_heave_deckhand_cells.json"
SUMMARY = (Path(__file__).resolve().parents[2] / "docs" / "lookup" / "semisub_heave"
           / "summary.json")

SMALL = {"D_c": [6.0, 24.0], "T": [13.0, 40.0], "b_p": [6.0, 30.0], "h_p": [4.0, 12.0],
         "Ca": [0.5, 2.5], "zeta": [0.005, 0.5]}
H1 = {"D_c": 12.0, "T": 20.0, "b_p": 12.0, "h_p": 8.0, "Ca": 1.5, "zeta": 0.05}


@pytest.mark.parametrize("name", sh.TABLES)
def test_small_tables_keep_every_invariant(name):
    report = check(sh.build_table(name, SMALL, refine=False), sh.invariants())
    assert report.ok, [(v.invariant, v.cells, v.detail) for v in report.violations[:5]]
    assert all(n > 0 for n in report.checked.values()), report.checked


# Hand calculations (README, section "Hand checks"), to 7 figures.
HAND = [
    (4, H1, 24.81220),
    (4, {"D_c": 6.0, "T": 13.0, "b_p": 6.0, "h_p": 4.0, "Ca": 0.5, "zeta": 0.05}, 19.02702),
    (6, {"D_c": 15.0, "T": 25.0, "b_p": 18.0, "h_p": 10.0, "Ca": 1.0, "zeta": 0.05}, 21.36083),
    (8, {"D_c": 24.0, "T": 40.0, "b_p": 30.0, "h_p": 12.0, "Ca": 2.5, "zeta": 0.05}, 26.08801),
    (8, {"D_c": 24.0, "T": 13.0, "b_p": 6.0, "h_p": 4.0, "Ca": 0.5, "zeta": 0.05}, 6.812653),
]


@pytest.mark.parametrize("n,point,hand", HAND)
def test_hand_calculations(n, point, hand):
    table = sh.build_table(f"columns_{n}", {a: [v] for a, v in point.items()}, refine=False)
    assert len(table) == 1
    assert table[0]["Tn_s"] == pytest.approx(hand, rel=5e-7, abs=0)


def test_hand_cell_details():
    r = sh.heave_cell(**H1, n_columns=4)
    # A_wp = 4 pi 12^2 / 4 = 144 pi; V = A_wp (20 - 8) + 2 x 120 x 12 x 8.
    assert r["Aw_m2"] == pytest.approx(144 * math.pi, rel=1e-12, abs=0)
    assert r["displacement_t"] == pytest.approx(1.025 * (144 * math.pi * 12 + 23040), rel=1e-12,
                                                abs=0)
    # a33 = 2 x 1.5 x 1.025 x pi / 4 x 12^2 x 120.
    assert r["added_mass_t"] == pytest.approx(2 * 1.5 * 1.025 * math.pi / 4 * 144 * 120,
                                              rel=1e-12, abs=0)
    assert r["stiffness_kn_m"] == pytest.approx(1.025 * 9.80665 * 144 * math.pi, rel=1e-12,
                                                abs=0)
    # B = 2 zeta sqrt(C (M + A)).
    assert r["B_kn_s_m"] == pytest.approx(
        0.1 * math.sqrt(r["stiffness_kn_m"] * (r["displacement_t"] + r["added_mass_t"])),
        rel=1e-12, abs=0)
    assert not r["column_overhangs"] and r["has_cancellation"]


def test_column_count_changes_the_period():
    """The pontoon length is the same for every count, so more columns shorten T_n."""
    tn = [sh.heave_cell(**H1, n_columns=n)["Tn_s"] for n in sh.COUNTS]
    assert tn[0] > tn[1] > tn[2]


def _deck():
    return json.loads(DATA.read_text(encoding="utf-8"))


def test_deckhand_tool_matches_the_table():
    doc = _deck()
    deep = [c for c in doc["cells"] if "finite_depth_known_cause" not in c]
    assert len(deep) == 12
    for c in deep:
        n = int(c["table"].split("_")[1])
        row = sh.heave_cell(**c["inputs"], n_columns=n)
        args = c["tool_args"]
        assert args["mass_t"] == row["displacement_t"]
        assert args["added_mass_t"] == row["added_mass_t"]
        assert args["damping_kn_s_m"] == row["B_kn_s_m"]
        for col, tool in (("Aw_m2", c["waterplane_area_m2"]), ("added_mass_t", c["added_mass_t"]),
                          ("Tn_s", c["natural_period_s"])):
            assert row[col] == pytest.approx(tool, rel=1e-12, abs=0)
        if c["cancellation_period_s"] is None:
            assert math.isnan(row["Tc_s"])
        else:
            assert row["Tc_s"] == pytest.approx(c["cancellation_period_s"], rel=1e-12, abs=0)
        for t, v in c["rao_m_m"].items():
            assert row[f"rao_T{int(t):02d}_m_m"] == pytest.approx(v, rel=1e-12, abs=0)
        for a, v in c["inputs"].items():
            assert v in sh.AXES[a]


def test_live_tool_rao_table_matches_the_rao_curve():
    live = _deck()["live_call"]
    assert live["inputs"] == H1
    hull = {k: v for k, v in H1.items() if k != "zeta"}
    assert hull == {k: v for k, v in sh.RAO_HULL.items() if k != "n_columns"}
    for r in live["rao_table"]:
        cell = sh.rao_curve_cell(r["period_s"], H1["zeta"], **sh.RAO_HULL)
        assert cell["rao_m_m"] == pytest.approx(r["rao_m_m"], rel=1e-12, abs=0)
    assert cell["Tn_s"] == pytest.approx(live["natural_period_s"], rel=1e-12, abs=0)


def test_finite_depth_tool_difference_is_the_known_port_fault():
    """The tool's added-mass term uses cosh, the module sinh (aceengineer-website #514)."""
    c = [c for c in _deck()["cells"] if "finite_depth_known_cause" in c]
    assert len(c) == 1 and c[0]["finite_depth_known_cause"] == "aceengineer-website #514"
    c = c[0]
    inp = sh.heave_input(4, *(c["inputs"][a] for a in ("D_c", "b_p", "h_p", "T", "Ca")),
                         damping_kn_s_m=c["tool_args"]["damping_kn_s_m"])
    inp = HeaveInput(members=inp.members, mass_t=inp.mass_t, water_depth_m=100.0,
                     damping_kn_s_m=inp.damping_kn_s_m,
                     pontoon_added_mass_coefficient=inp.pontoon_added_mass_coefficient,
                     coefficient_source=inp.coefficient_source)
    r = heave_screen(inp, (20.0,))
    assert r.natural_period_s == pytest.approx(c["natural_period_s"], rel=1e-12, abs=0)
    # The excitation differs, so the RAO differs; the period does not.
    # Airy pressure with vertical acceleration from its depth derivative, H1 at 100 m.
    assert r.rao_m_m[0] == pytest.approx(0.342630283)
    assert r.cancellation_period_s == pytest.approx(22.31381787)
    assert c["rao_m_m"]["20"] == pytest.approx(0.447904733)
    assert c["cancellation_period_s"] == pytest.approx(23.06489700)


def test_rao_refinement_crowds_the_cancellation_dip():
    t = sh.build_rao_table({"zeta": [0.02, 0.1]}, max_cells=300)
    tc = t[0]["Tc_s"]
    near = [p for p in t.axes["period_s"] if abs(p - tc) <= 1.0]
    assert t.meta["refine_passes"] >= 1 and len(near) >= 6
    assert check(t, sh.rao_invariants()).ok


BAD = [0.0, -1.0, math.nan, math.inf]


@pytest.mark.parametrize("axis", list(sh.AXES))
@pytest.mark.parametrize("bad", BAD)
def test_cells_refuse_a_bad_input(axis, bad):
    point = dict(H1)
    point[axis] = bad
    with pytest.raises((ValueError, TypeError)):
        sh.heave_cell(**point, n_columns=4)


@pytest.mark.parametrize("n", [5, 4.5, True, 0, math.nan])
def test_cells_refuse_a_bad_count(n):
    with pytest.raises((ValueError, TypeError)):
        sh.heave_cell(**H1, n_columns=n)


def test_cells_refuse_booleans():
    with pytest.raises(TypeError):
        sh.heave_cell(**{**H1, "Ca": True}, n_columns=4)


def test_numpy_scalars_give_the_float_result():
    a = sh.heave_cell(D_c=np.int64(12), T=np.int32(20), b_p=np.float32(12), h_p=np.int16(8),
                      Ca=np.float64(1.5), zeta=np.float64(0.05), n_columns=np.int64(4))
    assert a == sh.heave_cell(**H1, n_columns=4)
    b = sh.rao_curve_cell(np.int64(20), np.float64(0.05), **sh.RAO_HULL)
    assert b == sh.rao_curve_cell(20.0, 0.05, **sh.RAO_HULL)


def test_lookup_heave_refuses_non_finite_and_missing():
    t = sh.build_table("columns_4", SMALL, refine=False)
    for bad in (math.nan, math.inf, -math.inf):
        with pytest.raises(ValueError, match="must be finite"):
            sh.lookup_heave(t, **{**{a: v[0] for a, v in SMALL.items()}, "D_c": bad})
    with pytest.raises(KeyError):
        sh.lookup_heave(t, D_c=12.0)
    # float32 holds 13, 6, 4 and 0.5 exactly; 0.005 is given as float64.
    node = sh.lookup_heave(t, D_c=np.int64(6), T=np.float32(13), b_p=np.float32(6),
                           h_p=np.int32(4), Ca=np.float32(0.5), zeta=np.float64(0.005))
    assert node.trusted
    assert node.values["Tn_s"] == t[0]["Tn_s"]
    out = sh.lookup_heave(t, **{**{a: v[0] for a, v in SMALL.items()}, "D_c": 50.0})
    assert out.outside_grid == ["D_c"] and not out.trusted


def test_build_table_refuses_unknown_names():
    with pytest.raises(ValueError, match="name must be one of"):
        sh.build_table("columns_5")
    with pytest.raises(KeyError, match="unknown axes"):
        sh.build_table("columns_4", {"L_p": [100.0]})
    with pytest.raises(KeyError, match="unknown axes"):
        sh.build_rao_table({"heading": [0.0]})


# Main now enforces the outcomes of #6436, #6437 and #6438.
@pytest.mark.parametrize("changes", [
    {"mass_t": True}, {"added_mass_t": False}, {"damping_kn_s_m": True},
    {"mass_t": math.nan}, {"mass_t": 0.0},
])
def test_invalid_module_inputs_are_refused(changes):
    args = {"mass_t": 2e4, "added_mass_t": 1e3, **changes}
    with pytest.raises(ValueError):
        HeaveInput(members=sh.members(4, 12, 12, 8, 20), **args)


def test_integer_plate_area_and_mass():
    plate = Member(name="plate", x_m=0, y_m=0, z_bottom_m=-30, z_top_m=-28,
                   length_m=np.int16(200), width_m=np.int16(200))
    column = Member(name="col", x_m=0, y_m=0, z_bottom_m=-28, z_top_m=10, diameter_m=12)
    inp = HeaveInput(members=(plate, column), mass_t=np.int64(20000), added_mass_t=np.int64(1000))
    assert plate.area_m2 == 40000
    assert heave_screen(inp, (10,)).waterplane_area_m2 == pytest.approx(36 * math.pi)


def test_duplicate_column_refused():
    duplicate = Member(name="dup", x_m=-30, y_m=-30, z_bottom_m=-12, z_top_m=20, diameter_m=12)
    with pytest.raises(ValueError, match="overlap"):
        HeaveInput(members=sh.members(4, 12, 12, 8, 20) + (duplicate,), mass_t=2e4, added_mass_t=1e3)


def test_summary_is_consistent():
    doc = json.loads(SUMMARY.read_text(encoding="utf-8"))
    tables = doc["tables"]
    assert set(tables) == set(sh.TABLES)
    total = 0
    for name, t in tables.items():
        cells = t["refined"]["cells"]
        assert cells == math.prod(t["refined"]["axes"].values())
        assert cells <= sh.MAX_CELLS[name]
        assert t["refined"]["violations"] == {}
        assert t["n_columns"] == sh.COUNTS[sh.TABLES.index(name)]
        total += cells
    rao = doc["rao_curve"]
    assert rao["refined"]["cells"] == math.prod(rao["refined"]["axes"].values())
    assert doc["cells_refined_total"] == total + rao["refined"]["cells"]
    assert doc["violations_total"] == 0
    assert len(doc["hand_checks"]) == 5
    assert all(h["rel_diff"] < 5e-7 for h in doc["hand_checks"])
    assert all(v < 1e-12 for v in doc["deckhand"]["max_rel_diff"].values())
    assert rao["live_tool_rao_table_max_rel_diff"] < 1e-12
    assert doc["deckhand"]["server_commit"] == _deck()["server_commit"]


@pytest.mark.parametrize("bad", [np.bool_(True), np.array(True), np.array(True, dtype=object),
                                 "1", b"1", np.complex128(1+2j), np.ma.masked, None, ""])
def test_reject_coercion_before_sweep_or_lookup(bad):
    table = sh.build_rao_table({"period_s": [20], "zeta": [0.05]}, refine=False)
    for call in (
        lambda: sh.members(4, bad, 12, 8, 20),
        lambda: sh.heave_input(4, 12, 12, 8, 20, bad),
        lambda: sh.heave_cell(**{**H1, "Ca": bad}, n_columns=4),
        lambda: sh.rao_curve_cell(20, bad, **sh.RAO_HULL),
        lambda: sh.build_table("columns_4", {**SMALL, "Ca": [bad]}, refine=False),
        lambda: sh.build_rao_table({"period_s": [bad], "zeta": [0.05]}, refine=False),
        lambda: sh.lookup_heave(table, period_s=20, zeta=bad),
    ):
        with pytest.raises((ValueError, TypeError)):
            call()


def test_lookup_checks_fixed_and_unknown_inputs():
    table = sh.build_table("columns_4", {k: [v] for k, v in H1.items()}, refine=False)
    assert sh.lookup_heave(table, n_columns=4, **H1).trusted
    for extra in ({"n_columns": 8}, {"heading_deg": 90}):
        with pytest.raises(ValueError):
            sh.lookup_heave(table, **extra, **H1)
    curve = sh.build_rao_table({"period_s": [20], "zeta": [0.05]}, refine=False)
    with pytest.raises(ValueError, match="D_c"):
        sh.lookup_heave(curve, D_c=24, period_s=20, zeta=0.05)


@pytest.mark.parametrize("bad", [math.nan, math.inf, True, -1, "1", 1.5])
def test_invalid_cell_caps(bad):
    with pytest.raises(ValueError, match="max_cells"):
        sh.build_rao_table({"period_s": [20], "zeta": [0.05]}, max_cells=bad)


def test_invalid_refinement_parameters():
    for args in ({"tn_tol": math.nan}, {"rao_log_tol": -1}, {"refine": "False"}):
        with pytest.raises(ValueError):
            sh.build_table("columns_4", {k: [v] for k, v in H1.items()}, **args)
    with pytest.raises(ValueError):
        sh.build_rao_table({"period_s": [20], "zeta": [0.05]}, log_tol=math.inf)
    with pytest.raises(KeyError):
        sh.build_all(grid={k: [v] for k, v in H1.items()}, max_cells={"columns_5": 1})


def test_accuracy_uses_both_middle_errors_and_rejects_empty_sample():
    table = sh.build_table("columns_4", SMALL, refine=False)
    result = builder._accuracy(table, 2, 241)
    rng = random.Random(241)
    errors = []
    for _ in range(2):
        p = builder._random_point(table, rng)
        direct = sh.heave_cell(**p, n_columns=4)["Tn_s"]
        errors.append(abs(sh.lookup_heave(table, **p).values["Tn_s"] / direct - 1))
    assert result["Tn_s"]["rel_error_median"] == pytest.approx(sum(errors) / 2)
    assert result["Tn_s"]["rel_error_p90"] == pytest.approx(0.1 * min(errors) + 0.9 * max(errors))
    for count in (0, -1, True):
        with pytest.raises(ValueError):
            builder._accuracy(table, count, 241)


@pytest.mark.parametrize("n", sh.COUNTS)
def test_probe_respects_touching_columns(n):
    point = {**H1, "D_c": 240 / n}
    t = sh.build_table(f"columns_{n}", {k: [v] for k, v in point.items()}, refine=False)
    assert check(t, sh.invariants()).ok
    row = t[0]
    assert row["Tn_aw_probe_s"] == pytest.approx(row["Tn_s"] / 0.999)
    with pytest.raises(ValueError, match="overlap"):
        sh.heave_cell(**{**point, "D_c": point["D_c"] + 0.001}, n_columns=n)


@pytest.mark.parametrize("bad", [1e-200, 1e200, 10**400])
def test_unrepresentable_waterplane(bad):
    with pytest.raises(ValueError, match="D_c"):
        sh.heave_cell(**{**H1, "D_c": bad}, n_columns=4)


def test_nonfinite_log_response_is_not_a_valid_cell():
    with pytest.raises(ValueError, match="RAO"):
        sh.rao_curve_cell(1e-12, 0.05, **sh.RAO_HULL)
    with pytest.raises(ValueError, match="RAO"):
        sh.heave_cell(**{**H1, "zeta": math.ulp(0.)}, n_columns=4)


def test_reject_unusable_grid_and_invalid_name():
    for grid in (False, 0, "", []):
        with pytest.raises(ValueError, match="grid"):
            sh.build_rao_table(grid, max_cells=156, refine=False)
    with pytest.raises(ValueError, match="name"):
        sh.invariants("columns_5")


@pytest.mark.parametrize("column", ["Aw_probe_m2", "added_hand_t", "Tc_s", "rao_res_log10"])
def test_invariants_detect_infinite_output(column):
    t = sh.build_table("columns_4", {k: [v] for k, v in H1.items()}, refine=False)
    t[0][column] = math.inf
    assert not check(t, sh.invariants()).ok


def test_lookup_rejects_nonpositive_and_nonnumeric_outputs():
    t = sh.build_table("columns_4", {k: [v] for k, v in H1.items()}, refine=False)
    for zeta in (0, -1):
        with pytest.raises(ValueError, match="zeta"):
            sh.lookup_heave(t, **{**H1, "zeta": zeta})
    for outputs in ("Tn_s", ["column_overhangs"], ["T_n"]):
        with pytest.raises(ValueError, match="output"):
            sh.lookup_heave(t, outputs=outputs, **H1)


@pytest.mark.parametrize("period,zeta,periods,damping,metric", [
    (8.778988722136361, 0.012554373584731798, [8.5, 9], [0.01189207115002721, 0.012968395546510096], "rel"),
    (24.948151118009207, 0.00537923294586157, [24.9375, 25], [0.005, 0.005452538663326288], "abs"),
])
def test_curve_error_extrema(period, zeta, periods, damping, metric):
    # Samples 786 and 391 from seed 242. Recompute from the four enclosing nodes.
    t = sh.build_rao_table({"period_s": periods, "zeta": damping}, refine=False)
    estimate = sh.lookup_heave(t, period_s=period, zeta=zeta).values["rao_m_m"]
    direct = sh.rao_curve_cell(period, zeta, **sh.RAO_HULL)["rao_m_m"]
    error = abs(estimate - direct)
    stats = json.loads(SUMMARY.read_text())["rao_curve"]["accuracy"]["rao_m_m"]
    assert stats[f"{metric}_error_max"] == pytest.approx(error / direct if metric == "rel" else error)


def test_missing_cancellation_cannot_report_zero_difference(tmp_path, monkeypatch):
    doc = _deck()
    cell = doc["cells"][0]
    capture = tmp_path / "capture.json"
    capture.write_text(json.dumps({**doc, "cells": [cell]}))
    monkeypatch.setattr(builder, "DECKHAND", capture)
    row = sh.heave_cell(**cell["inputs"], n_columns=4)
    row["Tc_s"] = math.nan
    with pytest.raises(ValueError, match="Tc_s"):
        builder._deckhand({"columns_4": {json.dumps(cell["inputs"], sort_keys=True): row}})


@pytest.mark.parametrize("option", ["--workers", "--accuracy-points"])
def test_builder_rejects_empty_runs_before_writing(option, tmp_path):
    with pytest.raises(SystemExit) as exc:
        builder.main([option, "0", "--out", str(tmp_path), "--docs", str(tmp_path)])
    assert exc.value.code == 2
    assert not list(tmp_path.iterdir())


def test_fixed_hull_survives_json_round_trip():
    grid = {"period_s": [20], "zeta": [0.05]}
    hull = {**sh.RAO_HULL, "n_columns": np.int64(4), "D_c": np.float32(12)}
    table = sh.build_rao_table(grid, hull=hull, refine=False)
    assert json.loads(json.dumps(table.fixed)) == sh.RAO_HULL
    with pytest.raises(ValueError, match="hull"):
        sh.build_rao_table(grid, hull={})


@pytest.mark.parametrize("bad", [True, np.bool_(True), np.complex128(1+2j), math.inf, -1])
def test_invalid_response_cannot_pass_a_comparison(bad):
    with pytest.raises(ValueError, match="RAO"):
        sh._log_rao(bad)
    with pytest.raises(ValueError, match="rao_m_m"):
        builder._tool_error("rao_m_m", 1, bad)
    assert not sh._rel_equal(bad, 1)


def test_byte_string_is_not_a_period_grid():
    with pytest.raises(ValueError, match="period_s"):
        sh.build_rao_table({"period_s": b"1", "zeta": [0.05]}, refine=False)


def test_count_limit_before_build():
    with pytest.raises(ValueError, match="accuracy"):
        builder._check_count(10**400)
