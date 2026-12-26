"""Towline load and required bollard pull as lookup tables (P14 module 23).

Small grids run in well under a second. The hand-calculated cells are worked in
docs/lookup/towline/README.md. The Deckhand cells are outputs of the MCP tools
``bollard_pull_required`` and ``towline_load`` recorded in
data/towline_deckhand_cells.json.
"""

from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.lookup import check
from digitalmodel.lookup import towline as tl
from digitalmodel.marine_operations.towing.design_checks import TowEquipment, check_towing_gear

DATA = Path(__file__).parent / "data" / "towline_deckhand_cells.json"
SUMMARY = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "towline" / "summary.json"

SMALL = {
    "pull": {"tow_speed_m_s": [0.0, 2.0], "wind_speed_m_s": [0.0, 20.0, 100.0],
             "current_speed_m_s": [0.0, 1.0, 10.0], "hs_m": [0.0, 5.0, 30.0],
             "tug_efficiency": [0.05, 0.8, 1.0], "reflection_coefficient": [0.0, 0.67, 1.0]},
    "speed_unit": {"tow_speed_m_s": [0.0, 1.0, 5.0], "wind_speed_m_s": [0.0, 20.0, 100.0],
                   "current_speed_m_s": [0.0, 1.0, 10.0]},
    "drift_unit": {"hs_m": [0.0, 2.0, 30.0], "reflection_coefficient": [0.0, 0.45, 1.0]},
    "gear": {"bp_t": [0.1, 20.394324259558, 40.0, 70.0, 90.0, 100.0, 101.971621297793, 1000.0],
             "dynamic_factor": [1.0, 2.0, 5.0]},
    "gear_check": {"bp_t": [1.0, 40.0, 70.0, 1000.0], "selected_mbl_t": [1.0, 175.0, 10_000.0]},
    "drift_head": {"tow_speed_m_s": [0.0, 2.0], "current_speed_m_s": [0.0, 1.0, 10.0],
                   "wind_speed_m_s": [0.0, 25.0, 100.0]},
    "drift_beam": {"tow_speed_m_s": [0.0, 2.0], "current_speed_m_s": [0.0, 1.0, 10.0],
                   "wind_speed_m_s": [0.0, 25.0, 100.0]},
}


def _small(name):
    return tl.build_table(name, SMALL[name], refine=False)


def _row(table, point):
    return table[table.index[tuple(float(point[a]) for a in table.inputs)]]


@pytest.mark.parametrize("name", tl.TABLES)
def test_small_tables_keep_every_invariant(name):
    report = check(_small(name), tl.invariants(name))
    assert report.ok, [(v.invariant, v.cells, v.detail) for v in report.violations[:5]]
    assert all(n > 0 for n in report.checked.values()), report.checked


def test_invariants_catch_a_broken_cell():
    """The key invariants fail when one cell is wrong (the checks can fail)."""
    t = _small("pull")
    point = {a: t.axes[a][1] for a in t.inputs}
    row = _row(t, point)
    row["required_bp_t"] = row["towline_load_t"] / row["tug_efficiency"] * 0.99
    other = _row(t, {**point, "tug_efficiency": t.axes["tug_efficiency"][0]})
    other["towline_load_t"] = -1.0
    counts = check(t, tl.invariants("pull")).counts()
    for name in ("required BP >= towline load / efficiency",
                 "towline load non-decreasing in tow_speed_m_s",
                 "towline load non-decreasing in wind_speed_m_s",
                 "towline load = wind + current + wave drift"):
        assert counts[name] > 0, name
    g = _small("gear")
    _row(g, {"bp_t": 70.0, "dynamic_factor": 1.0})["n001_mbl_other_t"] = 300.0
    assert check(g, tl.invariants("gear")).counts()["n001_mbl_other_t non-decreasing in BP"] > 0


# Hand calculations (README, section "Hand checks"); values from the formulas,
# worked independently of the module.
HAND = [
    (tl.pull_cell, dict(tow_speed_m_s=0.0, wind_speed_m_s=36.0, current_speed_m_s=1.0, hs_m=5.0,
                        tug_efficiency=0.8, reflection_coefficient=0.67, wind_area_m2=2000.0,
                        shape_coefficient=1.2, bow_area_m2=800.0, drag_coefficient=1.0,
                        beam_m=40.0),
     {"wind_t": 193.4752438, "current_t": 41.80836473, "wave_drift_t": 57.5153125,
      "required_bp_t": 365.9986513}),
    (tl.pull_cell, dict(tow_speed_m_s=2.0, wind_speed_m_s=10.0, current_speed_m_s=0.5, hs_m=5.0,
                        tug_efficiency=0.4, reflection_coefficient=0.45, wind_area_m2=800.0,
                        shape_coefficient=1.1, bow_area_m2=400.0, drag_coefficient=1.2,
                        beam_m=25.0),
     {"wind_t": 7.882324749, "current_t": 156.7813677, "wave_drift_t": 16.21582031,
      "required_bp_t": 452.1987820}),
    (tl.gear_cell, dict(bp_t=70.0, dynamic_factor=1.0),
     {"n001_mbl_other_t": 175.0, "n001_leg_other_t": 215.0, "dnv2020_mbl_t": 153.7171344,
      "dnv2010_mbl_t": 176.4, "abs2014_mbl_t": 140.0}),
    (tl.gear_cell, dict(bp_t=40.0, dynamic_factor=1.5),
     {"n001_mbl_other_t": 120.0, "n001_leg_other_t": 150.0, "dnv2010_mbl_t": 180.0}),
    (lambda **k: tl.drift_cell(**k, heading="beam"),
     dict(tow_speed_m_s=2.0, current_speed_m_s=0.0, wind_speed_m_s=25.0, water_area_m2=0.0,
          water_cd=0.0, air_area_m2=3000.0, air_cd=1.0),
     {"towline_load_n": 91792.33301, "side_force_n": 1147404.163, "resultant_n": 1151070.0}),
    (tl.drift_unit_cell, dict(hs_m=4.0, reflection_coefficient=0.88), {"drift_unit_t_m": 1.58752}),
    (tl.speed_unit_cell, dict(tow_speed_m_s=1.0, wind_speed_m_s=20.0, current_speed_m_s=1.0),
     {"wind_unit_t_m2": 0.02743138585, "current_unit_t_m2": 0.2090418237}),
]


@pytest.mark.parametrize("func,point,expect", HAND)
def test_hand_calculations(func, point, expect):
    row = func(**point)
    for col, hand in expect.items():
        assert row[col] == pytest.approx(hand, rel=1e-8, abs=0), col


def test_tow_speed_adds_to_wind_and_current():
    """The module's transit case: tow speed V adds to head wind and head current."""
    base = dict(hs_m=2.0, tug_efficiency=0.8, reflection_coefficient=0.67, wind_area_m2=900.0,
                shape_coefficient=1.0, bow_area_m2=300.0, drag_coefficient=0.9, beam_m=30.0)
    moving = tl.pull_cell(tow_speed_m_s=1.5, wind_speed_m_s=12.0, current_speed_m_s=0.5, **base)
    still = tl.pull_cell(tow_speed_m_s=0.0, wind_speed_m_s=13.5, current_speed_m_s=2.0, **base)
    assert moving == still


def test_unit_tables_rebuild_pull_exactly_on_nodes():
    """pull is linear in areas, Cs, Cd and beam, so the unit tables give it exactly."""
    su, du = _small("speed_unit"), _small("drift_unit")
    p = dict(tow_speed_m_s=1.0, wind_speed_m_s=20.0, current_speed_m_s=1.0, hs_m=2.0,
             reflection_coefficient=0.45, tug_efficiency=0.8, wind_area_m2=1234.0,
             shape_coefficient=1.3, bow_area_m2=456.0, drag_coefficient=0.7, beam_m=33.0)
    s = _row(su, p)
    d = _row(du, p)
    load = (s["wind_unit_t_m2"] * 1234.0 * 1.3 + s["current_unit_t_m2"] * 456.0 * 0.7
            + d["drift_unit_t_m"] * 33.0)
    direct = tl.pull_cell(**p)
    assert load == pytest.approx(direct["towline_load_t"], rel=1e-12, abs=0)
    assert load / 0.8 == pytest.approx(direct["required_bp_t"], rel=1e-12, abs=0)
    # The 11-axis table interpolates exactly along its linear axes too.
    t = _small("pull")
    t_lin = tl.build_table("pull", {**SMALL["pull"], "tug_efficiency": [0.8]}, refine=False)
    q = dict(p, wind_speed_m_s=20.0, current_speed_m_s=1.0, hs_m=5.0, reflection_coefficient=0.67,
             tow_speed_m_s=2.0)
    r = tl.lookup_towline(t_lin, ["required_bp_t"], **q)
    assert r.values["required_bp_t"] == pytest.approx(tl.pull_cell(**q)["required_bp_t"],
                                                      rel=1e-12, abs=0)
    assert r.trusted and len(t) > len(t_lin)


def test_deckhand_tools_match_the_module():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    assert len(doc["pull_cells"]) == 16 and len(doc["gear_cells"]) == 16
    for c in doc["pull_cells"]:
        p, a = c["inputs"], c["tool_args"]
        # The tool has no tow speed: the capture fed V_tow + V_wind and V_tow + V_current.
        assert a["wind_speed_m_s"] == p["wind_speed_m_s"] + p["tow_speed_m_s"]
        assert a["current_speed_m_s"] == p["current_speed_m_s"] + p["tow_speed_m_s"]
        row = tl.pull_cell(**p)
        res = c["result"]
        for tool, col in (("wind_force_tf", "wind_t"), ("current_force_tf", "current_t"),
                          ("wave_drift_force_tf", "wave_drift_t"),
                          ("tow_force_tf", "towline_load_t"),
                          ("required_bollard_pull_tf", "required_bp_t")):
            assert row[col] == pytest.approx(res[tool], rel=1e-12, abs=1e-12), (tool, p)
    withheld = 0
    for c in doc["gear_cells"]:
        p, res = c["inputs"], c["result"]
        g = tl.gear_cell(p["bp_t"], 1.0)
        k = "benign" if p["benign"] else "other"
        assert g[f"n001_mbl_{k}_t"] == pytest.approx(res["required_towline_mbl_t"], rel=1e-12)
        assert g[f"n001_leg_{k}_t"] == pytest.approx(res["required_bridle_leg_ulc_t"], rel=1e-12)
        if p["selected_mbl_t"] is None:
            continue
        ok = check_towing_gear(TowEquipment(p["bp_t"] * tl.N_PER_TF, 1.0,
                                            p["selected_mbl_t"] * tl.N_PER_TF, 1e12),
                               benign_area=p["benign"]).towline_ok
        if res["towline_strong_enough"] is None:
            # The tool withholds a verdict while a unit check warns.
            assert c["warnings"] and "withheld" in c["warnings"][-1]
            withheld += 1
        else:
            assert res["towline_strong_enough"] is ok, p
    assert withheld == 2


def test_every_probe_behaves_as_expected():
    # The 14 probes that failed on this PR's base (#6399 booleans, #6400 overflow)
    # pass since main fixed both (#6555, #6556).
    rows = tl.run_probes()
    assert len(rows) == 63
    assert [r["probe"] for r in rows if not r["as_expected"]] == []


def test_rule_factors_have_no_step_at_their_breakpoints():
    for col, bp in (("n001_factor_other", 40.0), ("n001_factor_other", 100.0),
                    ("dnv2010_factor", 40.0), ("dnv2010_factor", 90.0),
                    ("dnv2020_factor", 200.0 / 9.80665), ("dnv2020_factor", 1000.0 / 9.80665)):
        lo, hi = tl.gear_cell(bp * (1 - 1e-9), 1.0)[col], tl.gear_cell(bp, 1.0)[col]
        assert abs(hi - lo) < 1e-8, (col, bp)


def test_gear_check_refines_on_the_pass_fail_boundary():
    t = tl.build_table("gear_check", {"bp_t": [70.0], "selected_mbl_t": [100.0, 1000.0]})
    vals = t.axes["selected_mbl_t"]
    lo = max(v for v in vals if v < 175.0 * (1 - 1e-9))
    hi = min(v for v in vals if v >= 175.0 * (1 - 1e-9))
    # Six geometric passes narrow the 100-1000 bracket to a ratio of 10 ** (1 / 64).
    assert hi / lo < 10 ** (1 / 64) * 1.0001
    assert t.meta["refine_passes"] == 6


def test_speed_unit_refines_where_the_load_bends():
    t = tl.build_table("speed_unit", {"tow_speed_m_s": [0.0], "wind_speed_m_s": [0.0, 100.0],
                                      "current_speed_m_s": [0.0]}, max_cells=200)
    assert len(t.axes["wind_speed_m_s"]) > 10


@pytest.mark.parametrize("bad", [math.nan, math.inf, -1.0, True, np.bool_(True), None])
def test_cells_refuse_a_bad_tow_speed(bad):
    with pytest.raises(ValueError):
        tl.speed_unit_cell(bad, 10.0, 1.0)
    with pytest.raises(ValueError):
        tl.drift_cell(bad, 1.0, 10.0, 1.0, 1.0, 1.0, 1.0)


_CELL_ARGS = {
    "pull_cell": (tl.pull_cell, dict(
        tow_speed_m_s=1.0, wind_speed_m_s=20.0, current_speed_m_s=1.0, hs_m=2.0,
        tug_efficiency=0.8, reflection_coefficient=0.67, wind_area_m2=1000.0,
        shape_coefficient=1.0, bow_area_m2=500.0, drag_coefficient=1.0, beam_m=30.0)),
    "speed_unit_cell": (tl.speed_unit_cell, dict(
        tow_speed_m_s=1.0, wind_speed_m_s=20.0, current_speed_m_s=1.0)),
    "drift_unit_cell": (tl.drift_unit_cell, dict(hs_m=2.0, reflection_coefficient=0.67)),
    "gear_cell": (tl.gear_cell, dict(bp_t=60.0, dynamic_factor=1.0)),
    "gear_check_cell": (tl.gear_check_cell, dict(bp_t=60.0, selected_mbl_t=175.0)),
    "drift_cell": (tl.drift_cell, dict(
        tow_speed_m_s=1.0, current_speed_m_s=1.0, wind_speed_m_s=10.0, water_area_m2=1.0,
        water_cd=1.0, air_area_m2=1.0, air_cd=1.0)),
}
_CELL_CASES = [(c, a) for c, (_, kw) in _CELL_ARGS.items() for a in kw]


@pytest.mark.parametrize("bad", [np.bool_(True), np.bool_(False), True, None, "2", math.nan])
@pytest.mark.parametrize("cell,arg", _CELL_CASES)
def test_every_cell_input_refuses_booleans_none_text_and_nan_by_name(cell, arg, bad):
    # numpy.bool_ is not a bool subclass; before the fix it was read as 1 or 0.
    fn, kw = _CELL_ARGS[cell]
    with pytest.raises(ValueError, match=arg):
        fn(**{**kw, arg: bad})


def test_numpy_int32_and_0d_array_give_the_float_result():
    fn, kw = _CELL_ARGS["pull_cell"]
    assert fn(**{**kw, "beam_m": np.int32(30)}) == fn(**kw)
    assert fn(**{**kw, "hs_m": np.asarray(2.0)}) == fn(**kw)


def test_numpy_scalars_give_the_float_result():
    a = tl.pull_cell(np.int64(1), np.int64(20), np.float32(0.5), np.int64(2), np.float64(0.8),
                     np.float64(0.67), np.int64(1000), np.int64(1), np.int64(500), np.int64(1),
                     np.int64(30))
    b = tl.pull_cell(1.0, 20.0, float(np.float32(0.5)), 2.0, 0.8, 0.67, 1000.0, 1.0, 500.0, 1.0,
                     30.0)
    assert a == b
    assert tl.gear_cell(np.int64(60), np.int64(1)) == tl.gear_cell(60.0, 1.0)


def test_zero_inputs():
    r = tl.pull_cell(0.0, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.1)
    assert r["towline_load_t"] == 0.0 and r["required_bp_t"] == 0.0
    with pytest.raises(ValueError):
        tl.pull_cell(0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.1)  # efficiency 0
    with pytest.raises(ValueError):
        tl.gear_cell(0.0, 1.0)


def test_lookup_towline_refuses_non_finite_boolean_and_missing():
    t = _small("speed_unit")
    for bad in (math.nan, math.inf, True, np.bool_(True), np.bool_(False), None, "1"):
        with pytest.raises(ValueError, match="tow_speed_m_s"):
            tl.lookup_towline(t, tow_speed_m_s=bad, wind_speed_m_s=10.0, current_speed_m_s=1.0)
    with pytest.raises(KeyError):
        tl.lookup_towline(t, tow_speed_m_s=1.0, wind_speed_m_s=10.0)
    node = tl.lookup_towline(t, tow_speed_m_s=np.int64(1), wind_speed_m_s=np.float64(20.0),
                             current_speed_m_s=np.int32(1))
    assert node.trusted
    assert node.values["wind_unit_t_m2"] == _row(t, {"tow_speed_m_s": 1.0, "wind_speed_m_s": 20.0,
                                                     "current_speed_m_s": 1.0})["wind_unit_t_m2"]
    out = tl.lookup_towline(t, tow_speed_m_s=6.0, wind_speed_m_s=10.0, current_speed_m_s=1.0)
    assert out.outside_grid == ["tow_speed_m_s"] and not out.trusted


def test_build_table_refuses_an_unknown_name():
    with pytest.raises(ValueError, match="name must be one of"):
        tl.build_table("square")
    with pytest.raises(ValueError, match="name must be one of"):
        tl.invariants("square")
    with pytest.raises(ValueError, match="heading"):
        tl.drift_cell(1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, heading="quartering")


def test_summary_matches_a_rebuild():
    doc = json.loads(SUMMARY.read_text(encoding="utf-8"))
    total = 0
    for name in tl.TABLES:
        if name == "pull":
            continue  # about 60 s to build and check; the script records it
        t = tl.build_table(name)
        assert doc["tables"][name]["refined"]["cells"] == len(t), name
        assert doc["tables"][name]["refined"]["axes"] == {k: len(v) for k, v in t.axes.items()}
        total += len(check(t, tl.invariants(name)).violations)
    pull = doc["tables"]["pull"]
    assert pull["base"]["cells"] == math.prod(len(tl.AXES[a]) for a in tl._PULL_AXES)
    assert pull["refined"]["cells"] == math.prod(pull["refined"]["axes"].values())
    assert doc["violations_total"] == total == 0
    assert doc["cells_refined_total"] == sum(p["refined"]["cells"] for p in doc["tables"].values())
    assert len(doc["probes"]) == 63
    assert sum(1 for p in doc["probes"] if not p["as_expected"]) == 0
