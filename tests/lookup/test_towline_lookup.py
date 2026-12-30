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

from scripts.lookup import build_towline_table as builder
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
     {"wind_t": 193.79241637, "current_t": 41.80836473, "wave_drift_t": 57.5153125,
      "required_bp_t": 366.39511700}),
    (tl.pull_cell, dict(tow_speed_m_s=2.0, wind_speed_m_s=10.0, current_speed_m_s=0.5, hs_m=5.0,
                        tug_efficiency=0.4, reflection_coefficient=0.45, wind_area_m2=800.0,
                        shape_coefficient=1.1, bow_area_m2=400.0, drag_coefficient=1.2,
                        beam_m=25.0),
     {"wind_t": 7.895246593, "current_t": 156.7813677, "wave_drift_t": 16.21582031,
      "required_bp_t": 452.23108663}),
    (tl.gear_cell, dict(bp_t=70.0, dynamic_factor=1.0),
     {"n001_mbl_other_t": 175.0, "n001_leg_other_t": 215.0, "dnv2020_mbl_t": 153.7171344,
      "dnv2010_mbl_t": 176.4, "abs2014_mbl_t": 140.0}),
    (tl.gear_cell, dict(bp_t=40.0, dynamic_factor=1.5),
     {"n001_mbl_other_t": 120.0, "n001_leg_other_t": 150.0, "dnv2010_mbl_t": 180.0}),
    (lambda **k: tl.drift_cell(**k, heading="beam"),
     dict(tow_speed_m_s=2.0, current_speed_m_s=0.0, wind_speed_m_s=25.0, water_area_m2=0.0,
          water_cd=0.0, air_area_m2=3000.0, air_cd=1.0),
     {"towline_load_n": 91942.81225, "side_force_n": 1149285.1531, "resultant_n": 1152957.0}),
    (tl.drift_unit_cell, dict(hs_m=4.0, reflection_coefficient=0.88), {"drift_unit_t_m": 1.58752}),
    (tl.speed_unit_cell, dict(tow_speed_m_s=1.0, wind_speed_m_s=20.0, current_speed_m_s=1.0),
     {"wind_unit_t_m2": 0.02747635533, "current_unit_t_m2": 0.2090418237}),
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
        # The recorded server used 1.220 kg/m³. Main adopted 1.222 in #6558.
        wind_delta = res["wind_force_tf"] * (1.222 / 1.220 - 1)
        correction = {"wind_t": wind_delta, "towline_load_t": wind_delta,
                      "required_bp_t": wind_delta / p["tug_efficiency"]}
        for tool, col in (("wind_force_tf", "wind_t"), ("current_force_tf", "current_t"),
                          ("wave_drift_force_tf", "wave_drift_t"),
                          ("tow_force_tf", "towline_load_t"),
                          ("required_bollard_pull_tf", "required_bp_t")):
            expected = res[tool] + correction.get(col, 0.0)
            assert row[col] == pytest.approx(expected, rel=1e-12, abs=1e-12), (tool, p)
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
        shape_coefficient=1.0, bow_area_m2=500.0, drag_coefficient=1.0, beam_m=30.0, height_coefficient=1.0)),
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


@pytest.mark.parametrize("bad", [-1, np.timedelta64(1, "ns"), "", [], 1j, math.inf])
@pytest.mark.parametrize("cell,arg", _CELL_CASES)
def test_invalid_scalars_are_rejected_before_conversion(cell, arg, bad):
    fn, kw = _CELL_ARGS[cell]
    with pytest.raises(ValueError, match=arg):
        fn(**{**kw, arg: bad})


@pytest.mark.parametrize("arg", ["wind_speed_m_s", "current_speed_m_s"])
def test_beam_speeds_are_magnitudes(arg):
    fn, kw = _CELL_ARGS["drift_cell"]
    with pytest.raises(ValueError, match=arg):
        fn(**{**kw, arg: -1}, heading="beam")


def test_no_infinite_cell_outputs():
    fn, kw = _CELL_ARGS["pull_cell"]
    with pytest.raises(ValueError, match="required_bp_n001_t"):
        fn(**{**kw, "tug_efficiency": 1e-304})
    for call, args in [(tl.gear_cell, (1e304, 1)), (tl.gear_cell, (70, 1e308)),
                       (tl.gear_check_cell, (1e304, 1)), (tl.gear_check_cell, (70, 1e-309))]:
        with pytest.raises(ValueError):
            call(*args)


@pytest.mark.parametrize("bad", [True, "1", np.timedelta64(1, "ns"), None, ""])
def test_grid_does_not_coerce_bad_nodes(bad):
    with pytest.raises(ValueError, match="hs_m"):
        tl.build_table("drift_unit", {"hs_m": [bad]}, refine=False)


def test_grid_rejects_ignored_overrides_and_invalid_controls():
    for kw in ({"grid": {"hs": [2]}}, {"grid": {"hs_m": "12"}}, {"grid": False},
               {"refine": "False"}, {"max_cells": math.nan}, {"max_cells": 999.5}):
        with pytest.raises(ValueError):
            tl.build_table("drift_unit", **kw)
    for kw in ({"grid": {"drift": {}}}, {"max_cells": {"gear_limit": 2}}, {"grid": 0}):
        with pytest.raises(ValueError):
            tl.build_all(refine=False, **kw)


def test_lookup_rejects_ignored_and_nonphysical_inputs():
    t = _small("drift_unit")
    for kw in ({"hs_m": -1}, {"reflection_coefficient": 1.1}, {"hs_m": np.timedelta64(1, "ns")},
               {"beam_m": 50}):
        with pytest.raises(ValueError, match=next(iter(kw))):
            tl.lookup_towline(t, **{"hs_m": 1, "reflection_coefficient": 1, **kw})


def test_compose_checks_domain_trust_and_height():
    speed, drift = _small("speed_unit"), _small("drift_unit")
    p = dict(_CELL_ARGS["pull_cell"][1], hs_m=2, reflection_coefficient=0.45)
    for key in ("beam_m", "wind_area_m2", "shape_coefficient", "bow_area_m2",
                "drag_coefficient", "tug_efficiency", "height_coefficient"):
        for bad in (True, math.nan, None, "1", -1):
            with pytest.raises(ValueError, match=key):
                builder.compose(speed, drift, {**p, key: bad})
    for kw in ({"tow_speed_m_s": 6}, {"hs_m": 31}, {"tug_efficiency": 0},
               {"tug_efficiency": 1.1}, {"beam_m": 0}, {"shape_coefficient": 1e308}):
        with pytest.raises(ValueError):
            builder.compose(speed, drift, {**p, **kw})
    p["height_coefficient"] = 1.5
    assert builder.compose(speed, drift, p)[1] == pytest.approx(tl.pull_cell(**p)["required_bp_t"])


def test_invariants_report_bad_zero_drift_and_invalid_capacity_verdict():
    drift = _small("drift_unit")
    drift[0]["drift_unit_t_m"] = 1
    assert not check(drift, tl.invariants("drift_unit")).ok
    gear = tl.build_table("gear_check", {"bp_t": [70], "selected_mbl_t": [175]}, refine=False)
    assert gear[0]["towline_ok"] and not gear[0]["bridle_ok"]
    gear[0]["towline_ok"] = False
    assert not check(gear, tl.invariants("gear_check")).ok


def test_refinement_uses_module_air_density():
    t = _small("drift_head")
    assert t.meta["refine_tol"]["wind_unit_n_m2"] == pytest.approx(0.02 * 0.611 * 105**2)


def test_even_sample_median():
    assert builder._stats([1, 2, 4, 5])["median"] == 3

def test_heading_requires_one_of_the_two_strings():
    with pytest.raises(ValueError, match="heading"):
        tl.drift_cell(**_CELL_ARGS["drift_cell"][1], heading=np.array(["head"]))


def test_compose_rejects_unknown_multiplier():
    with pytest.raises(ValueError, match="height_coef"):
        builder.compose(_small("speed_unit"), _small("drift_unit"),
                        dict(_CELL_ARGS["pull_cell"][1], height_coef=2))


def test_gear_flags_cannot_be_requested_as_interpolated_numbers():
    table = _small("gear_check")
    p = dict(bp_t=70, selected_mbl_t=150)
    assert "towline_ok" in tl.lookup_towline(table, **p).flag_boundary
    for outputs in (["towline_ok"], ["unknown"], False, "utilisation"):
        with pytest.raises(ValueError, match="outputs"):
            tl.lookup_towline(table, outputs, **p)


def test_nonfinite_scaling_cannot_pass():
    assert not tl._close(math.inf, 1)
    assert not tl._scaled({"actual": 2, "unit": 1e308, "scale": 3},
                          "actual", "unit", ["scale"])


@pytest.mark.parametrize("bad", [False, True, None, math.nan, math.inf, -1, "1", []])
def test_accuracy_cannot_report_invalid_errors_or_sample_counts(bad):
    with pytest.raises(ValueError, match="relative error"):
        builder._stats([0.0, bad])
    with pytest.raises(ValueError, match="n must"):
        builder._accuracy({}, n=bad)


def test_accuracy_uses_nearest_rank_for_small_samples():
    assert builder._stats([0.0, 0.2, 0.3, 0.6])["p99"] == 0.6
    with pytest.raises(ValueError, match="n must"):
        builder._accuracy({}, n=0)


@pytest.mark.parametrize("name", ["gear", "gear_check"])
def test_lookup_uses_gear_minima_at_actual_pull(name):
    extra = {"dynamic_factor": 1} if name == "gear" else {"selected_mbl_t": 300}
    grid = {"bp_t": [40, 70], **{k: [v] for k, v in extra.items()}}
    result = tl.lookup_towline(tl.build_table(name, grid, refine=False), bp_t=55, **extra)
    assert result.trusted
    # N001 Table 11-18 and 11.13.3.5. 55 (220 - 55) / 60 = 151.25 tf.
    if name == "gear":
        assert result.values["n001_mbl_other_t"] == pytest.approx(151.25)
        assert result.values["n001_leg_other_t"] == pytest.approx(151.25 * 1.25)
        assert result.values["dnv2010_mbl_t"] == pytest.approx(55 * (3.64 - 0.016 * 55))
        assert result.values["dnv2020_mbl_t"] == pytest.approx(55 * (2.625 - 55 * 9.80665 / 1600))
    else:
        assert result.values["required_mbl_t"] == pytest.approx(151.25)
        assert result.values["required_leg_ulc_t"] == pytest.approx(151.25 * 1.25)
        assert result.values["utilisation"] == pytest.approx(151.25 / 300)


def test_lookup_utilisation_uses_actual_capacity():
    table = tl.build_table("gear_check", {"bp_t": [55], "selected_mbl_t": [200, 400]})
    result = tl.lookup_towline(table, ["utilisation"], bp_t=55, selected_mbl_t=300)
    assert result.trusted and result.flags == {"towline_ok": True, "bridle_ok": True}
    assert result.values == {"utilisation": pytest.approx(151.25 / 300)}


@pytest.mark.parametrize("outputs", [None, ["resultant_n"]])
def test_lookup_beam_resultant_matches_vector_sum(outputs):
    point = dict(tow_speed_m_s=1, current_speed_m_s=0, wind_speed_m_s=25,
                 water_area_m2=100, water_cd=1, air_area_m2=150, air_cd=1)
    grid = {k: [v] for k, v in point.items()}
    grid.update(water_area_m2=[0, 20000], air_area_m2=[0, 50000], water_cd=[0, 5], air_cd=[0, 5])
    table = tl.build_table("drift_beam", grid, refine=False)
    result = tl.lookup_towline(table, outputs, **point)
    # Water velocity (-1, 0), wind (-1, 25). Sum drag vectors before taking the norm.
    wind = 0.5 * 1.222 * 150 * math.hypot(1, 25)
    assert result.trusted
    assert result.values["resultant_n"] == pytest.approx(math.hypot(51250 + wind, 25 * wind))
    if outputs:
        assert list(result.values) == outputs
