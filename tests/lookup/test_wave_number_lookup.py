"""Linear wave dispersion as lookup tables (P14 module 22).

Small grids run in well under a second. The hand-calculated cells are worked in
docs/lookup/wave_number/README.md. The Deckhand cells are outputs of the MCP
tool ``wave_number`` recorded in data/wave_number_deckhand_cells.json.
"""

from __future__ import annotations

import json
import math
from dataclasses import replace
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics.diffraction.long_wave_limits import wavenumber
from digitalmodel.lookup import check
from digitalmodel.lookup import wave_number as wn
from digitalmodel.wave_loads.theory import apparent_period

DATA = Path(__file__).parent / "data" / "wave_number_deckhand_cells.json"
SUMMARY = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "wave_number" / "summary.json"

SMALL = {
    "dispersion": {"T": [0.1, 1.0, 5.0, 10.0, 60.0, 3600.0, 90000.0],
                   "h": [0.01, 0.5, 3.0, 10.0, 50.0, 1000.0, 12000.0]},
    "universal": {"log10_s": [-12.0, -6.0, -2.0, -1.0, 0.0, 0.5, 1.0, 2.0, 7.0]},
    "current": {"U": [-3.0, -1.0, -0.5, -0.2, 0.0, 0.2, 1.0, 3.0], "T": [0.5, 2.0, 5.0, 10.0, 30.0],
                "h": [1.0, 20.0, 3000.0]},
    "solvers": {"T": [1.0, 10.0, 3600.0, 90000.0], "h": [0.01, 10.0, 12000.0]},
}


def _small(name, refine=False):
    return wn.build_table(name, SMALL[name], refine=refine)


def _row(table, point):
    return table[table.index[tuple(float(point[a]) for a in table.inputs)]]


@pytest.mark.parametrize("name", ["dispersion", "universal", "current"])
def test_small_tables_keep_every_invariant(name):
    report = check(_small(name), wn.invariants(name))
    assert report.ok, [(v.invariant, v.cells, v.detail) for v in report.violations[:5]]
    assert all(n > 0 for n in report.checked.values()), report.checked


def test_small_current_table_holds_blocked_cells():
    t = _small("current")
    blocked = [r for r in t if r["blocked"]]
    assert blocked and all(r["U"] < 0 for r in blocked)
    assert all(math.isnan(r["k"]) for r in blocked)


def test_every_solver_meets_the_residual_limit():
    t = _small("solvers")
    assert check(t, wn.invariants("solvers")).ok
    assert all(r["errors"] == "" for r in t)
    for r in t:
        for s in ("long_wave_limits", "wave_loads", "wave_tank", "motion_forecast"):
            assert r[f"res_{s}"] <= wn.RESIDUAL_TOL, (s, r["T"], r["h"])


def test_invariants_catch_a_broken_cell():
    """Each check fails when one cell is wrong (the checks can fail)."""
    t = _small("dispersion")
    row = _row(t, {"T": 10.0, "h": 10.0})
    row["k"] *= 5.0  # k now above its neighbours at shorter period and shallower depth
    row["residual"] = 1e-6
    row["L_over_L0"] = 1.01
    row["L_over_Ls"] = 0.5
    counts = check(t, wn.invariants("dispersion")).counts()
    for name in ("k falls as T rises", "k falls as h rises", "residual <= 1e-09", "0 < L/L0 <= 1",
                 "shallow limit: L/Ls >= sqrt(1 - s/3) where s < 3"):
        assert counts[name] > 0, name
    deep = _row(t, {"T": 1.0, "h": 50.0})
    deep["L_over_L0"] = 0.999
    assert check(t, wn.invariants("dispersion")).counts()["deep limit: L/L0 >= tanh(s)"] > 0
    c = _small("current")
    _row(c, {"U": -3.0, "T": 0.5, "h": 3000.0})["blocked"] = False
    _row(c, {"U": 0.2, "T": 10.0, "h": 3000.0})["blocked"] = True
    cc = check(c, wn.invariants("current")).counts()
    assert cc["deep-water blocking bound U = -g/(4 omega)"] >= 2
    assert cc["blocking does not undo as U falls"] > 0


# Hand calculations (README, section "Hand checks"): bisection on x tanh x = s.
HAND = [
    ({"T": 10.0, "h": 50.0}, 0.04154100063, 151.252623),
    ({"T": 8.0, "h": 10.0}, 0.08864112882, 70.88340808),
    ({"T": 12.0, "h": 30.0}, 0.03549778802, 177.0021643),
    ({"T": 10.0, "h": 3.0}, 0.1182240711, 53.14641298),
    ({"T": 5.0, "h": 100.0}, 0.16102712997550614, 39.01942057),
    ({"T": 3600.0, "h": 4000.0}, 8.814079837e-06, 712857.7711),
]


@pytest.mark.parametrize("point,k,L", HAND)
def test_hand_calculations(point, k, L):
    table = wn.build_table("dispersion", {a: [v] for a, v in point.items()}, refine=False)
    assert len(table) == 1
    r = table[0]
    assert r["k"] == pytest.approx(k, rel=2e-9, abs=0)
    assert r["L"] == pytest.approx(L, rel=2e-9, abs=0)
    assert all(v in wn.AXES[a] for a, v in point.items())


def test_hand_limits_and_current():
    # Deep water: k = omega^2 / g to 1/tanh(s) - 1 = 2.07e-14.
    w = 2 * math.pi / 5.0
    assert wn.dispersion_cell(5.0, 100.0)["k"] == pytest.approx(w * w / wn.G, rel=3e-14, abs=0)
    # Shallow water: k = omega / sqrt(g h) (1 + s/6), s = 1.24e-3.
    w = 2 * math.pi / 3600.0
    r = wn.dispersion_cell(3600.0, 4000.0)
    assert r["k"] == pytest.approx(w / math.sqrt(wn.G * 4000.0) * (1 + r["s"] / 6), rel=1e-6, abs=0)
    # Deep-water current: omega = sqrt(g k) + k U, a quadratic in sqrt(k).
    for U, T, k, T_app in ((1.0, 5.0, 0.1295395311, 5.574659813),
                           (-0.5, 5.0, 0.185702415, 4.655976233)):
        c = wn.current_cell(U, T, 3000.0)
        assert c["k"] == pytest.approx(k, rel=2e-9, abs=0)
        assert c["T_app"] == pytest.approx(T_app, rel=2e-9, abs=0)
        assert U in wn.AXES["U"] and T in wn.AXES["T_current"] and 3000.0 in wn.AXES["h_current"]
    # CEM Example II-1-1 (T 10 s, d 3 m) prints d/L = 0.05641 with g = 9.8 and tables.
    assert wn.dispersion_cell(10.0, 3.0)["h_over_L"] == pytest.approx(0.05641, rel=1e-3)


def test_deckhand_tool_matches_the_table():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    assert len(doc["cells"]) == 18
    pairs = (("wave_number_rad_per_m", "k"), ("wavelength_m", "L"), ("phase_speed_m_s", "c"),
             ("kh", "kh"), ("depth_to_wavelength", "h_over_L"),
             ("wavelength_to_deep_water_wavelength", "L_over_L0"),
             ("wavelength_to_shallow_water_wavelength", "L_over_Ls"))
    for c in doc["cells"]:
        p = c["inputs"]
        assert p["T"] in wn.AXES["T"] and p["h"] in wn.AXES["h"], p
        assert c["tool_args"]["period_s"] == p["T"] and c["tool_args"]["water_depth_m"] == p["h"]
        row = wn.dispersion_cell(p["T"], p["h"], p["g"])
        for tool, col in pairs:
            assert row[col] == pytest.approx(c[tool], rel=1e-14, abs=0), (p, col)
        regime = "deep" if row["deep"] else "shallow" if row["shallow"] else "intermediate"
        assert c["depth_regime"] == regime, p


def test_limits_at_the_ends_of_the_depth_range():
    t = _small("dispersion")
    for r in t:
        if r["h"] == 12000.0 and r["T"] <= 60.0:
            assert 1.0 - r["L_over_L0"] <= 1e-11
        if r["h"] == 0.01 and r["T"] >= 10.0:
            assert 1.0 - r["L_over_Ls"] <= r["s"] / 6.0 * 1.01
    u = _small("universal")
    assert u[0]["L_over_Ls"] == pytest.approx(1.0, rel=1e-12, abs=0)
    assert u[-1]["L_over_L0"] == 1.0


def test_universal_table_refines_where_the_ratios_bend():
    t = wn.build_table("universal", {"log10_s": [-12.0, -6.0, 0.0, 6.0, 7.0]}, max_cells=500)
    xs = t.axes["log10_s"]
    # Both ratios change by less than the 1e-4 tolerance below s = 1e-9 (L/L0 is
    # about sqrt(s), L/Ls about 1 - s/6): no node is added between -12 and -9.
    assert [x for x in xs if x < -9.0] == [-12.0]
    # The bend from shallow to deep water gets the nodes.
    assert sum(1 for x in xs if -3.0 < x < 1.5) > 30
    assert t.meta["refine_passes"] >= 4


def test_lookup_wave_matches_a_direct_call():
    t = wn.build_table("universal")
    for T, h in ((10.0, 20.0), (7.3, 41.0), (0.37, 0.02), (5000.0, 3.0), (13.0, 11000.0)):
        got = wn.lookup_wave(t, T, h)
        assert got["result"].trusted
        assert got["k"] == pytest.approx(wn.dispersion_cell(T, h)["k"], rel=2e-7, abs=0)
    # Other gravity: the same table (k h depends on omega^2 h / g only).
    got = wn.lookup_wave(t, 10.0, 20.0, 9.7)
    assert got["k"] == pytest.approx(wavenumber(2 * math.pi / 10.0, 20.0, 9.7), rel=2e-7, abs=0)


def test_lookup_wave_refuses_bad_inputs():
    t = _small("universal")
    for bad in (math.nan, math.inf, -math.inf, 0.0, -1.0, True, np.bool_(True)):
        with pytest.raises(ValueError):
            wn.lookup_wave(t, bad, 10.0)
        with pytest.raises(ValueError):
            wn.lookup_wave(t, 10.0, bad)
    with pytest.raises(ValueError, match="universal"):
        wn.lookup_wave(_small("dispersion"), 10.0, 10.0)
    a = wn.lookup_wave(t, np.int64(10), np.int32(20))
    b = wn.lookup_wave(t, 10.0, 20.0)
    assert a["k"] == b["k"]
    far = wn.lookup_wave(t, 1e6, 0.001)  # s below the axis
    assert far["result"].outside_grid == ["log10_s"] and not far["result"].trusted


def test_lookup_current_uses_the_ratio():
    uni = wn.build_table("universal")
    cur = wn.build_table("current", {"U": [-0.5, 0.0, 0.5, 1.0], "T": [5.0, 8.0, 10.0],
                                     "h": [20.0, 50.0]}, refine=False)
    node = wn.lookup_current(cur, uni, 0.5, 8.0, 50.0)
    assert node["result"].trusted
    assert node["k"] == pytest.approx(wn.current_cell(0.5, 8.0, 50.0)["k"], rel=5e-7, abs=0)
    mid = wn.lookup_current(cur, uni, np.float64(0.7), np.int64(9), 30.0)
    assert mid["k"] == pytest.approx(wn.current_cell(0.7, 9.0, 30.0)["k"], rel=1e-2)
    for bad in (math.nan, math.inf, True):
        with pytest.raises(ValueError):
            wn.lookup_current(cur, uni, bad, 8.0, 50.0)
    with pytest.raises(ValueError, match="current"):
        wn.lookup_current(uni, uni, 0.5, 8.0, 50.0)


@pytest.mark.parametrize("bad", [math.nan, math.inf, 0.0, -1.0, True, np.bool_(False)])
def test_cells_refuse_bad_inputs(bad):
    with pytest.raises(ValueError):
        wn.dispersion_cell(bad, 10.0)
    with pytest.raises(ValueError):
        wn.dispersion_cell(10.0, bad)
    with pytest.raises(ValueError):
        wn.current_cell(0.5, bad, 50.0)
    if not (isinstance(bad, float) and math.isfinite(bad)):
        with pytest.raises(ValueError):
            wn.current_cell(bad, 10.0, 50.0)


def test_numpy_scalars_give_the_float_result():
    assert wn.dispersion_cell(np.int64(10), np.int32(20)) == wn.dispersion_cell(10.0, 20.0)
    assert wn.dispersion_cell(np.float32(0.5), np.float64(3.0)) == wn.dispersion_cell(
        float(np.float32(0.5)), 3.0)
    assert wn.current_cell(np.int64(1), np.int64(5), np.int64(3000)) == wn.current_cell(1.0, 5.0, 3000.0)


@pytest.mark.parametrize("flag", [True, np.bool_(True)])
def test_boolean_input_is_refused(flag):
    for args in ((flag, 10.0), (1.0, flag), (1.0, 10.0, flag)):
        with pytest.raises(ValueError):
            wavenumber(*args)
    with pytest.raises(ValueError):
        apparent_period(10.0, 50.0, flag)


def test_floating_range_is_refused():
    for args in ((1e160, 10.0), (100.0, 1e306), (1e-200, 10.0)):
        with pytest.raises(ValueError):
            wavenumber(*args)
    assert math.isfinite(wavenumber(2 * math.pi / 90000.0, 0.01))
    assert math.isfinite(wavenumber(2 * math.pi / 0.1, 12000.0))


def test_non_finite_current_is_refused():
    for bad in (math.nan, math.inf, -math.inf):
        with pytest.raises(ValueError, match="current") as exc:
            apparent_period(10.0, 50.0, bad)
        assert "block" not in str(exc.value)


def test_build_table_refuses_an_unknown_name():
    with pytest.raises(ValueError, match="name must be one of"):
        wn.build_table("square")
    with pytest.raises(ValueError, match="name must be one of"):
        wn.invariants("square")


def test_summary_matches_a_rebuild():
    doc = json.loads(SUMMARY.read_text(encoding="utf-8"))
    for name in ("dispersion", "universal"):
        t = wn.build_table(name)
        assert doc["tables"][name]["refined"]["cells"] == len(t)
        assert doc["tables"][name]["refined"]["axes"] == {k: len(v) for k, v in t.axes.items()}
        assert check(t, wn.invariants(name)).ok
    assert doc["violations_module_tables"] == 0
    assert doc["cells_refined_total"] == sum(doc["tables"][n]["refined"]["cells"] for n in wn.TABLES)
    breaks = doc["tables"]["solvers"]["refined"]["breaks_by_solver"]
    for s, e in breaks.items():
        assert (e["cells"] == 0) == (e["issue"] is None), s
        if e["cells"]:
            assert e["issue"] == wn.SOLVER_BREAK_ISSUES[s]
    assert doc["violations_solvers_table"] == sum(e["cells"] for e in breaks.values())
    assert all(p["as_expected"] or p["issue"] for p in doc["probes"])
    assert all(h["within"] for h in doc["hand_checks"])


@pytest.mark.parametrize("bad", [None, True, np.bool_(True), np.array(True), "1", "", [], 10**400,
                                math.nan, math.inf])
def test_numeric_inputs_are_checked_before_conversion(bad):
    uni, cur = _small("universal"), _small("current")
    for f, args, start in (
        (wn.universal_cell, [0], 0), (wn.solvers_cell, [10, 10], 0),
        (wn.dispersion_cell, [10, 10, wn.G], 0), (wn.current_cell, [0, 10, 10], 0),
        (wn.lookup_wave, [uni, 10, 10, wn.G], 1), (wn.lookup_current, [cur, uni, 0, 10, 10], 2),
    ):
        for i in range(start, len(args)):
            with pytest.raises(ValueError):
                f(*args[:i], bad, *args[i + 1:])
    with pytest.raises(ValueError, match="log10_s"):
        wn.build_table("universal", {"log10_s": [bad]}, refine=False)


@pytest.mark.parametrize("bad", [0, -1])
def test_solver_grid_needs_positive_period_and_depth(bad):
    with pytest.raises(ValueError, match="T"):
        wn.solvers_cell(bad, 10)
    with pytest.raises(ValueError, match="h"):
        wn.solvers_cell(10, bad)


@pytest.mark.parametrize("kwargs", [
    {"max_cells": True}, {"max_cells": math.nan}, {"max_cells": 1.5},
    {"refine": "False"}, {"ratio_tol": math.nan}, {"ratio_tol": True}, {"ratio_tol": -1},
    {"grid": {"unknown": [1]}}, {"grid": {"log10_s": "1"}},
])
def test_grid_controls_cannot_silently_change_the_sweep(kwargs):
    kwargs.setdefault("grid", {"log10_s": [0]})
    with pytest.raises(ValueError):
        wn.build_table("universal", **kwargs)


def test_build_all_rejects_misspelled_table():
    with pytest.raises(ValueError, match="grid"):
        wn.build_all(grid={**SMALL, "currents": {}}, refine=False)


def test_clamped_still_water_is_untrusted_on_current():
    narrow = wn.build_table("universal", {"log10_s": [3, 4]}, refine=False)
    result = wn.lookup_current(_small("current"), narrow, 0, 10, 20)["result"]
    assert not result.trusted and result.outside_grid == ["log10_s"]


def test_wave_range_errors_are_explicit():
    # L/Ls = sqrt(s)/kh and L/L0 = s/kh even if g*h or g*T*T overflows.
    for T, h in ((10, 1e308), (1e154, 10)):
        r = wn.dispersion_cell(T, h)
        assert r["L_over_Ls"] == pytest.approx(math.sqrt(r["s"]) / r["kh"], rel=1e-14, abs=0)
        assert r["L_over_L0"] == pytest.approx(r["s"] / r["kh"], rel=1e-14, abs=0)
    with pytest.raises(ValueError, match="log10_s"):
        wn.universal_cell(309)
    with pytest.raises(ValueError):
        wn.lookup_wave(_small("universal"), 1, 1e-320)


@pytest.mark.parametrize("U,T,h", [(1e16, 10, 10), (1e10, 10, 10), (0, 1e-160, 10)])
def test_unresolved_current_is_not_a_physical_result(U, T, h):
    with pytest.raises(ValueError):
        wn.current_cell(U, T, h)


def test_current_refuses_false_blocking_near_deep_limit():
    # The maximum of sqrt(g*k) + U*k exceeds omega here, but the solver's
    # discrete search can miss both roots. Never report this as blocked.
    limit = -wn.G * 4 / (8 * math.pi)
    assert wn.current_cell(limit, 4, 3000)["blocked"]
    with pytest.raises(ValueError, match="blocking"):
        wn.current_cell(limit * (1 - 1e-5), 4, 3000)


def test_current_invariants_refuse_missing_unblocked_k():
    table = _small("current")
    _row(table, {"U": 1, "T": 10, "h": 20})["k"] = math.nan
    assert not check(table, wn.invariants("current")).ok


def test_summary_reflects_merged_solver_fixes():
    doc = json.loads(SUMMARY.read_text(encoding="utf-8"))
    assert doc["violations_total"] == 0
    assert all(p["as_expected"] for p in doc["probes"])


def test_finite_depth_blocking_needs_no_propagating_root():
    # At this trial k the absolute frequency is above omega. Since it starts
    # at zero, continuity guarantees a smaller propagating root.
    U, k = -1.59494357, 1.483372
    assert math.sqrt(wn.G * k * math.tanh(k)) + U * k > math.tau / 5
    with pytest.raises(ValueError, match="blocking"):
        wn.current_cell(U, 5, 1)


def test_current_error_median_uses_both_middle_samples():
    # Independent trilinear interpolation and bisection, seed 2211, 500 cases.
    timing = json.loads(SUMMARY.read_text(encoding="utf-8"))["timing"]
    assert timing["rel_error_k_current_table_via_ratio"]["median"] == pytest.approx(
        0.000294633032457, rel=1e-8, abs=0)


@pytest.mark.parametrize("bad", [np.array(0.), bytearray(b"0")])
def test_wave_grid_requires_numeric_sequences(bad):
    with pytest.raises(ValueError, match="log10_s"):
        wn.build_table("universal", {"log10_s": bad}, refine=False)


def test_coarse_universal_lookup_checks_the_dispersion_root():
    # At s=1, x*tanh(x)=1 brackets kh between 1.1996786 and 1.1996787.
    T = math.tau / math.sqrt(wn.G)
    assert 1.1996786 * math.tanh(1.1996786) < 1 < 1.1996787 * math.tanh(1.1996787)
    uni = wn.build_table("universal", {"log10_s": [-1, 1]}, refine=False)
    wave = wn.lookup_wave(uni, T, 1)
    assert 1.1996786 < wn.dispersion_cell(T, 1)["k"] < 1.1996787
    result = wave["result"]
    assert result.checks_failed == ["propagating wave root not bracketed within 1%"]
    assert not result.trusted
    assert replace(result, checks_failed=[]).trusted
    cur = wn.build_table("current", {"U": [0], "T": [T], "h": [1]}, refine=False)
    assert not wn.lookup_current(cur, uni, 0, T, 1)["result"].trusted


def test_opposing_current_lookup_checks_the_propagating_root():
    # kh > 480, so tanh(kh) rounds to 1. Solve U*k + sqrt(g*k) = omega
    # for the smaller root in sqrt(k), the wave travelling upstream.
    U, T, h = -1.25, 4, 1000
    omega = math.tau / T
    k = (2 * omega / (math.sqrt(wn.G) + math.sqrt(wn.G + 4 * U * omega))) ** 2
    assert k == pytest.approx(0.48117974182)
    uni = wn.build_table("universal", refine=False)
    cur = wn.build_table("current", {"U": [-1.5, -1], "T": [T], "h": [h]}, refine=False)
    wave = wn.lookup_current(cur, uni, U, T, h)
    assert wn.current_cell(U, T, h)["k"] == pytest.approx(k)
    assert not wave["result"].trusted
    assert wn.lookup_current(cur, uni, -1, T, h)["result"].trusted
