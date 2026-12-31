"""Morison load lookup tables (P14 module 19): invariants, hand cells, Deckhand tool."""

from __future__ import annotations

import json
import math
from decimal import Decimal
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.lookup.invariants import check
from digitalmodel.lookup import morison as ml

DATA = Path(__file__).parent / "data" / "morison_deckhand_cells.json"
SUMMARY = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "morison" / "summary.json"
RHO, G = 1025.0, 9.80665

SMALL = {
    "member": {"height_m": [2.0, 6.0, 12.0], "period_s": [6.0, 12.0], "depth_m": [30.0, 100.0]},
    "elevation": {"z_over_d": [-1.0, -0.5, 0.0], "height_m": [2.0, 10.0], "period_s": [8.0, 14.0],
                  "depth_m": [50.0]},
    "coeff": {"diameter_m": [0.5, 1.0, 4.0], "cd": [0.0, 0.65, 1.2], "cm": [0.0, 1.2, 2.0]},
    "pile": {"height_m": [2.0, 5.0, 10.0], "period_s": [8.0, 12.0], "depth_m": [30.0, 100.0],
             "diameter_m": [1.0, 4.0]},
    "instant": {"diameter_m": [0.2, 1.0], "velocity_m_s": [-1.0, 0.0, 2.0], "acceleration_m_s2": [-1.0, 0.5],
                "cd": [0.0, 0.7, 1.2], "cm": [1.0, 2.0], "cl": [0.0, 0.9, 1.5]},
}


def _small(name):
    return ml.build_table(name, SMALL[ml._kind(name)], refine=False)


@pytest.mark.parametrize("name", ["member_u0", "member_u1", "coeff_reference", "coeff_shallow", "coeff_airy_none",
                                  "elevation_u1", "pile", "instant"])
def test_every_break_has_a_known_cause(name):
    table = _small(name)
    rep = check(table, ml.invariants(name))
    assert all(n > 0 for k, n in rep.checked.items()), rep.checked
    unknown = [v for v in rep.violations if v.invariant not in ml.KNOWN_BREAKS]
    assert not unknown, unknown[:3]


def test_pile_shear_and_moment_peak_at_different_phases():
    """#6539 fixes #6374. Compare with the independent Airy member calculation."""
    row = ml.pile_cell(2.0, 8.0, 30.0, 1.0)
    assert row["shear_phase_deg"] == pytest.approx(272.5)
    assert row["phase_deg"] == pytest.approx(277.5)
    assert row["shear_kn"] >= row["inertia_shear_kn"]
    assert row["shear_kn"] == pytest.approx(row["member_shear_kn"], rel=0.005)
    assert 6374 not in ml.KNOWN_BREAKS.values()


DEEP_PILE = {"height_m": [1.0, 2.0, 4.0], "period_s": [4.0, 6.0, 8.0], "depth_m": [100.0, 200.0],
             "diameter_m": [1.0, 4.0]}
MOMENT_RULE = "pile moment = wave_loads Airy moment within 0.5 %"
SHEAR_RULE = "pile shear = wave_loads Airy shear within 0.5 %"


def test_pile_moment_matches_wave_loads_in_deep_water():
    """Since #6375 (Gauss depth quadrature, #6612) the pile moment agrees with wave_loads; no known cause is left."""
    t = ml.build_table("pile", DEEP_PILE, refine=False)
    rep = check(t, ml.invariants("pile"))
    assert rep.checked[MOMENT_RULE] == len(t) == 36
    assert MOMENT_RULE not in ml.KNOWN_BREAKS
    assert 6375 not in ml.KNOWN_BREAKS.values()
    assert not [v for v in rep.violations if v.invariant == MOMENT_RULE]
    assert ml.pile_cell(1.0, 4.0, 200.0, 1.0)["inertia_shear_kn"] == pytest.approx(
        RHO * 2.0 * math.pi / 4 * G * 0.5 / 1e3, rel=1e-6)  # tanh(kd) = 1 at kd 50


def _peak_shear_kn(h, T, d, D, cd=1.0, cm=2.0, n_phase=144):
    """Largest |base shear| over the same phases and depth nodes as morison_pile_load."""
    from digitalmodel.wind_energy import waves as W
    k = W.wave_number(T, d)
    ph = np.linspace(0.0, 2.0 * np.pi, n_phase, endpoint=False)
    jac = (d + h / 2.0 * np.cos(ph)) / d
    zk, w = W._depth_nodes(k, d, 16)
    u, a = W.kinematics(h, T, d, zk[None, :], -ph[:, None])
    f = 0.5 * W.RHO_SEAWATER * cd * D * np.abs(u) * u + W.RHO_SEAWATER * cm * math.pi / 4 * D**2 * a
    return float(np.abs((f * w).sum(axis=1) * jac).max() / 1e3)


def test_pile_shear_uses_the_cycle_peak_6374():
    """The pile shear is the largest absolute shear over all 144 phases."""
    t = ml.build_table("pile", {"height_m": [1.0, 2.0, 4.0], "period_s": [4.0, 8.0], "depth_m": [10.0, 30.0],
                                "diameter_m": [1.0, 4.0]}, refine=False)
    rep = check(t, ml.invariants("pile"))
    assert rep.checked[SHEAR_RULE] == len(t) == 24
    assert rep.ok, rep.violations
    for row in t:
        peak = _peak_shear_kn(row["height_m"], row["period_s"], row["depth_m"], row["diameter_m"])
        assert row["shear_kn"] == pytest.approx(peak, rel=1e-12)
        assert peak == pytest.approx(row["member_shear_kn"], rel=0.005)


def test_published_pile_breaks():
    """The published pile counts are those of main's morison_pile_load after #6375 (pinned)."""
    s = json.loads(SUMMARY.read_text(encoding="utf-8"))
    p = s["tables"]["pile"]
    assert p["cells"] == 7722
    assert p["invariant_breaks"] == {}
    assert p["breaks_total"] == 0 and p["known_cause_issues"] == []
    assert s["breaks_total"] == 1
    assert s["tables"]["member_u1"]["invariant_breaks"] == {"inertia_shear_kn non-decreasing in H": 1}


def test_stream_function_singular_cell_raises_runtime_error():
    """Since #6377 a singular Jacobian raises the documented RuntimeError."""
    row = ml.member_cell(15.0, 12.0, 20.0, current_m_s=1.0)
    assert row["no_convergence"]
    assert row["solver_error"] == "RuntimeError"
    assert math.isnan(row["rough_shear_kn"])


def test_order_warning_is_a_flag():
    """#6382: order 18 at H 30 m, T 13 s, d 50 m, 1 m/s has |E_N|/|E_1| above the module limit."""
    assert ml.member_cell(30.0, 13.0, 50.0, current_m_s=1.0)["order_warning"]
    assert not ml.member_cell(27.5, 13.0, 50.0, current_m_s=1.0)["order_warning"]


def test_pile_cell_records_refusal_at_twice_depth():
    """morison_pile_load refuses H >= 2d (#6376); the cell records it and the table builds."""
    row = ml.pile_cell(20.0, 8.0, 10.0, 1.0)
    assert row["pile_refused"] is True
    assert math.isnan(row["shear_phase_deg"])
    assert math.isnan(row["shear_kn"]) and math.isnan(row["member_shear_kn"])
    below = ml.pile_cell(19.9, 8.0, 10.0, 1.0)
    assert below["pile_refused"] is False and below["shear_kn"] == pytest.approx(815.958134, rel=1e-6)
    t = ml.build_table("pile", {"height_m": [2.0, 20.0], "period_s": [8.0], "depth_m": [10.0, 20.0],
                                "diameter_m": [1.0]}, refine=False)
    assert sum(r["pile_refused"] for r in t) == 1
    rep = check(t, ml.invariants("pile"))
    assert rep.checked["pile refused only at H >= 2d"] == 4
    assert not [v for v in rep.violations if v.invariant not in ml.KNOWN_BREAKS], rep.violations


BAD_SCALARS = [True, False, np.bool_(True), None, "2.0", np.timedelta64(6), np.timedelta64(6, "ns")]


@pytest.mark.parametrize("bad", BAD_SCALARS)
def test_cells_refuse_booleans_and_non_numbers(bad):
    """#6378: booleans are not read as 0 or 1 by the cells either."""
    for call in (lambda: ml.member_cell(bad, 12.0, 100.0),
                 lambda: ml.member_cell(6.0, 12.0, 100.0, current_m_s=bad),
                 lambda: ml.coeff_cell(bad, 1.05, 1.2),
                 lambda: ml.coeff_cell(1.0, bad, 1.2),
                 lambda: ml.elevation_cell(-0.5, bad, 8.0, 50.0),
                 lambda: ml.pile_cell(bad, 8.0, 30.0, 1.0),
                 lambda: ml.pile_cell(2.0, 8.0, 30.0, 1.0, cd=bad),
                 lambda: ml.pile_cell(2.0, 8.0, 30.0, bad),
                 lambda: ml.instant_cell(0.4239, bad, 0.5, 0.7, 3.29, 0.9),
                 lambda: ml.instant_cell(0.4239, 1.0, 0.5, 0.7, 3.29, 0.9, rho=bad)):
        with pytest.raises(ValueError):
            call()


@pytest.mark.parametrize("bad", [math.nan, np.float64("nan"), math.inf, True, np.bool_(False), -1.5, 0.2, None])
def test_elevation_cell_refuses_bad_elevation(bad):
    with pytest.raises(ValueError):
        ml.elevation_cell(bad, 2.0, 8.0, 50.0)


def test_elevation_cell_accepts_the_water_column_ends():
    assert ml.elevation_cell(np.int32(-1), 2.0, 8.0, 50.0)["drag_n_per_m"] > 0
    assert ml.elevation_cell(0, 2.0, 8.0, 50.0)["drag_n_per_m"] > 0


def test_scaling_invariant_catches_a_planted_break():
    table = _small("coeff_airy_none")
    row = next(r for r in table if r["diameter_m"] == 1.0 and r["cm"] == 1.2 and r["cd"] == 0.65)
    row["inertia_shear_kn"] *= 1.001
    rep = check(table, [ml.Scaling("inertia_shear_kn", "diameter_m", 2.0)])
    assert not rep.ok


def test_total_at_least_term_catches_a_planted_break():
    table = _small("coeff_reference")
    row = next(r for r in table if r["cd"] == 1.2 and r["cm"] == 1.2 and r["diameter_m"] == 1.0)
    row["total_shear_kn"] = 0.5 * row["drag_shear_kn"]
    rep = check(table, [ml._at_least("total_shear_kn", "drag_shear_kn")])
    assert not rep.ok


def _k(period, depth):
    w2 = (2 * math.pi / period) ** 2
    k = w2 / G
    for _ in range(100):
        k -= (G * k * math.tanh(k * depth) - w2) / (G * math.tanh(k * depth) + G * k * depth / math.cosh(k * depth) ** 2)
    return k


def test_hand_cell_instant_deckhand_example():
    r = ml.instant_cell(0.4239, 1.0, 0.5, 0.7, 3.29, 0.9)
    assert r["drag_n_per_m"] == pytest.approx(152.074125, rel=1e-14, abs=0)
    assert r["inertia_n_per_m"] == pytest.approx(RHO * 3.29 * math.pi / 4 * 0.4239**2 * 0.5, rel=1e-14, abs=0)
    assert r["lift_n_per_m"] == pytest.approx(195.523875, rel=1e-14, abs=0)


def test_hand_cells_airy_to_still_water():
    k, w, a = _k(16.0, 300.0), 2 * math.pi / 16.0, 1.0
    kd = k * 300.0
    r = ml.coeff_cell(1.0, 0.0, 1.6, case="airy_none")
    assert r["inertia_shear_kn"] == pytest.approx(RHO * 1.6 * math.pi / 4 * G * a * math.tanh(kd) / 1e3,
                                                  rel=1e-6, abs=0)
    r = ml.coeff_cell(2.0, 1.05, 0.0, case="airy_none")
    drag = 0.5 * RHO * 1.05 * 2.0 * (w * a / math.sinh(kd)) ** 2 * (math.sinh(2 * kd) / (4 * k) + 150.0)
    assert r["drag_shear_kn"] == pytest.approx(drag / 1e3, rel=1e-6, abs=0)
    r = ml.coeff_cell(1.0, 0.0, 2.0, case="airy_none")
    otm = RHO * 2.0 * math.pi / 4 * w**2 * a / math.sinh(kd) * (300.0 * math.sinh(kd) / k - (math.cosh(kd) - 1) / k**2)
    assert r["inertia_otm_knm"] == pytest.approx(otm / 1e3, rel=1e-6, abs=0)


def test_hand_cell_seabed_elevation():
    k, w, a = _k(18.0, 200.0), 2 * math.pi / 18.0, 1.0
    r = ml.elevation_cell(-1.0, 2.0, 18.0, 200.0)
    assert not r["stream_function"]
    assert r["drag_n_per_m"] == pytest.approx(0.5 * RHO * (w * a / math.sinh(k * 200.0)) ** 2, rel=1e-9, abs=0)
    assert r["inertia_n_per_m"] == pytest.approx(RHO * math.pi / 4 * w**2 * a / math.sinh(k * 200.0),
                                                 rel=1e-9, abs=0)


def test_hand_cell_pile_inertia_amplitude():
    k = _k(8.0, 100.0)
    r = ml.pile_cell(2.0, 8.0, 100.0, 1.0)
    assert r["inertia_amplitude_kn"] == pytest.approx(RHO * 2.0 * math.pi / 4 * G * math.tanh(k * 100.0) / 1e3,
                                                      rel=1e-9, abs=0)


def test_deckhand_tool_matches_the_table():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    assert len(doc["cells"]) == 24
    for c in doc["cells"]:
        row = ml.instant_cell(**c["inputs"], rho=doc["water_density_kg_m3"])
        res = c["result"]
        for tool_key, col in (("drag_n_per_m", "drag_n_per_m"), ("inertia_n_per_m", "inertia_n_per_m"),
                              ("total_horizontal_n_per_m", "total_n_per_m"), ("lift_n_per_m", "lift_n_per_m")):
            assert res[tool_key] == pytest.approx(row[col], rel=1e-15, abs=0), (c["inputs"], tool_key)


def test_every_accepted_probe_has_a_known_cause():
    for p in ml.range_probes():
        if not p["refused"] or p["error"] not in ("ValueError",):
            assert (p["function"], p["input"]) in ml.KNOWN_CAUSES, p


def test_numpy_inputs_equal_floats():
    assert ml.instant_cell(np.int64(1), np.int64(2), np.float32(0.5), 1, np.int64(2), 0.9) == \
        ml.instant_cell(1.0, 2.0, 0.5, 1.0, 2.0, 0.9)
    assert ml.coeff_cell(np.int64(1), np.float64(1.05), np.int64(2), case="airy_none") == \
        ml.coeff_cell(1.0, 1.05, 2.0, case="airy_none")
    assert ml.member_cell(np.int64(6), np.int64(12), np.int64(100)) == ml.member_cell(6.0, 12.0, 100.0)
    assert ml.pile_cell(np.int32(2), np.int32(8), np.int32(30), np.int32(1)) == ml.pile_cell(2.0, 8.0, 30.0, 1.0)
    assert ml.instant_cell(np.int32(1), np.int32(-2), np.int32(1), np.int32(1), np.int32(2), 0) == \
        ml.instant_cell(1.0, -2.0, 1.0, 1.0, 2.0, 0.0)


@pytest.fixture(scope="module")
def instant_table():
    return _small("instant")


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf, 0.0, -1.0, True, np.float64("nan"), np.bool_(True),
                                 np.timedelta64(1), np.timedelta64(1, "ns")])
@pytest.mark.parametrize("key", ["diameter_m", "velocity_m_s"])
def test_lookup_refuses_bad_inputs(instant_table, bad, key):
    point = {"diameter_m": 0.5, "velocity_m_s": 1.0, "acceleration_m_s2": 0.5, "cd": 1.0, "cm": 2.0, "cl": 0.9}
    if key == "velocity_m_s" and isinstance(bad, float) and math.isfinite(bad):
        pytest.skip("a finite velocity of any sign is a valid input")
    point[key] = bad
    with pytest.raises(ValueError):
        ml.lookup_load(instant_table, **point)


@pytest.mark.parametrize("bad", [0.0, math.nan, -1.0, np.timedelta64(1)])
@pytest.mark.parametrize("arg", ["diameter_m", "cd", "cm"])
def test_pile_cell_raises_other_refusals_at_h_over_2d(bad, arg):
    """At H >= 2d a bad D, Cd or Cm is raised, not hidden as a pile_refused cell."""
    if arg != "diameter_m" and bad == 0.0:
        pytest.skip("Cd 0 or Cm 0 is a valid input")
    kw = {"diameter_m": 1.0, "cd": 1.0, "cm": 2.0, arg: bad}
    with pytest.raises(ValueError):
        ml.pile_cell(20.0, 8.0, 10.0, kw.pop("diameter_m"), **kw)


def test_lookup_accepts_numpy_and_signed_kinematics(instant_table):
    res = ml.lookup_load(instant_table, ["drag_n_per_m"], diameter_m=np.int64(1), velocity_m_s=np.float32(-0.5),
                         acceleration_m_s2=0, cd=1.2, cm=1, cl=0)
    assert not res.outside_grid
    assert res.values["drag_n_per_m"] < 0


def test_lookup_refuses_elevation_outside_water():
    t = _small("elevation_u0")
    with pytest.raises(ValueError):
        ml.lookup_load(t, z_over_d=0.2, height_m=2.0, period_s=8.0, depth_m=50.0)


def test_published_summary():
    s = json.loads(SUMMARY.read_text(encoding="utf-8"))
    assert s["total_cells"] == sum(t["cells"] for t in s["tables"].values())
    assert s["breaks_total"] == sum(t["breaks_total"] for t in s["tables"].values())
    for t in s["tables"].values():
        assert set(t["invariant_breaks"]) <= set(ml.KNOWN_BREAKS), t["invariant_breaks"]
    assert s["deckhand"]["cells"] == 24 and s["deckhand"]["max_rel_diff"] <= 1e-15
    for h in s["hand_cells"]:
        assert h["rel_diff"] < 1e-6, h
        assert h["table_node"], h
    for p in s["range_probes"]:
        assert (p["refused"] and p["error"] == "ValueError") or p["known_cause_issue"] is not None, p
    for t in s["tables"].values():
        for stats in t["accuracy"].values():
            assert stats["trusted"] + stats["untrusted"] == stats["points"]
        assert "linalg_error_cells" not in t
        assert set(t.get("solver_error_cells", {})) <= {"RuntimeError"}, t["solver_error_cells"]


@pytest.fixture(scope="module")
def member_table():
    return ml.build_table("member_u0", {"height_m": [2.0, 6.0], "period_s": [8.0, 12.0], "depth_m": [50.0, 100.0]},
                          refine=False)


@pytest.mark.parametrize("extra", [{"current_m_s": 1.5}, {"cd": 2.0}, {"cm": 0.0}, {"current_m_s": math.nan},
                                   {"current_m_s": True}, {"case": "reference"}])
def test_lookup_refuses_an_input_the_table_does_not_cover(member_table, extra):
    """A current, Cd or Cm the table does not sweep is refused, not dropped."""
    with pytest.raises(ValueError):
        ml.lookup_load(member_table, ["rough_shear_kn"], height_m=4, period_s=10, depth_m=75, **extra)


def test_lookup_accepts_the_fixed_value(member_table):
    a = ml.lookup_load(member_table, ["rough_shear_kn"], height_m=4, period_s=10, depth_m=75)
    b = ml.lookup_load(member_table, ["rough_shear_kn"], height_m=np.int32(4), period_s=10, depth_m=75,
                       current_m_s=np.int32(0))
    assert a.values == b.values and a.trusted


@pytest.mark.parametrize("bad", [np.timedelta64(0), np.timedelta64(0, "ns"), Decimal(0), np.datetime64(0, "s"),
                                 np.complex128(0), np.ma.masked])
def test_lookup_refuses_a_non_number_at_the_fixed_value(member_table, bad):
    """A fixed current whose raw count equals the fixed 0 m/s is still not a number (r3 point 1)."""
    with pytest.raises(ValueError):
        ml.lookup_load(member_table, ["rough_shear_kn"], height_m=4, period_s=10, depth_m=75, current_m_s=bad)


@pytest.mark.parametrize("bad", [None, "4", np.bool_(True), np.timedelta64(4), np.timedelta64(4, "ns")])
def test_lookup_refuses_non_numbers(member_table, bad):
    with pytest.raises(ValueError):
        ml.lookup_load(member_table, height_m=bad, period_s=10, depth_m=75)


def test_lookup_refuses_an_unknown_output(member_table):
    with pytest.raises(KeyError):
        ml.lookup_load(member_table, ["nope"], height_m=4, period_s=10, depth_m=75)


@pytest.mark.parametrize("override", [
    {"diameter_m": [True]}, {"diameter_m": ["1"]}, {"diameter_m": [np.timedelta64(1)]},
    {"diameter_m": [np.complex128(1 + 2j)]}, {"rho": [998.0]},
])
def test_grid_refuses_coercion_and_unused_axes(override):
    grid = {a: [v[0]] for a, v in SMALL["instant"].items()}
    with pytest.raises(ValueError):
        ml.build_table("instant", {**grid, **override}, refine=False)


@pytest.mark.parametrize("option", [{"max_cells": math.nan}, {"max_cells": True}, {"refine": "False"}])
def test_invalid_build_controls(option):
    grid = {a: [v[0]] for a, v in SMALL["instant"].items()}
    with pytest.raises(ValueError):
        ml.build_table("instant", grid, **option)


@pytest.mark.parametrize("stretching", [None, False, "", "other"])
def test_wave_state_checks_stretching_before_theory_selection(stretching):
    with pytest.raises(ValueError, match="stretching"):
        ml.wave_state(20, 8, 10, stretching=stretching)


def test_unstretched_wave_still_breaks_at_depth_limit():
    state = ml.wave_state(0.78 * 10, 20, 10, stretching="none")
    assert state["h_over_hb"] == pytest.approx(1)
    assert state["region"] == "breaking" and state["wave"] is None


def test_pile_zero_coefficients():
    # Both terms in the Morison equation vanish at Cd = Cm = 0.
    row = ml.pile_cell(2, 8, 30, 1, cd=0, cm=0)
    assert not row["pile_refused"]
    assert row["shear_kn"] == row["moment_knm"] == 0
    assert math.isnan(row["log10_shear"])


@pytest.mark.parametrize("call", [
    lambda: ml.instant_cell(1, 1, 1e308, 1, 2, 1),
    lambda: ml.coeff_cell(1, 1e308, 2, case="airy_none"),
    lambda: ml.pile_cell(2, 8, 30, 1, cm=1e308),
    lambda: ml.wave_state(1e308, 12, 80),
    lambda: ml.instant_cell(10**400, 1, 1, 1, 2, 1),
])
def test_overflow_cannot_produce_an_unflagged_result(call):
    with np.errstate(over="ignore", invalid="ignore"), pytest.raises(ValueError):
        call()


@pytest.mark.parametrize("power,tol", [(math.nan, 0), (1, math.nan), (1, -1), (True, 0)])
def test_scaling_refuses_invalid_comparison(power, tol):
    with pytest.raises(ValueError):
        ml.Scaling("drag_n_per_m", "diameter_m", power, rel_tol=tol)


def test_accuracy_does_not_mislabel_uniformly_breaking_points():
    from scripts.lookup.build_morison_table import accuracy

    t = ml.build_table("member_u0", {"height_m": [20], "period_s": [8], "depth_m": [10]}, refine=False)
    for result in accuracy(t, "member_u0", 1, seed=1).values():
        assert result["trusted"] == 0
        assert result["untrusted"] == 1
        assert "untrusted_flag_boundary" not in result


@pytest.mark.parametrize("name", ["instant", "pile"])
def test_phase_metadata_matches_calculation(name):
    grid = {a: [v[0]] for a, v in SMALL[name].items()}
    meta = ml.build_table(name, grid, refine=False).meta
    if name == "instant":
        assert "n_phase" not in meta
    else:
        assert meta["n_phase"] == 144
        assert meta["member_n_phase"] == ml.N_PHASE == 360


@pytest.mark.parametrize("bad", [math.nan, True, -1.0])
def test_hand_dispersion_refuses_bad_inputs(bad):
    from scripts.lookup.build_morison_table import k_hand

    with pytest.raises(ValueError):
        k_hand(bad, 30)
    with pytest.raises(ValueError):
        k_hand(8, bad)


def test_negative_sample_count_cannot_publish_statistics(instant_table):
    from scripts.lookup.build_morison_table import accuracy

    with pytest.raises(ValueError):
        accuracy(instant_table, "instant", -1, seed=0)


def test_invalid_comparisons_cannot_pass(instant_table):
    assert not ml._rel_equal(math.inf, 1.0, 0.005)
    with pytest.raises(ValueError):
        ml._at_least("cd", "cm", math.nan).evaluate(instant_table)


def test_grid_requires_a_mapping():
    with pytest.raises(ValueError):
        ml._grid("instant", False)


def test_unknown_table_cannot_select_a_calculation(instant_table):
    from scripts.lookup.build_morison_table import _direct

    with pytest.raises(ValueError):
        _direct("typo", instant_table.inputs_of(instant_table[0]))
    with pytest.raises(ValueError):
        ml.invariants("member_typo")


@pytest.mark.skipif(np.finfo(np.longdouble).tiny == np.finfo(float).tiny, reason="no wider exponent range")
def test_nonzero_input_cannot_round_to_zero(instant_table):
    tiny = -np.finfo(np.longdouble).tiny
    with pytest.raises(ValueError, match="cd"):
        ml.instant_cell(1, 1, 1, tiny, 1, 1)
    with pytest.raises(ValueError, match="cd"):
        ml.lookup_load(instant_table, diameter_m=1, velocity_m_s=2, acceleration_m_s2=0.5,
                       cd=tiny, cm=1, cl=0)


def test_elevation_checks_limit_before_float_conversion():
    below = np.nextafter(np.longdouble(-1), np.longdouble(-2))
    with pytest.raises(ValueError, match="z_over_d"):
        ml.elevation_cell(below, 2, 18, 200)


def test_lookup_checks_grid_limits_before_float_conversion(member_table):
    above = np.nextafter(np.longdouble(6), np.longdouble(7))
    result = ml.lookup_load(member_table, height_m=above, period_s=8, depth_m=50)
    assert not result.trusted and result.outside_grid == ["height_m"]


def test_lookup_checks_fixed_current_before_float_conversion():
    t = ml.build_table("member_u1", dict(height_m=[1], period_s=[16], depth_m=[50]), refine=False)
    above = np.nextafter(np.longdouble(1), np.longdouble(2))
    with pytest.raises(ValueError, match="current_m_s"):
        ml.lookup_load(t, height_m=1, period_s=16, depth_m=50, current_m_s=above)


def test_lookup_requires_scalar_case_name():
    t = ml.build_table("coeff_airy_none", dict(diameter_m=[1], cd=[0], cm=[1]), refine=False)
    with pytest.raises(ValueError, match="case"):
        ml.lookup_load(t, diameter_m=1, cd=0, cm=1, case=np.array(["airy_none"]))


def test_uniform_order_warning_is_not_trusted():
    # Both nodes exceed the order-18 tail limit. There is no flag boundary.
    t = ml.build_table("member_u1p5", {"height_m": [9, 10], "period_s": [13], "depth_m": [15]}, refine=False)
    for height in (10, 9.5):
        result = ml.lookup_load(t, ["drag_shear_kn"], height_m=height, period_s=13, depth_m=15)
        assert result.flags["order_warning"] and not result.flag_boundary
        assert math.isfinite(result.values["drag_shear_kn"])
        assert not result.trusted


@pytest.mark.parametrize("bad", [{0: 2}, b"2", bytearray(b"2"), memoryview(b"2"), None, True, 0, np.array(2)])
def test_velocity_axis_container(bad):
    grid = dict(diameter_m=[1], acceleration_m_s2=[0], cd=[1], cm=[0], cl=[0])
    with pytest.raises(ValueError, match="velocity_m_s"):
        ml.build_table("instant", dict(grid, velocity_m_s=bad), refine=False)
    row = ml.build_table("instant", dict(grid, velocity_m_s=[2]), refine=False)[0]
    assert row["drag_n_per_m"] == 0.5 * RHO * 2**2


@pytest.mark.parametrize("case", [None, True, "", "unknown", []])
def test_unknown_coefficient_case(case):
    with pytest.raises(ValueError, match="case"):
        ml.coeff_cell(1, 1, 1, case=case)


def test_deep_water_slab():
    # Uniform current. For kd >> 1, omega = sigma + U sigma^2/g.
    state = ml.wave_state(0.008, 1, 2000, 1)
    assert state["v_i"] == pytest.approx(1)
    assert state["t_app"] == pytest.approx((1 + math.sqrt(1 + 8 * math.pi / G)) / 2)


def test_short_wave_depth_integration():
    # Airy at kd > 300. Integral of exp(2kz) is 1/(2k) to machine precision.
    # At the crest Wheeler stretching multiplies the integral by (d+a)/d.
    a, d = 0.015, 2000
    shear = RHO * G * a**2 / 4 * (1 + a / d) / 1000
    member = ml.member_cell(2 * a, 2, d)
    pile = ml.pile_cell(2 * a, 2, d, 0.5, cd=1, cm=0)
    assert member["drag_shear_kn"] == pytest.approx(shear, rel=1e-8)
    assert pile["member_shear_kn"] == pytest.approx(0.5 * shear, rel=1e-8)


@pytest.mark.parametrize("diameter, velocity, accel", [(1, 0.3, -0.08), (0.8, 0.1, -0.00925)])
def test_instant_lookup_preserves_force_direction(diameter, velocity, accel):
    grid = dict(diameter_m=[0.6, 1], velocity_m_s=[0.1, 0.5], acceleration_m_s2=[-0.1, 0],
                cd=[1.2], cm=[1], cl=[0.9])
    table = ml.build_table("instant", grid, refine=False)
    point = dict(diameter_m=diameter, velocity_m_s=velocity, acceleration_m_s2=accel,
                 cd=1.2, cm=1, cl=0.9)
    result = ml.lookup_load(table, ["total_n_per_m"], **point)
    drag = 0.5 * RHO * 1.2 * diameter * velocity * abs(velocity)
    inertia = RHO * math.pi / 4 * diameter**2 * accel
    assert result.trusted
    assert result.values == pytest.approx({"total_n_per_m": drag + inertia})


def test_very_short_wave_uses_depth_panels():
    # kd = 67,631 at T = 0.5 s, d = 4200 m. Deep-water Airy crest drag with
    # Wheeler stretching is rho g D a^2 / 4 (1 + a/d) = 0.003141196318 N.
    a, d, D = 0.005, 4200, 0.05
    shear = RHO * G * D * a**2 / 4 * (1 + a / d)
    assert shear == pytest.approx(0.003141196318, rel=1e-9)
    pile = ml.pile_cell(2 * a, 0.5, d, D, cd=1, cm=0)
    assert pile["member_shear_kn"] * 1000 == pytest.approx(shear, rel=1e-8)
    assert pile["drag_shear_kn"] * 1000 == pytest.approx(shear, rel=1e-8)
    # The published table fixes Cd = 1, Cm = 2; its drag-only column is the same case.
    grid = dict(height_m=[2 * a], period_s=[0.5], depth_m=[d], diameter_m=[D])
    row = ml.build_table("pile", grid, refine=False)[0]
    assert row["drag_shear_kn"] * 1000 == pytest.approx(shear, rel=1e-8)
