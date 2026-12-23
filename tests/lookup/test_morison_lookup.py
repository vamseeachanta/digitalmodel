"""Morison load lookup tables (P14 module 19): invariants, hand cells, Deckhand tool."""

from __future__ import annotations

import json
import math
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


def test_pile_shear_break_is_the_moment_phase():
    """morison_pile_load reports the shear at the moment peak, below the inertia-only peak here."""
    row = ml.pile_cell(2.0, 8.0, 30.0, 1.0)
    assert row["shear_kn"] < row["inertia_shear_kn"]
    assert row["shear_kn"] < row["member_shear_kn"]
    assert "shear_kn >= inertia_shear_kn" in ml.KNOWN_BREAKS


def test_stream_function_singular_cell_is_a_known_cause():
    row = ml.member_cell(15.0, 12.0, 20.0, current_m_s=1.0)
    assert row["no_convergence"]
    if row["solver_error"] not in ("", "RuntimeError"):
        assert "a stream function that fails raises RuntimeError (documented)" in ml.KNOWN_BREAKS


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


@pytest.fixture(scope="module")
def instant_table():
    return _small("instant")


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf, 0.0, -1.0, True, np.float64("nan"), np.bool_(True)])
def test_lookup_refuses_bad_inputs(instant_table, bad):
    point = {"diameter_m": 0.5, "velocity_m_s": 1.0, "acceleration_m_s2": 0.5, "cd": 1.0, "cm": 2.0, "cl": 0.9}
    point["diameter_m"] = bad
    with pytest.raises(ValueError):
        ml.lookup_load(instant_table, **point)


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
