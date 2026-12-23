"""Berthing energy lookup tables (P14 module 11): invariants, hand cells, Deckhand tool."""

from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics import fender_design as fd
from digitalmodel.lookup import check
from digitalmodel.lookup import berthing as bl

DATA = Path(__file__).parent / "data" / "berthing_deckhand_cells.json"
SUMMARY = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "berthing" / "summary.json"

SMALL = {
    "energy": {"displacement_t": [1_000.0, 50_000.0, 1_000_000.0], "velocity_m_s": [0.02, 0.15, 0.9],
               "ce": [0.3, 0.7, 1.0], "cm": [1.1, 1.8], "cs": [0.9, 1.0], "cc": [0.8, 1.0]},
    "pianc2002": {"cb": [0.40, 0.80, 0.95], "x_over_lbp": [0.0, 0.25, 0.45, 0.5],
                  "berthing_angle_deg": [0.0, 5.0, 20.0], "kc_over_d": [0.02, 0.1, 0.3, 0.5, 1.5]},
}


def _small(name):
    return bl.build_table(name, SMALL.get(name), refine=False)


@pytest.mark.parametrize("name", bl.TABLES)
def test_no_invariant_breaks(name):
    table = _small(name)
    rep = check(table, bl.invariants(name))
    assert rep.ok, rep.violations[:3]
    assert all(n > 0 for n in rep.checked.values()), rep.checked


def test_scaling_invariant_catches_a_planted_break():
    table = _small("energy")
    table[5]["energy_knm"] *= 1.001
    rep = check(table, [bl.Scaling("energy_knm", "velocity_m_s", 2.0)])
    assert not rep.ok


def test_ce_peak_invariant_catches_a_planted_break():
    table = _small("pianc2002")
    row = next(r for r in table if r["x_over_lbp"] == 0.25 and r["berthing_angle_deg"] == 0.0)
    row["ce"] = 1e-3  # below Ce at the bow on the same line
    rep = check(table, [bl.CeTowardsPeak()])
    assert not rep.ok


def test_ce_peaks_forward_of_midships_at_20_deg():
    """At 20 deg Ce is higher at x/LBP 0.45 than at 0.5 (peak at 0.472): physics, not a break."""
    a = bl.pianc_cell(10_000, 0.1, 0.8, 0.45, 20.0, 0.3)["ce"]
    b = bl.pianc_cell(10_000, 0.1, 0.8, 0.50, 20.0, 0.3)["ce"]
    assert a > b


@pytest.mark.parametrize("point, output, hand", [
    (dict(displacement_t=50_000, velocity_m_s=0.15, ce=0.5, cm=1.65, cs=0.9, cc=1.0), "energy_knm", 417.65625),
    (dict(displacement_t=200_000, velocity_m_s=0.10, ce=0.7, cm=1.8, cs=1.0, cc=0.9), "energy_knm", 1134.0),
])
def test_hand_cells_energy(point, output, hand):
    assert bl.energy_cell(**point)[output] == pytest.approx(hand, rel=1e-12)


def test_hand_cell_pianc2002():
    row = bl.pianc_cell(100_000, 0.10, 0.80, 0.25, 0.0, 0.30)
    assert row["ce"] == pytest.approx(0.543999, rel=2e-6)
    assert row["cm"] == pytest.approx(1.65, rel=1e-12)
    assert row["cs"] == 1.0 and row["cc"] == 1.0
    assert row["energy_knm"] == pytest.approx(448.799, rel=2e-6)
    assert row["design_energy_knm"] == pytest.approx(785.398, rel=2e-6)
    assert row["lbp_m"] == pytest.approx(234.414, rel=1e-5)


def test_hand_cell_manual_worked_example_ce():
    """ShibataFenderTeam (2026) p. 19: Ce = 0.761, with K printed as 61.7 m."""
    ship = fd.Ship(displacement_t=125_000, lbp_m=236.0, beam_m=43.0, draft_m=15.1)
    berth = fd.Berth(water_depth_m=20.0, contact_x_from_bow_m=236.0 / 3, berthing_angle_deg=5.0)
    geo = fd.eccentricity(ship, berth)
    assert geo["r_m"] == pytest.approx(44.8, abs=0.05)
    assert geo["phi_deg"] == pytest.approx(56.3, abs=0.05)
    assert fd.eccentricity_factor(61.7, geo["r_m"], geo["phi_deg"]) == pytest.approx(0.761, abs=5e-4)
    assert geo["ce"] == pytest.approx(0.7604, abs=5e-5)  # unrounded K = 61.65 m


def test_hand_cells_velocity_and_factors():
    assert bl.velocity_cell(75_000)["v_a"] == pytest.approx(0.0439459, rel=2e-6)
    assert bl.velocity_cell(10_000)["v_b"] == 0.192
    assert bl.cc_cell(0.30, 2.5)["cc_closed_sft-2026_ueda"] == 0.8
    assert bl.cc_cell(0.10, 2.5)["cc_closed_pianc2002_ueda"] == 0.9
    assert bl.cc_cell(0.30, 2.5)["cc_closed_pianc2002_ueda"] == 1.0
    assert bl.cs_cell(0.15)["cs_tfadm-2024"] == 0.9
    assert bl.cs_cell(0.15 * (1 + 1e-9))["cs_tfadm-2024"] == 1.0


@pytest.mark.parametrize("size, printed", [
    (1_000, (0.179, 0.343, 0.517, 0.669, 0.865)),
    (10_000, (0.094, 0.192, 0.287, 0.377, 0.448)),
    (100_000, (None, 0.083, 0.126, 0.171, 0.201)),
    (500_000, (None, None, None, 0.090, 0.115)),
])
def test_brolsma_printed_rows(size, printed):
    row = bl.velocity_cell(size)
    for c, v in zip(bl.CONDITIONS, printed):
        if v is not None:
            assert row[f"v_{c}"] == pytest.approx(v, abs=1e-12)


def test_deckhand_tool_matches_the_table():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    assert len(doc["cells"]) == 24
    for c in doc["cells"]:
        row = bl.energy_cell(**c["inputs"], rated_energy_knm=doc["rated_energy_kj"])
        assert c["inputs"]["cc"] == 1.0
        assert c["berthing_energy_kj"] == pytest.approx(row["energy_knm"], rel=1e-15, abs=0)
        assert c["berthing_energy_kj"] == pytest.approx(row["energy_tug_kj"], rel=1e-15, abs=0)
        assert c["adequate"] == row["passes"] == row["passes_tool"]


def test_every_accepted_probe_has_a_known_cause():
    for p in bl.range_probes():
        if not p["refused"]:
            assert (p["function"], p["input"]) in bl.KNOWN_CAUSES, p


def test_numpy_inputs_equal_floats():
    a = bl.energy_cell(np.int64(50_000), np.float64(0.15), np.float64(0.5), 1.65, np.int32(1), 1)
    b = bl.energy_cell(50_000.0, 0.15, 0.5, 1.65, 1.0, 1.0)
    assert a == b
    assert bl.pianc_cell(np.int64(100_000), 0.1, 0.8, np.float32(0.25), np.int64(0), 0.3) == \
        bl.pianc_cell(100_000.0, 0.1, 0.8, 0.25, 0.0, 0.3)


@pytest.fixture(scope="module")
def energy_table():
    return _small("energy")


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf, 0.0, -1.0, True, np.float64("nan")])
def test_lookup_refuses_bad_inputs(energy_table, bad):
    point = {"displacement_t": 50_000.0, "velocity_m_s": 0.15, "ce": 0.5, "cm": 1.5, "cs": 1.0, "cc": 1.0}
    point["velocity_m_s"] = bad
    with pytest.raises(ValueError):
        bl.lookup_energy(energy_table, **point)


def test_lookup_accepts_numpy_and_zero_angle():
    t = _small("energy")
    res = bl.lookup_energy(t, displacement_t=np.int64(50_000), velocity_m_s=np.float32(0.15),
                           ce=0.7, cm=1.8, cs=1, cc=1)
    assert not res.outside_grid and math.isfinite(res.values["energy_knm"])
    p = _small("pianc2002")
    res = bl.lookup_energy(p, ["ce"], displacement_t=10_000, velocity_m_s=0.1, cb=0.8,
                           x_over_lbp=0.5, berthing_angle_deg=0, kc_over_d=0.3)
    assert res.values["ce"] == pytest.approx(1.0, rel=1e-12)


def test_ship_dimensions_round_trip():
    d = bl.ship_dimensions(100_000, 0.8)
    assert fd.block_coefficient(100_000, d["lbp_m"], d["beam_m"], d["draft_m"]) == pytest.approx(0.8, rel=1e-12)
    assert d["lbp_m"] / d["beam_m"] == pytest.approx(bl.LBP_OVER_BEAM)


def test_published_summary():
    s = json.loads(SUMMARY.read_text(encoding="utf-8"))
    assert s["total_cells"] == sum(t["cells"] for t in s["tables"].values())
    assert all(t["breaks_total"] == 0 for t in s["tables"].values())
    assert s["deckhand"]["verdicts_equal"] == s["deckhand"]["cells"] == 24
    for p in s["range_probes"]:
        assert p["refused"] or p["known_cause_issue"] is not None
