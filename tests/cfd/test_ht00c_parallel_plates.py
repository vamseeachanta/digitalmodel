"""HT-00c parallel plates and plate-fin heat sink: correlations, post-processing, stored record.

No solver runs here. The fixtures are the final output of two real OpenFOAM v2606 runs:
the coarse plate channel at Ra* = 50 (fields C, V, T and the outlet function objects) and
the coarse heat-sink unit cell at s = 7.5 mm (function-object histories, last 500 iterations).
"""
from __future__ import annotations

import importlib
import json
import math
import sys
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts/cfd/heat_transfer"))
m = importlib.import_module("ht00c_parallel_plates")
FIX = Path(__file__).parent / "fixtures"


def test_correlation_limits():
    # fully developed limit Ra*/24, isolated plate limit 0.59 Ra*^(1/4) (BCR: 1/sqrt(2.873))
    assert m.elenbaas(0.01) == pytest.approx(0.01 / 24, rel=1e-6)
    assert m.bar_cohen_rohsenow(1e-3) == pytest.approx(1e-3 / 24, rel=1e-3)
    assert m.bar_cohen_rohsenow(1e8) == pytest.approx(1e2 / math.sqrt(2.873), rel=1e-3)
    assert m.elenbaas(1e8) == pytest.approx(1e8**0.25 / 24 * 35**0.75, rel=1e-3)


def test_bar_cohen_rohsenow_optimum_is_2_714():
    opt = m.optimum(m.bar_cohen_rohsenow)
    assert opt["b_p14"] == pytest.approx(2.714, abs=0.003)
    assert opt["nu"] == pytest.approx(1.31, abs=0.005)
    # thick fins push the optimum to wider gaps
    assert m.optimum(m.bar_cohen_rohsenow, 0.5)["b_p14"] > opt["b_p14"]


def test_wall_gradient_is_exact_for_a_parabola():
    t = lambda d: 2.0 - 3.0 * d + 5.0 * d**2  # noqa: E731
    d1, d2 = np.array([0.01, 0.2]), np.array([0.035, 0.5])
    assert np.allclose(m.wall_gradient(t(0.0), d1, t(d1), d2, t(d2)), -3.0)


def test_entry_block_matches_first_plate_cell():
    ratio = m.entry_grading(0.1, 60, 4.0, 0.03, 15)
    last = m.geometric_first(0.03, 15, ratio) * ratio
    assert last == pytest.approx(m.geometric_first(0.1, 60, 4.0), rel=1e-9)


def test_parabola_peak():
    x = [0.0, 1.0, 2.0, 3.0]
    assert m.parabola_peak(x, [-(v - 1.3) ** 2 for v in x])[0] == pytest.approx(1.3)
    assert m.parabola_peak(x, [0.0, 1.0, 2.0, 3.0]) is None


def test_plate_reduction_on_the_stored_run():
    out = m.reduce_plate_case(FIX / "ht00c_plates_ra50_coarse")
    assert out["cells"] == 900 and out["ra_star"] == 50
    assert out["Nu_b"] == pytest.approx(1.1842, abs=2e-4)             # results.md, coarse
    assert abs(out["heat_balance_pct"]) < 1.0                         # plate heat = heat carried out
    assert out["Nu_b"] == pytest.approx(m.elenbaas(50), rel=0.1)


def test_sink_reduction_on_the_stored_run():
    out = m.reduce_sink_case(FIX / "ht00c_sink_s7.5_coarse")
    assert out["fin_area_m2"] == pytest.approx(0.05 * 0.02 + 0.0005 * 0.05 + 0.0005 * 0.02, rel=1e-6)
    assert out["Nu_b_fin"] == pytest.approx(1.1784, abs=2e-4)          # results.md, coarse
    assert 0.99 < out["fin_efficiency"] < 1.0
    assert abs(out["heat_balance_pct"]) < 1.0 and out["drift_pct"] < 0.01
    assert out["Ra_star_fin"] == pytest.approx(54.7, abs=0.1)


def test_stored_record_matches_its_claims():
    res = json.loads((ROOT / "docs/domains/cfd/runs/ht-00c-parallel-plates/results.json").read_text())
    rows = res["plates"]["comparison"]["rows"]
    assert len(rows) == 14
    assert all(abs(r["diff_elenbaas_pct"]) < 13 and abs(r["diff_bcr_pct"]) < 10 for r in rows.values())
    assert all(r["u_num_pct"] < 1 for r in rows.values())
    opt = res["plates"]["comparison"]["optimum"]["cfd"]
    assert opt["b_p14"] == pytest.approx(2.93, abs=0.01)
    sink = res["sink"]["comparison"]
    assert sink["optimum"]["cfd_fins"]["spacing_mm"] == pytest.approx(7.62, abs=0.02)
    assert sink["grid_study"]["gci"]["Nu_b_fin"]["uncertainty_pct"] < 1
    assert all(r["manifest"]["solver_wall_s"] < 900 for g in res["plates"]["runs"].values() for r in g.values())
    assert all(r["manifest"]["solver_wall_s"] < 900 for g in res["sink"]["runs"].values() for r in g.values())
