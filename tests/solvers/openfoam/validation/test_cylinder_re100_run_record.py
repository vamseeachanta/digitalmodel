"""VS-01 run record (#1166): the committed three-grid OpenFOAM v2606 results meet the gate.

No OpenFOAM is needed. The tests read the reduced results committed under
``docs/domains/cfd/runs/vs-01-cylinder-re100/results`` and recompute the fine-grid
statistics independently from the committed force history.
"""

from __future__ import annotations

import csv
import importlib.util
import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.solvers.openfoam.validation import (
    CYLINDER_RE100_CD,
    CYLINDER_RE100_STROUHAL,
    CYLINDER_TOLERANCE,
)

ROOT = Path(__file__).resolve().parents[4]
RUN = ROOT / "docs/domains/cfd/runs/vs-01-cylinder-re100"
RESULTS = json.loads((RUN / "results/results.json").read_text(encoding="utf-8"))


def _load(name):
    spec = importlib.util.spec_from_file_location(f"vs01_{name}", RUN / f"{name}.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _ref(ref_id, key):
    return next(r for r in RESULTS["references"] if r["id"] == ref_id)["values"][key]


def test_three_grids_and_domain_run_settled():
    for name in ("coarse", "medium", "fine", "medium_wide"):
        run = RESULTS["runs"][name]
        assert run["settled"], name
        assert run["Cl_rms"] > 0.1, name                    # sustained shedding, no decay
        assert run["period_spread"] < 0.005, name            # periodic lift


def test_fine_grid_meets_issue_gate():
    fine = RESULTS["runs"]["fine"]
    # Issue 1166 gate: mean Cd and St within 5 % of the references.
    assert fine["Cd_mean"] == pytest.approx(CYLINDER_RE100_CD, rel=CYLINDER_TOLERANCE)
    assert fine["Cd_mean"] == pytest.approx(_ref("qu2013_D9", "Cd_mean"), rel=0.05)
    assert fine["St"] == pytest.approx(CYLINDER_RE100_STROUHAL, rel=CYLINDER_TOLERANCE)
    assert fine["St"] == pytest.approx(_ref("williamson1988", "St"), rel=0.05)
    assert fine["Cl_rms"] == pytest.approx(_ref("qu2013_D9", "Cl_rms"), rel=0.10)
    assert RESULTS["gate_pass"] is True


def test_spectrum_agrees_with_zero_crossings():
    for run in RESULTS["runs"].values():
        assert run["St_spectrum"] == pytest.approx(run["St"], rel=0.01)


def test_grid_uncertainty_is_small_for_the_gated_quantities():
    for key in ("Cd_mean", "St"):
        u = RESULTS["grid_uncertainty"][key]
        assert u["U_fine_pct"] is not None and u["U_fine_pct"] < 2.0, key


def test_fine_statistics_recomputed_from_committed_history():
    with open(RUN / "results/history_fine.csv", encoding="utf-8") as f:
        rows = np.array([[float(x) for x in r] for r in list(csv.reader(f))[1:]])
    t, cd, cl = rows.T
    t0, t1 = RESULTS["runs"]["fine"]["window"]
    m = (t >= t0) & (t <= t1)
    assert cd[m].mean() == pytest.approx(RESULTS["runs"]["fine"]["Cd_mean"], rel=1e-3)
    assert np.sqrt(np.mean((cl[m] - cl[m].mean()) ** 2)) == pytest.approx(RESULTS["runs"]["fine"]["Cl_rms"], rel=5e-3)
    up = np.nonzero((cl[m][:-1] < 0) & (cl[m][1:] >= 0))[0]
    tm = t[m]
    crossings = tm[up] - cl[m][up] * (tm[up + 1] - tm[up]) / (cl[m][up + 1] - cl[m][up])
    assert (len(crossings) - 1) / (crossings[-1] - crossings[0]) == pytest.approx(RESULTS["runs"]["fine"]["St"], rel=2e-3)


def test_reference_values_reproduce_their_formulas():
    re_ = 100.0
    assert _ref("williamson1988", "St") == pytest.approx(-3.3265 / re_ + 0.1816 + 1.6e-4 * re_, abs=5e-5)
    e = (re_ - 47.4) / 47.4
    assert _ref("norberg2001", "Cl_rms") == pytest.approx(math.sqrt(e / 30 + e * e / 90), abs=5e-5)


def test_generator_mesh_counts_and_start_field():
    mc = _load("make_case")
    for grid, scale in mc.GRIDS.items():
        n = mc.counts(grid)
        assert n["q"] == round(32 * scale)
    # The grading solver returns the last/first ratio of a geometric series.
    g = mc.geometric_ratio(18.0, 24, 0.125)
    q = g ** (1 / 23)
    assert 0.125 * (q**24 - 1) / (q - 1) == pytest.approx(18.0, rel=1e-6)
    # Potential flow has no normal velocity on the cylinder and the free stream far away.
    th = np.linspace(0, 2 * np.pi, 9)
    wall = np.column_stack([0.5 * np.cos(th), 0.5 * np.sin(th), 0 * th])
    u = mc.initial_velocity(wall, vortex=(2.0, 0.3, 0.0, 0.5))
    assert np.allclose(np.sum(u[:, :2] * wall[:, :2], axis=1), 0, atol=1e-12)
    far = mc.initial_velocity(np.array([[-1e4, 3.0, 0.0]]))
    assert far[0, 0] == pytest.approx(1.0, abs=1e-6)


def test_reduce_zero_touch_from_below_is_not_a_crossing():
    # reduce.py keeps the same crossing rule as cylinder_stats (#6888 review).
    reduce = _load("reduce")
    t = np.arange(7.0)
    assert reduce.up_crossings(t, np.array([1.0, -1, 0, -1, 0, 1, -1])).tolist() == [4.0]
    assert reduce.up_crossings(t, np.array([1.0, -1, -1, -1, -1, -1, 0])).tolist() == [6.0]
