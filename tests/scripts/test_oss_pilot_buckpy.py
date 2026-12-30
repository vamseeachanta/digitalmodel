"""BuckPy remains optional. Only the external interpreter loads it."""

import json
import os
import subprocess
import sys
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pytest

WORKER = Path(__file__).resolve().parents[2] / "scripts/oss_pilots/buckpy_gpl_worker.py"


def test_external_probe():
    python = os.environ.get("DIGITALMODEL_BUCKPY_PYTHON")
    if not python:
        pytest.skip("set DIGITALMODEL_BUCKPY_PYTHON to the pinned Python 3.11 environment")
    process = subprocess.run([python, str(WORKER)], input='{"op":"probe"}',
                             capture_output=True, text=True, check=True)
    assert json.loads(process.stdout)["result"]["buckpy"] == "0.1.4"


def test_invalid_request_returns_json():
    process = subprocess.run([sys.executable, str(WORKER)], input='{"op":"run","args":{}}',
                             capture_output=True, text=True, check=True)
    reply = json.loads(process.stdout)
    assert not reply["ok"] and "workbook" in reply["error"]


def test_seeded_workbook(monkeypatch):
    from scripts.oss_pilots import buckpy_gpl_worker as worker

    # The first and last draws buckle. Multiple buckles still count as one event.
    rows = np.array([[10, 20, 30], [40, 50, 60], [70, 80, 90]])
    empty = rows[:0]
    draws = iter([rows, rows, empty, empty, rows])
    solver = SimpleNamespace(
        KP_PP=0, CBF_OP_PP=1, VAS_PP=2,
        sample_randomness_case=lambda *args: np.empty(0),
        preprocess_case=lambda *args, **kwargs: None,
        solve_case=lambda *args: (next(draws), None, None),
    )
    scenario = [None, np.ones(1), np.ones(1), np.ones(1), None, np.int32(4), 0, None]
    seeds = []
    monkeypatch.setattr(worker, "load_solver", lambda: (lambda *args: scenario, solver, seeds.append))
    result = worker.run("case.xlsx", np.int32(0))
    assert (result["seed"], result["n_sim"]) == (0, 4)
    assert (result["probability"], result["standard_error"]) == (0.5, 0.25)
    assert result["deterministic"] == rows.tolist()
    assert seeds == [0]
    scenario[5] = 1
    for draw, expected in [(empty, 0), (rows, 1)]:
        scenario[6] = expected
        draws = iter([empty, draw])
        result = worker.run("case.xlsx", 2**32 - 1)
        assert (result["probability"], result["standard_error"]) == (expected, 0)
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1),
                np.datetime64("today"), 1j, "1", 0.5, -1, 2**32):
        with pytest.raises((TypeError, ValueError)):
            worker.run("case.xlsx", bad)
        with pytest.raises(ValueError):
            worker.run(bad, 0)
        scenario[5] = 0 if isinstance(bad, int) and bad == 2**32 else bad
        with pytest.raises((TypeError, ValueError)):
            worker.run("case.xlsx", 0)
    scenario[5] = 1
    missing = rows.astype(float)
    missing[:, 1] = np.nan
    for broken in (missing, rows[:, :2]):
        draws = iter([empty, broken])
        with pytest.raises(ValueError):
            worker.run("case.xlsx", 1)
