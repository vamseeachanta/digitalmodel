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


def test_m01_workbook(tmp_path):
    from openpyxl import load_workbook

    from scripts.reusable.buckpy_pilot import m01_workbook

    path = tmp_path / "m01.xlsx"
    m01_workbook(np.int32(3)).save(path)
    book = load_workbook(path, data_only=True)
    tables = {}
    for sheet in book:
        header, *rows = sheet.values
        assert len(set(header)) == len(header)
        tables[sheet.title] = [dict(zip(header, row, strict=True)) for row in rows]
        assert all(row["Pipeline"] == "A" for row in tables[sheet.title])
    scenario, = tables["Scenario"]
    assert (scenario["Scenario"], scenario["Simulations"], scenario["Friction Sampling"]) == (1, 3, 0)
    pipe, = tables["Pipe"]
    # Public M01 lateral buckling pipe, including coating and displaced seawater.
    assert pipe["OD"] == 0.2731
    assert pipe["WT"] == pytest.approx((0.2731 - 0.24292) / 2)
    assert (pipe["E"], pipe["Poisson"]) == (212e9, 0.293)
    assert pipe["Alpha"] == pytest.approx(1.06e-5)
    for stage in ("Empty", "Installation", "Hydrotest", "Operation"):
        assert pipe[f"sw {stage}"] == pytest.approx(296.85843871329)
    start, leg, end = tables["Route"]
    assert (start["Route Type"], leg["Route Type"], end["Route Type"]) == ("Fixed", "Straight", "Fixed")
    assert start["KP To"] == leg["KP From"] == 0
    assert end["KP From"] == leg["KP To"] == 1000
    assert (leg["HOOS Mean"], leg["HOOS STD"], leg["HOOS Reference Length"]) == (1, 0.1, 100)
    soil, = tables["Soils"]
    assert leg["Pipe Set"] == pipe["Pipe Set"]
    assert leg["Friction Set"] == soil["Friction Set"]
    for group in ("Axial", "Lateral Hydrotest", "Lateral Operation"):
        assert [soil[f"{group} {k}"] for k in ("LE", "BE", "HE")] == [0.4, 0.5, 0.6]
    assert [r["KP"] for r in tables["Operating"]] == [0, 1000]
    for row in tables["Operating"]:
        assert row["Loadcase Set"] == scenario["Loadcase Set"]
        assert (row["Temperature Operation"], row["Pressure Operation"], row["RLT"]) == (12, 1e6, 0)
    post, = tables["Post-Processing"]
    assert post["Layout Set"] == leg["Layout Set"] == scenario["Layout Set"]
    assert (post["KP From"], post["KP To"]) == (0, 1000)

    if python := os.environ.get("DIGITALMODEL_BUCKPY_PYTHON"):
        request = {"op": "run", "args": {"workbook": str(path), "seed": 42}}
        process = subprocess.run([python, str(WORKER)], input=json.dumps(request),
                                 capture_output=True, text=True, check=True)
        reply = json.loads(process.stdout)
        assert reply["ok"], reply
        result = reply["result"]
        assert (result["seed"], result["n_sim"]) == (42, 3)
        p = result["probability"]
        assert p in (0, 1 / 3, 2 / 3, 1)
        assert result["standard_error"] == pytest.approx((p * (1 - p) / 3) ** 0.5)


def test_m01_simulation_count():
    from scripts.reusable.buckpy_pilot import m01_workbook

    for bad in (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1),
                np.datetime64("today"), 1j, "3", 1.5, -1, 0, 10**15):
        with pytest.raises((TypeError, ValueError), match="n_sim"):
            m01_workbook(bad)
    for count in (1, 10**15 - 1):
        assert m01_workbook(count)["Scenario"]["E2"].value == count


def test_m01_single_buckle_matches_repository(tmp_path):
    from openpyxl import load_workbook

    from scripts.reusable.buckpy_pilot import m01_single_buckle_reference, m01_single_buckle_workbook

    # Hand values: S_inf = 2.29 (EI)^0.25 (EA)^0.25 (0.5 W)^0.5, BuckPy uses 2.26 instead.
    # S_fr = EA alpha 15 K + 1 MPa A_i (1 - 2 nu); VAS = 2 (S_fr - 400 kN) / (0.5 W).
    ref = m01_single_buckle_reference()
    assert ref["hobbs_capacity_n"] == pytest.approx(429_454.8, abs=0.1)
    assert ref["buckle_force_n"] == pytest.approx(429_454.8 * 2.26 / 2.29, abs=0.1)
    assert ref["restrained_force_n"] == pytest.approx(431_483.0, abs=0.1)
    assert ref["vas_m"] == pytest.approx(424.2, abs=0.05)
    assert (ref["kp_range_m"], ref["vas_tolerance_m"]) == ((490, 510), 10)

    path = tmp_path / "single.xlsx"
    m01_single_buckle_workbook(np.int32(2)).save(path)
    book = load_workbook(path, data_only=True)
    header, *rows = book["Route"].values
    route = [dict(zip(header, row)) for row in rows]
    legs = [r for r in route if r["Route Type"] == "Straight"]
    assert [r["KP From"] for r in legs] == [5 * i for i in range(200)]
    assert legs[-1]["KP To"] == 1000 == route[-1]["KP From"]
    weak = [(r["KP From"], r["KP To"]) for r in legs if r["HOOS Mean"] == 1]
    assert (weak[0][0], weak[-1][1], len(weak)) == (490, 510, 4)
    assert {r["HOOS Mean"] for r in legs} == {1, 3}
    assert all(r["Residual Buckle Length Operation"] == 0 for r in legs)
    assert all(r["Residual Buckle Force Operation"] == 400_000 for r in legs)
    header, soil = book["Soils"].values
    soil = dict(zip(header, soil))
    assert [soil[f"Axial {k}"] for k in ("LE", "BE", "HE")] == [0.4999, 0.5, 0.5001]
    header, *rows = book["Operating"].values
    assert {dict(zip(header, row))["Temperature Operation"] for row in rows} == {15}

    if python := os.environ.get("DIGITALMODEL_BUCKPY_PYTHON"):
        request = {"op": "run", "args": {"workbook": str(path), "seed": 1}}
        process = subprocess.run([python, str(WORKER)], input=json.dumps(request),
                                 capture_output=True, text=True, check=True)
        reply = json.loads(process.stdout)
        assert reply["ok"], reply
        (kp, force, vas), = reply["result"]["deterministic"]
        assert ref["kp_range_m"][0] < kp < ref["kp_range_m"][1]
        assert force == pytest.approx(ref["buckle_force_n"], rel=1e-6)
        assert abs(vas - ref["vas_m"]) <= ref["vas_tolerance_m"]
