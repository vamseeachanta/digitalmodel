"""HT-01 tall cavity: the case is written from its YAML, and the stored results support the note.

No solver runs here.
"""
from __future__ import annotations

import importlib
import json
import math
import re
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts/cfd/heat_transfer"))
ht = importlib.import_module("htlib")
ht01 = importlib.import_module("ht01_tall_cavity")
RESULTS = json.loads((ht01.DOC / "results.json").read_text(encoding="utf-8"))


@pytest.mark.parametrize("grid", ["coarse", "medium", "fine"])
def test_case_follows_the_yaml(tmp_path, grid):
    cfg = ht01.load()
    ht01.build(tmp_path, cfg, grid, cfg["turbulence"]["model"])
    mesh = (tmp_path / "system/blockMeshDict").read_text()
    nx, ny, nz = cfg["grids"][grid]
    assert f"({nx} {ny} {nz}) simpleGrading" in mesh
    assert RESULTS["grids"][grid]["manifest"]["cells"] == nx * ny * nz
    assert f"uniform {cfg['walls_k']['hot']}" in (tmp_path / "0/T").read_text()
    split = (tmp_path / "system/decomposeParDict").read_text()
    assert "method hierarchical" in split and "n (1 6 1)" in split


@pytest.mark.parametrize("model, field", [("kOmegaSST", "omega"), ("LaunderSharmaKE", "epsilon"), ("kEpsilonPhitF", "phit")])
def test_each_model_gets_its_own_fields(tmp_path, model, field):
    ht01.build(tmp_path, ht01.load(), "coarse", model)
    assert (tmp_path / "0" / field).is_file()
    assert f"RASModel {model};" in (tmp_path / "constant/turbulenceProperties").read_text()


def test_unknown_model_is_refused(tmp_path):
    with pytest.raises(ValueError, match="no wall treatment"):
        ht01.build(tmp_path, ht01.load(), "coarse", "notAModel")


def test_rank_limit():
    with pytest.raises(ValueError, match="limit is 6"):
        ht.decompose_dict([2, 2, 2])


def test_settled_reads_two_windows():
    history = [(float(t), 10.0 if t <= 50 else 11.0) for t in range(1, 101)]
    out = ht.settled(history, 50)
    assert out["mean"] == pytest.approx(11.0)
    assert out["drift_pct"] == pytest.approx(100 / 11)


def test_grid_study_second_order_and_scattered():
    cells = [1000, 8000, 64000]
    out = ht.gci(cells, [1 + 0.04, 1 + 0.01, 1 + 0.0025])
    assert out["status"] == "monotone" and out["observed_order"] == pytest.approx(2.0)
    out = ht.gci(cells, [1.0, 1.02, 1.01])
    assert out["status"] == "oscillatory" and out["uncertainty_pct"] == pytest.approx(3 * 100 * 0.02 / 1.01)


def test_rayleigh_number_is_close_to_the_paper():
    assert ht01.rayleigh(ht01.load()) == pytest.approx(0.86e6, rel=0.05)


def test_stored_checks_follow_from_the_stored_numbers():
    limits, fine = ht01.load()["pass"], RESULTS["grids"]["fine"]
    mid, checks = fine["heights"]["0.5"], RESULTS["checks_on_fine_grid"]
    peak = max(abs(mid["down_peak_error_pct"]), abs(mid["up_peak_error_pct"]))
    assert checks["peak_velocity"] is (peak <= limits["peak_velocity_pct"]) is False
    assert checks["temperature_mean"] is (mid["temperature_mean_abs_pct"] <= limits["temperature_pct_of_plate_difference"])
    assert checks["heat_balance"] is (fine["heat_balance_pct"] <= limits["heat_balance_pct"])
    assert all(v["drift_pct"] < 0.2 for g in RESULTS["grids"].values() for v in g["settling"].values())


def test_note_quotes_the_stored_results():
    note = (ht01.DOC / "README.md").read_text(encoding="utf-8")
    for grid in RESULTS["grids"].values():
        assert f"{grid['nusselt']:.3f}" in note
        assert f"{grid['manifest']['cells']:,}".replace(",", " ") in note
        assert re.search(rf"\b{math.floor(grid['manifest']['solver_wall_s'] + 0.5)} s\b", note)
