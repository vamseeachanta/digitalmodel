"""HT-01 tall cavity: the case is written from its YAML, and the stored results support the note.

No solver runs here.
"""
from __future__ import annotations

import copy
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


@pytest.mark.parametrize("grid", ["coarse", "medium"])
def test_second_model_differs_from_sst_only_in_the_turbulence_fields(tmp_path, grid):
    cfg = ht01.load()
    sst, lm = tmp_path / "sst", tmp_path / "lm"
    ht01.build(sst, cfg, grid, "kOmegaSST")
    ht01.build(lm, cfg, grid, cfg["second_model"]["name"])
    names = {p.relative_to(lm).as_posix() for p in lm.rglob("*") if p.is_file()}
    base = {p.relative_to(sst).as_posix() for p in sst.rglob("*") if p.is_file()}
    assert names - base == {"0/gammaInt", "0/ReThetat"} and base <= names
    changed = {n for n in base if (sst / n).read_bytes() != (lm / n).read_bytes()}
    assert changed == {"constant/turbulenceProperties", "case_setup.json"}
    assert "internalField uniform 70.0;" in (lm / "0/ReThetat").read_text(encoding="utf-8")
    schemes = (lm / "system/fvSchemes").read_text(encoding="utf-8")
    assert "div(phi,gammaInt)" in schemes and "div(phi,ReThetat)" in schemes


def test_builder_takes_its_numbers_from_the_yaml(tmp_path):
    """A changed input has to reach the written case; a constant left in the builder would not."""
    cfg = copy.deepcopy(ht01.load())
    cfg["geometry_m"] |= {"width": 0.05, "height": 1.5, "depth": 0.4}
    cfg["walls_k"] = {"cold": 280.0, "hot": 300.0}
    cfg["air"] |= {"pressure_pa": 90000, "mu": 2.0e-5, "pr": 0.71, "cp": 1010.0}
    cfg["turbulence"] |= {"k0": 0.002, "omega0": 3.5, "prt": 0.9, "gamma_int0": 0.5, "re_thetat0": 123.0}
    cfg["relaxation"] = {"p_rgh": 0.61, "U": 0.31, "h": 0.81, "turbulence": 0.51}
    cfg["grids"]["coarse"] = [10, 20, 4]
    cfg["iterations"], cfg["decomposition"], cfg["heights"] = 1234, [1, 2, 1], [0.25]
    ht01.build(tmp_path, cfg, "coarse", "kOmegaSSTLM")

    def text(name: str) -> str:
        return (tmp_path / name).read_text(encoding="utf-8")

    mesh, control, solution = text("system/blockMeshDict"), text("system/controlDict"), text("system/fvSolution")
    assert "(10 20 4) simpleGrading" in mesh and "(0.05 1.5 0.2)" in mesh
    assert "endTime 1234;" in control and "start (1e-06 0.375001 1e-06);" in control
    assert "y0.25" in control and "y0.5" not in control
    for line in ("p_rgh 0.61;", "U 0.31;", "h 0.81;", "ReThetat)\" 0.51;"):
        assert line in solution
    assert "numberOfSubdomains 2;" in text("system/decomposeParDict")
    heat = text("0/T")
    assert "internalField uniform 290.0;" in heat and "uniform 280.0" in heat and "uniform 300.0" in heat
    gas = text("constant/thermophysicalProperties")
    assert "mu 2e-05;" in gas and "Pr 0.71;" in gas and "Cp 1010;" in gas
    for name, start in (("p", 90000), ("k", 0.002), ("omega", 3.5), ("gammaInt", 0.5), ("ReThetat", 123.0)):
        assert f"internalField uniform {start};" in text(f"0/{name}")
    assert "Prt 0.9;" in text("0/alphat")
    assert json.loads(text("case_setup.json"))["config"] == cfg


def test_missing_input_stops_the_builder(tmp_path):
    cfg = copy.deepcopy(ht01.load())
    del cfg["walls_k"]["hot"]
    with pytest.raises(KeyError, match="hot"):
        ht01.build(tmp_path, cfg, "coarse", "kOmegaSST")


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


def test_second_model_checks_follow_from_the_stored_numbers():
    cfg, second = ht01.load(), RESULTS["second_model"]
    assert second["name"] == cfg["second_model"]["name"] and list(second["grids"]) == cfg["second_model"]["grids"]
    for grid, run in second["grids"].items():
        assert second["checks"][grid] == ht01.judge(run, cfg["pass"])
        assert run["manifest"]["cells"] == RESULTS["grids"][grid]["manifest"]["cells"]


def test_note_quotes_the_stored_results():
    note = (ht01.DOC / "README.md").read_text(encoding="utf-8")
    for grid in [*RESULTS["grids"].values(), *RESULTS["second_model"]["grids"].values()]:
        assert f"{grid['nusselt']:.3f}" in note
        assert f"{grid['manifest']['cells']:,}".replace(",", " ") in note
        assert re.search(rf"\b{math.floor(grid['manifest']['solver_wall_s'] + 0.5)} s\b", note)
