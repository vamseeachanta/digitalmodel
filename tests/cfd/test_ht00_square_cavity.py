"""HT-00 square cavity (de Vahl Davis 1983): post-processing and the stored record.

No solver runs here. The fixture is the final iteration of a real 16 x 16
OpenFOAM v2606 run at Ra = 1e5 (fields C, V, T, U and case_setup.json, 35 272 bytes).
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
ht00 = importlib.import_module("ht00_square_cavity")
FIXTURE = Path(__file__).parent / "fixtures/ht00_square_cavity_ra1e5_n16"


def test_wall_gradient_is_exact_for_a_parabola():
    t = lambda d: 2.0 - 3.0 * d + 5.0 * d**2  # noqa: E731
    d1, d2 = np.array([0.01, 0.2]), np.array([0.035, 0.5])
    assert np.allclose(ht00.wall_gradient(t(0.0), d1, t(d1), d2, t(d2)), -3.0)


def test_peak_is_exact_for_a_parabola():
    x = np.linspace(0.0, 1.0, 21) ** 1.3  # uneven spacing
    x0, y0 = ht00.peak(x, 7.0 - 40.0 * (x - 0.137) ** 2)
    assert x0 == pytest.approx(0.137) and y0 == pytest.approx(7.0)


def test_pure_conduction_gives_nu_one():
    n, length = 8, 1.0
    edges = np.cumsum(np.r_[0.0, np.linspace(1.0, 2.0, n)])
    edges /= edges[-1]
    xc = 0.5 * (edges[1:] + edges[:-1])
    x, y = np.meshgrid(xc, xc)
    dx = np.diff(edges)
    fields = {"x": x, "y": y, "V": np.outer(dx, dx) * 0.01, "T": 300.5 - x, "u": 0 * x, "v": 0 * x}
    out = ht00.reduce_fields(fields, length, 1.0, 1.0, 300.5, 299.5)
    assert out["Nu_0"] == pytest.approx(1.0) and out["Nu_cold"] == pytest.approx(1.0)


def test_reader_and_reduction_on_the_stored_run():
    cfg = ht00.load()
    out = ht00.reduce_case(FIXTURE, cfg)
    assert out["cells_per_side"] == 16
    # Values of the stored run, as reduced when it was stored.
    assert out["Nu_0"] == pytest.approx(4.619034, rel=1e-5)
    assert out["u_max"] == pytest.approx(36.64907, rel=1e-5)
    assert out["y_umax"] == pytest.approx(0.857909, rel=1e-5)
    assert out["v_max"] == pytest.approx(69.67800, rel=1e-5)
    assert out["x_vmax"] == pytest.approx(0.064388, rel=1e-4)
    assert abs(out["heat_balance_pct"]) < 1e-3
    # Even this 16 x 16 grid is within 6 % of Table V at Ra = 1e5.
    ref = cfg["reference"]["values"]["1e5"]
    for q in ("Nu_0", "u_max", "v_max"):
        assert abs(out[q] / ref[q] - 1) < 0.06, q


def test_case_sets_the_rayleigh_number(tmp_path):
    cfg = ht00.load()
    setup = ht00.build(tmp_path, cfg, 1e6, 40)
    ra = cfg["gravity"] * cfg["beta"] * cfg["delta_t_k"] * cfg["length_m"] ** 3 / (setup["nu"] * setup["alpha"])
    assert ra == pytest.approx(1e6) and setup["nu"] / setup["alpha"] == pytest.approx(0.71)
    assert "(40 40 1) simpleGrading" in (tmp_path / "system/blockMeshDict").read_text()
    assert "uniform 300.5" in (tmp_path / "0/T").read_text()


def test_reference_values_are_table_v():
    ref = ht00.load()["reference"]["values"]
    assert [ref[k]["Nu_0"] for k in ("1e3", "1e4", "1e5", "1e6")] == [1.117, 2.238, 4.509, 8.817]
    assert [ref[k]["v_max"] for k in ("1e3", "1e4", "1e5", "1e6")] == [3.697, 19.617, 68.59, 219.36]


def test_stored_results_are_consistent():
    record = json.loads((ht00.DOC / "results.json").read_text(encoding="utf-8"))
    assert set(record["comparison"]) == {"1e3", "1e4", "1e5", "1e6"}
    for key, row in record["comparison"].items():
        for q in ht00.QUANTITIES:
            r = row[q]
            assert r["fine"] == record["runs"][key]["fine"][q]
            assert r["diff_fine_pct"] == pytest.approx(100 * (r["fine"] / r["reference"] - 1), abs=2e-3)
        for grid, run in record["runs"][key].items():
            assert run["manifest"]["solver_wall_s"] < 900, (key, grid)
            assert math.isfinite(run["Nu_0"])


# ------------------------------------------------ review round 1 (Codex) ---
def _stored_runs() -> dict:
    return json.loads((ht00.DOC / "results.json").read_text(encoding="utf-8"))["runs"]


def test_case_dir_rejects_a_rayleigh_number_outside_case_yaml(tmp_path):
    # 2e5 used to share ra1e5_fine with 1e5 (round(log10(2e5)) = 5) and erase it.
    assert ht00.case_dir(tmp_path, 1e5, "fine").name == "ra1e5_fine"
    with pytest.raises(ValueError):
        ht00.case_dir(tmp_path, 2e5, "fine")


def test_job_list_rejects_unknown_and_duplicate_jobs_before_any_clean_up():
    cfg = ht00.load()
    assert len(ht00.plan_jobs(cfg, None, None)) == 12
    with pytest.raises(ValueError):
        ht00.plan_jobs(cfg, [2e5], ["fine"])
    with pytest.raises(ValueError):
        ht00.plan_jobs(cfg, [1e5, 1e5], ["fine"])
    with pytest.raises(ValueError):
        ht00.plan_jobs(cfg, [1e5], ["finest"])


def _stored_case(tmp_path, cfg, ra_key: str, grid: str, setup_edit: dict | None = None):
    import shutil
    case = tmp_path / f"ra{ra_key}_{grid}"
    shutil.copytree(FIXTURE, case)
    if setup_edit:
        setup = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
        (case / "case_setup.json").write_text(json.dumps(setup | setup_edit), encoding="utf-8")
    (case / "manifest.json").write_text(json.dumps(_stored_runs()["1e5"]["coarse"]["manifest"]), encoding="utf-8")
    return case


def test_collect_checks_the_saved_rayleigh_number_and_grid(tmp_path):
    cfg = ht00.load()
    cfg["grids"] = {"coarse": 16}
    _stored_case(tmp_path, cfg, "1e5", "coarse")
    assert ht00.collect(tmp_path, cfg)["1e5"]["coarse"]["Nu_0"] == pytest.approx(4.619034, rel=1e-5)
    _stored_case(tmp_path / "ra", cfg, "1e5", "coarse", {"ra": 2e5})
    with pytest.raises(ValueError, match="Ra"):
        ht00.collect(tmp_path / "ra", cfg)
    cfg["grids"] = {"coarse": 40}
    with pytest.raises(ValueError, match="cells"):
        ht00.collect(tmp_path, cfg)


@pytest.mark.parametrize("edit", [{"converged": False}, {"stopped_at_time_limit": True},
                                  {"exit_code": 1}, {"mesh": {"mesh_ok": False}}])
def test_failed_runs_are_left_out_of_the_comparison(edit):
    runs = _stored_runs()
    runs["1e5"]["fine"]["manifest"] |= edit
    table = ht00.compare(ht00.load(), runs)
    assert "1e5" not in table and set(table) == {"1e3", "1e4", "1e6"}
    assert ht00.usable(runs["1e5"]["coarse"]["manifest"])
    assert not ht00.usable(runs["1e5"]["fine"]["manifest"])


def test_stored_comparison_is_recomputed_from_the_stored_runs():
    record = json.loads((ht00.DOC / "results.json").read_text(encoding="utf-8"))
    for key, run in ((k, r) for k, g in record["runs"].items() for r in g.values()):
        assert ht00.usable(run["manifest"]), key
    fresh = ht00.compare(ht00.load(), record["runs"])
    assert json.loads(json.dumps(ht00.ht.tidy(fresh, ht00.DIGITS))) == record["comparison"]
    flags = [r[q]["within_criterion"] for r in record["comparison"].values() for q in (*ht00.QUANTITIES, "Nu_bar")]
    assert (len(flags), sum(flags)) == (24, 23)
    assert not record["comparison"]["1e4"]["Nu_0"]["within_criterion"]


@pytest.mark.skipif(not hasattr(__import__("signal"), "SIGUSR1"), reason="POSIX signals only")
@pytest.mark.parametrize("ignore, killed", [(False, False), (True, True)])
def test_solver_is_stopped_then_killed_at_the_deadline(tmp_path, ignore, killed):
    import subprocess
    import time
    child = tmp_path / "child.py"
    child.write_text("import signal, sys, time\n"
                     + ("signal.signal(signal.SIGUSR1, signal.SIG_IGN)\n" if ignore else
                        "signal.signal(signal.SIGUSR1, lambda *a: sys.exit(0))\n")
                     + "time.sleep(60)\n", encoding="utf-8")
    proc = subprocess.Popen([sys.executable, str(child)])
    start = time.monotonic()
    out = ht00.wait_with_deadline(proc, limit_s=1.0, grace_s=1.0)
    assert time.monotonic() - start < 2.0 + 1.0
    assert proc.poll() is not None
    assert out == {"stopped_at_time_limit": True, "killed_after_grace": killed, "exit_code": proc.returncode}


def test_build_without_sigusr1_uses_the_linux_number(tmp_path, monkeypatch):
    import signal
    monkeypatch.delattr(signal, "SIGUSR1", raising=False)
    ht00.build(tmp_path, ht00.load(), 1e5, 8)
    assert "stopAtWriteNowSignal 10;" in (tmp_path / "system/controlDict").read_text()


def test_json_keeps_more_than_six_digits(tmp_path):
    ht00.ht.write_json(tmp_path / "r.json", {"a": 2.2446712345678}, digits=ht00.DIGITS)
    assert json.loads((tmp_path / "r.json").read_text())["a"] == pytest.approx(2.2446712345678, rel=1e-11)
