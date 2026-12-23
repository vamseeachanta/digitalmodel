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
    n = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))["cells_per_side"]
    manifest = _stored_runs()["1e5"]["coarse"]["manifest"] | {"cells": n * n}
    (case / "manifest.json").write_text(json.dumps(manifest), encoding="utf-8")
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
    # Removed after import: the fallback must be looked up when the case is built (round 2, note 4).
    monkeypatch.setattr(signal, "SIGUSR1", 30, raising=False)
    ht00.build(tmp_path / "a", ht00.load(), 1e5, 8)
    assert "stopAtWriteNowSignal 30;" in (tmp_path / "a/system/controlDict").read_text()
    monkeypatch.delattr(signal, "SIGUSR1")
    ht00.build(tmp_path / "b", ht00.load(), 1e5, 8)
    assert "stopAtWriteNowSignal 10;" in (tmp_path / "b/system/controlDict").read_text()


def test_json_keeps_more_than_six_digits(tmp_path):
    ht00.ht.write_json(tmp_path / "r.json", {"a": 2.2446712345678}, digits=ht00.DIGITS)
    assert json.loads((tmp_path / "r.json").read_text())["a"] == pytest.approx(2.2446712345678, rel=1e-11)


# ------------------------------------------------ review round 2 (Codex) ---
class _CleanUpReached(Exception):
    pass


def test_rerun_refuses_a_target_that_holds_another_case_before_clean_up(tmp_path, monkeypatch):
    cfg = ht00.load()
    _stored_case(tmp_path, cfg, "1e5", "fine", {"ra": 2e5, "cells_per_side": 160})

    def no_clean_up(case):
        raise _CleanUpReached(case)

    monkeypatch.setattr(ht00.ht, "fresh", no_clean_up)
    with pytest.raises(ValueError, match="not replaced"):
        ht00.run_one(tmp_path, cfg, {}, 1e5, "fine")
    with pytest.raises(ValueError, match="not replaced"):
        ht00.check_targets(tmp_path, cfg, ht00.plan_jobs(cfg, [1e5], None))
    # Same Ra, other grid size: also refused.
    _stored_case(tmp_path / "n", cfg, "1e5", "fine", {"cells_per_side": 80})
    with pytest.raises(ValueError, match="not replaced"):
        ht00.run_one(tmp_path / "n", cfg, {}, 1e5, "fine")
    # A matching case reaches the clean-up; an absent one passes the check.
    _stored_case(tmp_path / "ok", cfg, "1e5", "fine", {"cells_per_side": 160})
    with pytest.raises(_CleanUpReached):
        ht00.run_one(tmp_path / "ok", cfg, {}, 1e5, "fine")
    ht00.check_targets(tmp_path / "empty", cfg, ht00.plan_jobs(cfg, None, None))


def test_empty_selector_is_rejected_and_omitted_selector_means_the_sweep():
    cfg = ht00.load()
    for ras, grids in (([], ["fine"]), ([1e5], []), ([], [])):
        with pytest.raises(ValueError, match="without a value"):
            ht00.plan_jobs(cfg, ras, grids)
    assert ht00.plan_jobs(cfg, None, ["fine"]) == [(ra, "fine") for ra in cfg["rayleigh"]]
    assert len(ht00.plan_jobs(cfg, None, None)) == 12


def test_main_rejects_an_empty_ra_before_any_job(monkeypatch, tmp_path):
    monkeypatch.setattr(ht00.ht, "foam_env", lambda: pytest.fail("reached the solver set-up"))
    monkeypatch.setattr(sys, "argv", ["ht00", "run", "--ra", "--grid", "fine", "--root", str(tmp_path)])
    with pytest.raises(ValueError, match="--ra"):
        ht00.main()


def test_two_grids_are_not_certified_as_three():
    runs = _stored_runs()
    runs["1e5"]["fine"] = json.loads(json.dumps(runs["1e5"]["medium"]))
    with pytest.raises(ValueError, match="fine"):
        ht00.compare(ht00.load(), runs)
    # A manifest cell count that disagrees with the saved size is refused too.
    runs = _stored_runs()
    runs["1e5"]["fine"]["manifest"]["cells"] = 80 * 80
    with pytest.raises(ValueError, match="fine"):
        ht00.compare(ht00.load(), runs)


def _record_copy(tmp_path, monkeypatch):
    import shutil
    doc = tmp_path / "doc"
    shutil.copytree(ht00.DOC, doc)
    monkeypatch.setattr(ht00, "DOC", doc)
    return doc, {f: (doc / f).read_bytes() for f in ("results.json", "results.md")}


def test_empty_reduction_does_not_overwrite_the_record(tmp_path, monkeypatch):
    doc, before = _record_copy(tmp_path, monkeypatch)
    cfg = ht00.load()
    with pytest.raises(FileNotFoundError):
        ht00.reduce(tmp_path / "missing", cfg)
    assert {f: (doc / f).read_bytes() for f in before} == before


def test_partial_reduction_goes_only_to_an_explicit_folder(tmp_path, monkeypatch):
    doc, before = _record_copy(tmp_path, monkeypatch)
    cfg = ht00.load()
    cfg["grids"] = {"coarse": 16}
    _stored_case(tmp_path / "runs", cfg, "1e5", "coarse")
    with pytest.raises(ValueError, match="missing"):
        ht00.reduce(tmp_path / "runs", cfg)
    assert {f: (doc / f).read_bytes() for f in before} == before
    ht00.reduce(tmp_path / "runs", cfg, tmp_path / "partial")
    assert list(json.loads((tmp_path / "partial/results.json").read_text())["runs"]) == ["1e5"]


def test_a_run_killed_before_writing_fields_is_a_missing_result(tmp_path):
    import shutil
    cfg = ht00.load()
    cfg["grids"] = {"coarse": 16}
    case = _stored_case(tmp_path, cfg, "1e5", "coarse")
    shutil.rmtree(case / "226")
    assert ht00.collect(tmp_path, cfg) == {}


def test_manifest_of_a_run_with_no_iterations_has_no_rate(tmp_path, monkeypatch):
    # No /proc/cpuinfo (native Windows, macOS): the machine type stands in (r3 note 5).
    monkeypatch.setattr(ht00.ht, "CPUINFO", tmp_path / "no-cpuinfo")
    (tmp_path / "log.solver").write_text("Build  : test\n", encoding="utf-8")
    rec = ht00.ht.manifest(tmp_path, {"WM_PROJECT_VERSION": "v2606"}, "solver", 1, [1, 1, 1], 0.5, 0, 256)
    assert rec["us_per_cell_iteration"] is None and rec["iterations"] == 0
    assert rec["cpu"] == ht00.ht.platform.machine()


# ------------------------------------------------ review round 3 (Codex) ---
def test_swapped_runs_of_the_same_size_are_refused():
    # Both medium runs have 80 cells per side: only the saved Ra tells them apart (r3 B1).
    runs = _stored_runs()
    assert all(run["ra"] == float(key) for key, grids in runs.items() for run in grids.values())
    a, b = runs["1e4"], runs["1e5"]
    a["medium"], b["medium"] = b["medium"], a["medium"]
    with pytest.raises(ValueError, match="Ra"):
        ht00.compare(ht00.load(), runs)
    # A run without its Ra is refused, not filled in from the key.
    runs = _stored_runs()
    del runs["1e4"]["medium"]["ra"]
    with pytest.raises(ValueError, match="Ra"):
        ht00.compare(ht00.load(), runs)


def test_reduction_keeps_the_saved_rayleigh_number():
    assert ht00.reduce_case(FIXTURE, ht00.load())["ra"] == 1e5


def test_check_target_refuses_a_fractional_cell_count(tmp_path):
    cfg = ht00.load()
    _stored_case(tmp_path, cfg, "1e5", "fine", {"cells_per_side": 160.5})
    with pytest.raises(ValueError, match="not replaced"):
        ht00.check_target(tmp_path / "ra1e5_fine", 1e5, 160)


def test_recompare_writes_to_out_and_leaves_the_record(tmp_path, monkeypatch):
    doc, _ = _record_copy(tmp_path, monkeypatch)
    report = doc / "results.md"
    report.write_text("local edit\n", encoding="utf-8")
    dest = tmp_path / "elsewhere"
    monkeypatch.setattr(sys, "argv", ["ht00", "recompare", "--out", str(dest)])
    ht00.main()
    assert report.read_text(encoding="utf-8") == "local edit\n"
    assert (dest / "results.md").read_text(encoding="utf-8").startswith("# HT-00 results")
    assert json.loads((dest / "results.json").read_text()) == json.loads((doc / "results.json").read_text())


def test_partial_reduction_is_refused_when_out_is_the_record(tmp_path, monkeypatch):
    doc, before = _record_copy(tmp_path, monkeypatch)
    cfg = ht00.load()
    cfg["grids"] = {"coarse": 16}
    _stored_case(tmp_path / "runs", cfg, "1e5", "coarse")
    for out in (doc, tmp_path / "doc/../doc", tmp_path / "doc" / "."):
        with pytest.raises(ValueError, match="missing"):
            ht00.reduce(tmp_path / "runs", cfg, out)
    assert {f: (doc / f).read_bytes() for f in before} == before


def test_report_claims_no_concurrency(tmp_path, monkeypatch):
    _record_copy(tmp_path, monkeypatch)
    cfg = ht00.load()
    cfg["grids"] = {"coarse": 16}
    _stored_case(tmp_path / "runs", cfg, "1e5", "coarse")
    ht00.reduce(tmp_path / "runs", cfg, tmp_path / "partial")
    text = (tmp_path / "partial/results.md").read_text(encoding="utf-8")
    assert "at a time" not in text and "one solver process per run" in text


def test_grid_key_order_does_not_change_the_comparison():
    # YAML mappings are unordered: the fine grid is the largest, not the last key (r4 B1).
    cfg = ht00.load()
    expected = ht00.compare(cfg, _stored_runs())
    cfg["grids"] = dict(sorted(cfg["grids"].items()))  # coarse, fine, medium
    table = ht00.compare(cfg, _stored_runs())
    assert table == expected
    r = table["1e5"]["Nu_0"]
    assert r["fine"] == r["gci"]["values_fine_to_coarse"][0] == _stored_runs()["1e5"]["fine"]["Nu_0"]
    assert "Fine grid (160 x 160)" in ht00.markdown(cfg, _stored_runs(), table)


@pytest.mark.parametrize("link", ["hardlink_to", "symlink_to"])
def test_reports_linked_to_the_record_are_replaced_not_written_through(tmp_path, monkeypatch, link):
    # A folder whose report files are links to the record must not overwrite the record (r4 B2).
    doc, before = _record_copy(tmp_path, monkeypatch)
    cfg = ht00.load()
    cfg["grids"] = {"coarse": 16}
    _stored_case(tmp_path / "runs", cfg, "1e5", "coarse")
    dest = tmp_path / "partial"
    dest.mkdir()
    for f in before:
        getattr(dest / f, link)(doc / f)
    assert not ht00.is_record(dest)
    ht00.reduce(tmp_path / "runs", cfg, dest)
    assert {f: (doc / f).read_bytes() for f in before} == before
    assert len(json.loads((dest / "results.json").read_text())["runs"]) == 1
    assert not (dest / "results.json").is_symlink()


# ------------------------------------------------ review round 5 (Codex) ---
@pytest.mark.parametrize("drop", [("fine",), ("medium",), ("medium", "fine"), ("coarse", "medium", "fine")])
def test_fewer_than_three_configured_grids_give_no_decision(drop):
    # Without the fine key the 80-cell run became "fine" and 3 x spread passed all six 1e5 checks (r5 B1).
    cfg = ht00.load()
    for g in drop:
        del cfg["grids"][g]
    assert not ht00.three_grids(cfg)
    assert ht00.compare(cfg, _stored_runs()) == {}
    text = ht00.markdown(cfg, _stored_runs(), {})
    assert "no comparison" in text and "| yes |" not in text


def test_three_grids_need_three_distinct_whole_sizes():
    cfg = ht00.load()
    assert ht00.three_grids(cfg)
    for grids in ({"coarse": 40, "medium": 80, "fine": 80}, {"coarse": 40, "medium": 80, "fine": 160.0},
                  {"coarse": 40, "medium": 80, "fine": 160, "extra": 320}, {"coarse": 0, "medium": 80, "fine": 160}):
        assert not ht00.three_grids(cfg | {"grids": grids})


def test_two_grid_reports_never_replace_the_record(tmp_path, monkeypatch):
    # Eight complete runs of a two-grid case.yaml must not replace the twelve-run record (r5 B1).
    doc, before = _record_copy(tmp_path, monkeypatch)
    cfg = ht00.load()
    del cfg["grids"]["fine"]
    runs = {k: {g: v for g, v in r.items() if g != "fine"} for k, r in _stored_runs().items()}
    monkeypatch.setattr(ht00, "collect", lambda root, c: runs)
    with pytest.raises(ValueError, match="three distinct"):
        ht00.reduce(tmp_path / "runs", cfg)
    with pytest.raises(ValueError, match="three distinct"):
        ht00.recompare(cfg)
    assert {f: (doc / f).read_bytes() for f in before} == before
    assert ht00.reduce(tmp_path / "runs", cfg, tmp_path / "partial") == {}
    assert sum(len(r) for r in json.loads((tmp_path / "partial/results.json").read_text())["runs"].values()) == 8


def test_one_grid_partial_report_lists_runs_without_comparison(tmp_path, monkeypatch):
    _record_copy(tmp_path, monkeypatch)
    cfg = ht00.load()
    cfg["grids"] = {"coarse": 16}
    _stored_case(tmp_path / "runs", cfg, "1e5", "coarse")
    assert ht00.reduce(tmp_path / "runs", cfg, tmp_path / "partial") == {}
    doc = json.loads((tmp_path / "partial/results.json").read_text())
    assert doc["comparison"] == {} and list(doc["runs"]["1e5"]) == ["coarse"]
    text = (tmp_path / "partial/results.md").read_text(encoding="utf-8")
    assert "no comparison" in text and "| 1e5 | coarse | 256 |" in text


# ------------------------------------------------ review round 6 (Codex) ---
def test_shortened_rayleigh_list_never_replaces_the_record(tmp_path, monkeypatch):
    # Without 1e4 in case.yaml, nine runs gave no "missing" and replaced the 12-run record (r6 B1).
    doc, before = _record_copy(tmp_path, monkeypatch)
    cfg = ht00.load()
    cfg["rayleigh"].remove(1e4)
    stored = _stored_runs()
    subset = {ht00.ra_key(a): stored[ht00.ra_key(a)] for a in cfg["rayleigh"]}
    monkeypatch.setattr(ht00, "collect", lambda root, c: subset)
    with pytest.raises(ValueError, match="1e4_coarse"):
        ht00.reduce(tmp_path / "runs", cfg)
    with pytest.raises(ValueError, match="missing"):
        ht00.write(cfg, subset, {})
    assert {f: (doc / f).read_bytes() for f in before} == before
    # The partial reduction stays available in a separate folder.
    ht00.reduce(tmp_path / "runs", cfg, tmp_path / "partial")
    assert sum(len(v) for v in json.loads((tmp_path / "partial/results.json").read_text())["runs"].values()) == 9
    # The full record with the same shortened list is still accepted (recompare reads all 12 runs).
    assert ht00.record_gaps(cfg, stored) == []


def test_float_grid_size_is_refused_before_any_clean_up(tmp_path, monkeypatch):
    # 160 == 160.0, so the saved size matched and ht.fresh erased the case (r6 B2).
    cfg = ht00.load()
    cfg["grids"]["fine"] = 160.0
    assert not ht00.three_grids(cfg)
    case = _stored_case(tmp_path, cfg, "1e5", "fine", {"cells_per_side": 160})
    monkeypatch.setattr(ht00.ht, "fresh", lambda case: pytest.fail("cleanup reached"))
    with pytest.raises(ValueError, match="even integer"):
        ht00.plan_jobs(cfg, [1e5], ["fine"])
    with pytest.raises(ValueError, match="even integer"):
        ht00.check_targets(tmp_path, cfg, [(1e5, "fine")])
    with pytest.raises(ValueError, match="even integer"):
        ht00.run_one(tmp_path, cfg, {}, 1e5, "fine")
    with pytest.raises(ValueError, match="even integer"):  # absent directory too
        ht00.run_one(tmp_path / "empty", cfg, {}, 1e5, "fine")
    assert (case / "manifest.json").is_file() and not (tmp_path / "empty").exists()
    # A single job on a valid grid still plans.
    assert ht00.plan_jobs(cfg, [1e5], ["medium"]) == [(1e5, "medium")]


def test_odd_grid_sizes_are_refused():
    # On five cells the two middle columns are 0.3 and 0.5: u and v were sampled at 0.4, 20 % low (r6 B3).
    assert not ht00.three_grids({"grids": {"a": 5, "b": 10, "c": 20}})
    assert ht00.three_grids({"grids": {"a": 6, "b": 10, "c": 20}})
    with pytest.raises(ValueError, match="even integer"):
        ht00.plan_jobs({"rayleigh": [1e5], "grids": {"a": 5}}, None, None)
    t = (np.arange(5) + 0.5) / 5
    x, y = np.meshgrid(t, t)
    f = dict(x=x, y=y, V=np.ones_like(x), T=300.5 - x, u=x - (y - 0.5) ** 2, v=y - (x - 0.5) ** 2)
    with pytest.raises(ValueError, match="even"):
        ht00.reduce_fields(f, 1., 1., 1., 300.5, 299.5)


def test_even_grid_samples_the_mid_planes():
    t = (np.arange(6) + 0.5) / 6
    x, y = np.meshgrid(t, t)
    f = dict(x=x, y=y, V=np.ones_like(x), T=300.5 - x, u=x - (y - 0.5) ** 2, v=y - (x - 0.5) ** 2)
    r = ht00.reduce_fields(f, 1., 1., 1., 300.5, 299.5)
    assert (r["u_max"], r["y_umax"], r["v_max"], r["x_vmax"]) == pytest.approx((0.5, 0.5, 0.5, 0.5))


# ------------------------------------------------ review round 7 (Codex) ---
def test_two_cells_per_side_are_refused(tmp_path, monkeypatch):
    # Two cells passed the parity guard; the three-point fit then saw one sample and gave
    # v_max = -0.0625 at x = -0.375, outside the cavity (r7 B1).
    cfg = ht00.load()
    cfg["grids"] = {"coarse": 2, "medium": 4, "fine": 8}
    assert not ht00.three_grids(cfg)
    case = _stored_case(tmp_path, cfg, "1e5", "coarse", {"cells_per_side": 2})
    monkeypatch.setattr(ht00.ht, "fresh", lambda case: pytest.fail("cleanup reached"))
    for call in (lambda: ht00.plan_jobs(cfg, [1e5], ["coarse"]),
                 lambda: ht00.check_targets(tmp_path, cfg, [(1e5, "coarse")]),
                 lambda: ht00.run_one(tmp_path, cfg, {}, 1e5, "coarse")):
        with pytest.raises(ValueError, match="at least 4"):
            call()
    assert (case / "manifest.json").is_file()
    assert ht00.plan_jobs(cfg, [1e5], ["medium"]) == [(1e5, "medium")]
    x, y = np.meshgrid([.25, .75], [.25, .75])
    f = dict(x=x, y=y, V=np.ones_like(x), T=300.5 - x, u=y - .5, v=.5 - x)
    with pytest.raises(ValueError, match="at least 4"):
        ht00.reduce_fields(f, 1., 1., 1., 300.5, 299.5)
