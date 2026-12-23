"""Tests for scripts/cfd/rerun_extract.py (the rerun-rules extractor)."""

import gzip
import importlib.util
import json
from pathlib import Path
import subprocess
import sys

SCRIPT = Path(__file__).resolve().parents[2] / "scripts" / "cfd" / "rerun_extract.py"


def _load():
    spec = importlib.util.spec_from_file_location("rerun_extract", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def _case(tmp_path: Path, n: int = 1000, settled: bool = True) -> Path:
    case = tmp_path / "case"
    fdir = case / "postProcessing" / "forces" / "0"
    fdir.mkdir(parents=True)
    lines = ["# Force", "# Time total_x total_y total_z pressure_x pressure_y pressure_z "
             "viscous_x viscous_y viscous_z"]
    for i in range(1, n + 1):
        fx = -15.0 + (0.01 * (-1) ** i if settled else -0.01 * i)
        lines.append(f"{i} {fx} 0 1 {fx * 0.4} 0 1 {fx * 0.6} 0 0")
    (fdir / "force.dat").write_text("\n".join(lines) + "\n", encoding="utf-8")
    ydir = case / "postProcessing" / "yPlus" / "0"
    ydir.mkdir(parents=True)
    (ydir / "yPlus.dat").write_text("# Time patch min max average\n1000 hull 1.5 120.0 45.0\n", encoding="utf-8")
    return case


def test_force_stats_settled_window(tmp_path):
    mod = _load()
    out = tmp_path / "out"
    out.mkdir()
    stats = mod.force_stats(_case(tmp_path), out)
    tx = stats["components"]["total_x"]
    assert stats["window"] == 200
    assert abs(tx["mean"] + 15.0) < 1e-9
    assert abs(tx["half_range"] - 0.01) < 1e-9
    assert tx["drift_pct"] < 1e-6
    with gzip.open(out / "forces.csv.gz", "rt", encoding="utf-8") as fh:
        assert fh.readline().startswith("Time,total_x")


def test_force_stats_flags_drift(tmp_path):
    mod = _load()
    out = tmp_path / "out"
    out.mkdir()
    stats = mod.force_stats(_case(tmp_path, settled=False), out)
    assert stats["components"]["total_x"]["drift_pct"] > 1.0


def test_yplus_and_missing_forces(tmp_path):
    mod = _load()
    case = _case(tmp_path)
    assert mod.yplus_stats(case)["hull"]["average"] == 45.0
    empty = tmp_path / "empty"
    empty.mkdir()
    assert mod.force_stats(empty, tmp_path)["status"] == "no force.dat"


def test_cli_writes_manifest_and_finalises(tmp_path):
    case = _case(tmp_path)
    out = tmp_path / "out"
    out.mkdir()
    base = [sys.executable, "-I", str(SCRIPT)]
    subprocess.run(base + ["--case", str(case), "--out", str(out), "--np", "4", "--rc", "0",
                           "--wall", "10", "--peak-bytes", "1000", "--proc-bytes", "400",
                           "--template", "tpl"], check=True)
    subprocess.run(base + ["--finalise", str(out), "--after-bytes", "100"], check=True)
    man = json.loads((out / "manifest.json").read_text(encoding="utf-8"))
    assert man["decomposition"] == {"method": None, "ranks": 4, "partition_sha256": None, "record": None}
    assert man["disk"]["reduction_factor"] == 10.0
    assert json.loads((out / "summary.json").read_text(encoding="utf-8"))["yPlus"]["hull"]["max"] == 120.0


def test_residual_tail_reads_text_columns(tmp_path):
    mod = _load()
    case = tmp_path / "case"
    rdir = case / "postProcessing" / "residuals" / "0"
    rdir.mkdir(parents=True)
    (rdir / "solverInfo.dat").write_text(
        "# Solver information\n"
        "# Time\tp_rgh_solver\tp_rgh_initial\tp_rgh_final\tp_rgh_iters\tp_rgh_converged\n"
        "1\tGAMG\t1.0\t1e-3\t1\ttrue\n"
        "4000\tGAMG\t5.3e-05\t3e-07\t2\ttrue\n",
        encoding="utf-8",
    )
    res = mod.residual_tail(case)
    assert res["first"]["p_rgh"] == 1.0
    assert res["final"]["p_rgh"] == 5.3e-05


def test_decomposition_from_record_and_fallback(tmp_path):
    # #4832: the manifest names the method and partition the run used, not a fixed "scotch".
    mod = _load()
    case = tmp_path / "case"
    (case / "system").mkdir(parents=True)
    (case / "system" / "decomposeParDict").write_text(
        "numberOfSubdomains 4;\nmethod   manual;\nmanualCoeffs { dataFile \"cellDecomposition\"; }\n",
        encoding="utf-8")
    assert mod.decomposition(case, 4) == {
        "method": "manual", "ranks": 4, "partition_sha256": None, "record": None}
    (case / "decomposition-record.json").write_text(json.dumps({
        "method": "manual", "number_of_subdomains": 4, "partition_sha256": "ab" * 32,
        "mesh_sha256": "cd" * 32}), encoding="utf-8")
    assert mod.decomposition(case, 4) == {
        "method": "manual", "ranks": 4, "partition_sha256": "ab" * 32,
        "mesh_sha256": "cd" * 32, "record": "decomposition-record.json"}
