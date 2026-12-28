"""Performance decisions are tied to the saved timings."""

import json
import sys
from dataclasses import asdict
from pathlib import Path

import pytest

from digitalmodel.marine_ops.marine_analysis.profiling import (
    optimization_report, performance_charts, profile_modules, run_analysis,
)


def metric(name="catenary", actual=20, target=10):
    return profile_modules.PerformanceMetrics(name, name, actual, 100, 100, 1, "now", target, True)


def saved(tmp_path, *rows):
    path = tmp_path / "metrics.json"
    path.write_text(json.dumps(dict(metrics=list(rows), timestamp="now", summary={})))
    return path


def report(tmp_path, *rows):
    return optimization_report.OptimizationReportGenerator(saved(tmp_path, *rows), tmp_path / "report.md")


def test_scaling(tmp_path):
    text = report(tmp_path, asdict(metric()), asdict(metric("wave_spectra", 60)))._scaling_analysis()
    assert "160" in text and "60" in text and text.count("[FAIL]") == 2
    assert "Wave" not in report(tmp_path, asdict(metric()))._scaling_analysis()


def test_timing_status(tmp_path):
    profiler = profile_modules.PerformanceProfiler(tmp_path)
    profiler.metrics = [metric()]
    assert profiler.generate_summary()["pass_rate"] == 0
    row = asdict(metric())
    row["meets_target"] = True
    assert "[FAIL] FAIL" in report(tmp_path, row)._performance_overview()
    chart = performance_charts.PerformanceVisualizer(saved(tmp_path, row), tmp_path)
    assert not chart.metrics.iloc[0]["meets_target"]


@pytest.mark.parametrize("field,value", [
    ("meets_target", "false"), ("execution_time_ms", False), ("execution_time_ms", None),
    ("execution_time_ms", -2), ("target_time_ms", 0), ("target_time_ms", float("inf")),
])
def test_invalid_metrics(tmp_path, field, value):
    row = asdict(metric())
    row[field] = value
    with pytest.raises(ValueError):
        report(tmp_path, row)
    with pytest.raises(ValueError):
        performance_charts.PerformanceVisualizer(saved(tmp_path, row), tmp_path)


def test_empty(tmp_path):
    report(tmp_path).generate_report()
    assert "no data" in (tmp_path / "report.md").read_text().lower()


def test_per_test_target(tmp_path):
    text = report(tmp_path, asdict(metric(actual=8, target=5)))._generate_key_findings()
    assert "[FAIL]" in text and "5.00" in text


def test_example(tmp_path):
    text = report(tmp_path, asdict(metric()))._optimization_recommendations()
    code = "def get_initial_guess" + text.split("def get_initial_guess")[1].split("```")[0]
    namespace = {}
    exec(code, namespace)
    # 101 = 2a sinh(50/a), H = 600 a.
    assert namespace["get_initial_guess"](101, 100, 600) == pytest.approx(122660, rel=0.01)


def test_memory(tmp_path):
    text = report(tmp_path, asdict(metric()), asdict(metric()))._memory_analysis()
    assert "Maximum sampled RSS" in text and "100.00 MiB" in text and "200.00" not in text


def test_two_runs(tmp_path):
    first, second = (profile_modules.PerformanceProfiler(tmp_path) for _ in range(2))
    for profiler, name in [(first, "catenary"), (second, "wave_spectra")]:
        profiler.metrics = [metric(name)]
        profiler.save_metrics()
    assert len(list((tmp_path / "metrics").glob("*.json"))) == 2
    with pytest.raises(FileExistsError):
        first.save_metrics()


def test_workflow_paths(tmp_path, monkeypatch):
    calls = []

    def run(cmd, description):
        if cmd[2].endswith(".profile_modules"):
            profile_modules.main(cmd[3:])
        calls.append(cmd)
        return True

    def profile(profiler):
        profiler.metrics = [metric(actual=20)]
        profiler.save_metrics()
        # A concurrent pass sorts last, even when saved in the same second.
        other = profiler.timestamp.rsplit("_", 1)[0] + "_" + "f"*32
        profiler.timestamp = other
        profiler.metrics = [metric(actual=5)]
        profiler.save_metrics()

    monkeypatch.setattr(profile_modules.PerformanceProfiler, "run_all", profile)
    monkeypatch.setattr(run_analysis, "run_command", run)
    monkeypatch.setattr(sys, "argv", ["run_analysis", "--output", str(tmp_path)])
    assert run_analysis.main() == 0
    assert Path(calls[1][3]).is_file()
    for cmd in (calls[0], calls[2], calls[3]):
        assert cmd[1] == "-m"
        assert cmd[2].startswith("digitalmodel.marine_ops.marine_analysis.profiling.")
    for cmd in calls[2:]:
        path = Path(cmd[cmd.index("--input") + 1])
        assert json.loads(path.read_text(encoding="utf-8"))["metrics"][0]["execution_time_ms"] == 20


def test_missing_run_metrics(tmp_path, monkeypatch):
    (tmp_path / "metrics").mkdir()
    (tmp_path / "metrics/performance_metrics_other.json").touch()
    monkeypatch.setattr(run_analysis, "run_command", lambda *args: True)
    monkeypatch.setattr(sys, "argv", ["run_analysis", "--quick", "--output", str(tmp_path)])
    assert run_analysis.main() == 1
