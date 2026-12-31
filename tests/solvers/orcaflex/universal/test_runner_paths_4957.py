"""Regression tests for #4957: the universal runner and its neighbours.

No licensed solver is used; OrcFxAPI is replaced by stand-in objects.
"""

from __future__ import annotations

import importlib
import logging
import multiprocessing
import sys
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import Mock

import pytest
from click.testing import CliRunner

from digitalmodel.solvers.orcaflex import universal_cli
from digitalmodel.solvers.orcaflex.yaml_utils import orcaflex_dump, orcaflex_load
from digitalmodel.solvers.orcaflex.universal.batch_processor import BatchProcessor
from digitalmodel.solvers.orcaflex.universal.model_discovery import ModelDiscovery
from digitalmodel.solvers.orcaflex.universal.status_reporter import StatusReporter
from digitalmodel.solvers.orcaflex.universal.universal_runner import (
    RunResults,
    UniversalOrcaFlexRunner,
)

MODEL_TEXT = "General:\n  StageDuration: [10, 100]\nEnvironment:\n  WaterDepth: 100\n"


class _StandInModel:
    """Records which solver calls were made."""

    instances: list = []

    def __init__(self, path=None):
        self.path = path
        self.calls: list = []
        self.state = SimpleNamespace(name="Reset")
        self.general = SimpleNamespace(StageDuration=[10.0, 100.0])
        _StandInModel.instances.append(self)

    def __getitem__(self, name):
        assert name == "General"
        return self.general

    def CalculateStatics(self):
        self.calls.append("statics")
        self.state = SimpleNamespace(name="InStaticState")

    def RunSimulation(self):
        self.calls.append("dynamics")
        self.state = SimpleNamespace(name="SimulationStopped")

    def SaveSimulation(self, path):
        self.calls.append("save")
        Path(path).write_text("sim", encoding="utf-8")


@pytest.fixture
def stand_in_api(monkeypatch):
    _StandInModel.instances = []
    monkeypatch.setitem(sys.modules, "OrcFxAPI", SimpleNamespace(Model=_StandInModel))
    return _StandInModel


def _models(tmp_path: Path, names=("a.yml", "b.yml")) -> list:
    paths = []
    for name in names:
        p = tmp_path / name
        p.write_text(MODEL_TEXT, encoding="utf-8")
        paths.append(p)
    return paths


# ---------------------------------------------------------------------------
# One solve function for both paths
# ---------------------------------------------------------------------------


def test_parallel_default_processor_runs_dynamics(stand_in_api, tmp_path):
    model = _models(tmp_path, ("a.yml",))[0]
    processor = BatchProcessor(max_workers=1, mock_mode=False)
    result = processor._default_processor(
        model, tmp_path, analysis_type="dynamic", simulation_time=50.0
    )
    assert result["success"], result["error"]
    assert stand_in_api.instances[0].calls == ["dynamics", "save"]
    assert result["analysis_type"] == "dynamic"


def test_parallel_and_sequential_paths_make_the_same_calls(stand_in_api, tmp_path):
    models = _models(tmp_path)
    runner = UniversalOrcaFlexRunner(base_dir=tmp_path, mock_mode=False, max_workers=2)
    out = tmp_path / "out_parallel"
    parallel = runner.run(models=models, output_directory=out, parallel=True,
                          analysis_type="both", simulation_time=50.0)
    parallel_calls = sorted(tuple(m.calls) for m in stand_in_api.instances)

    stand_in_api.instances.clear()
    sequential = runner.run(models=models, output_directory=tmp_path / "out_seq",
                            parallel=False, analysis_type="both", simulation_time=50.0)
    sequential_calls = sorted(tuple(m.calls) for m in stand_in_api.instances)

    assert parallel.successful == sequential.successful == 2
    assert parallel_calls == sequential_calls == [("statics", "dynamics", "save")] * 2


def test_simulation_time_that_cannot_be_applied_is_an_error(monkeypatch, tmp_path):
    class NoGeneral(_StandInModel):
        def __getitem__(self, name):
            raise KeyError(name)

    _StandInModel.instances = []
    monkeypatch.setitem(sys.modules, "OrcFxAPI", SimpleNamespace(Model=NoGeneral))
    model = _models(tmp_path, ("a.yml",))[0]
    result = BatchProcessor(max_workers=1, mock_mode=False)._default_processor(
        model, tmp_path, analysis_type="dynamic", simulation_time=50.0
    )
    assert result["success"] is False
    assert "simulation_time" in result["error"]
    assert "save" not in NoGeneral.instances[0].calls


# ---------------------------------------------------------------------------
# Discovery: exclusions match the file name, and are listed
# ---------------------------------------------------------------------------


def test_default_exclusion_does_not_match_a_folder_name(tmp_path):
    folder = tmp_path / "campaign_old"
    folder.mkdir()
    _models(folder, ("riser.yml",))
    backup = tmp_path / "backup_runs" / "case1"
    backup.mkdir(parents=True)
    _models(backup, ("riser2.yml",))

    discovery = ModelDiscovery()
    assert [p.name for p in discovery.find_models(folder, pattern="*.yml")] == ["riser.yml"]
    found = discovery.find_models(tmp_path, pattern="*.yml", recursive=True)
    assert sorted(p.name for p in found) == ["riser.yml", "riser2.yml"]


def test_excluded_file_is_listed_with_its_reason(tmp_path):
    _models(tmp_path, ("riser.yml", "riser_old.yml"))
    discovery = ModelDiscovery()
    found = discovery.find_models(tmp_path, pattern="*.yml")
    assert [p.name for p in found] == ["riser.yml"]
    reasons = {Path(e["model"]).name: e["reason"] for e in discovery.exclusions}
    assert "*_old*" in reasons["riser_old.yml"]


def test_runner_reports_excluded_files(tmp_path):
    _models(tmp_path, ("riser.yml", "riser_old.yml"))
    runner = UniversalOrcaFlexRunner(base_dir=tmp_path, mock_mode=True)
    results = runner.run(input_directory=tmp_path, pattern="*.yml", parallel=False)
    assert results.total == 1
    assert [Path(e["model"]).name for e in results.excluded] == ["riser_old.yml"]


# ---------------------------------------------------------------------------
# Status: the sequential path updates the reporter; failures are not success
# ---------------------------------------------------------------------------


def test_sequential_path_updates_the_status_reporter(tmp_path):
    models = _models(tmp_path, ("a.yml",))
    reporter = StatusReporter(enable_colors=False)
    runner = UniversalOrcaFlexRunner(base_dir=tmp_path, mock_mode=True)
    runner.run(models=models, output_directory=tmp_path / "out", parallel=False,
               status_reporter=reporter)
    report = reporter.generate_report()
    assert report["execution_summary"]["total_models"] == 1
    assert report["execution_summary"]["successful"] == 1


def test_parallel_path_lists_failed_models_in_the_reporter(monkeypatch, tmp_path):
    class Diverges(_StandInModel):
        def CalculateStatics(self):
            self.calls.append("statics")
            self.state = SimpleNamespace(name="Reset")

    _StandInModel.instances = []
    monkeypatch.setitem(sys.modules, "OrcFxAPI", SimpleNamespace(Model=Diverges))
    models = _models(tmp_path)
    reporter = StatusReporter(enable_colors=False)
    runner = UniversalOrcaFlexRunner(base_dir=tmp_path, mock_mode=False, max_workers=2)
    results = runner.run(models=models, output_directory=tmp_path / "out", parallel=True,
                         status_reporter=reporter)
    assert results.status != "success"
    assert results.failed == 2
    assert sorted(f["model"] for f in reporter.failed_list) == ["a.yml", "b.yml"]


def test_run_status():
    assert RunResults(total=2, successful=2, failed=0).status == "success"
    assert RunResults(total=2, successful=1, failed=1).status == "failed"
    assert RunResults(total=0).status == "no_models"


# ---------------------------------------------------------------------------
# parallel_runner: the default worker count fits the host
# ---------------------------------------------------------------------------


def test_default_workers_fit_a_small_host(monkeypatch):
    from digitalmodel.solvers.orcaflex import parallel_runner as pr

    monkeypatch.setattr(pr.os, "cpu_count", lambda: 4)
    assert pr.DEFAULT_MAX_WORKERS == 57
    assert pr.resolve_workers(None, n_cases=10) == 4
    assert pr.resolve_workers(None, n_cases=2) == 2
    with pytest.raises(ValueError):
        pr.resolve_workers(8, n_cases=10)  # an explicit request above the cores still fails


# ---------------------------------------------------------------------------
# Importing or constructing the parallel modules leaves global state alone
# ---------------------------------------------------------------------------


@pytest.mark.parametrize("module_name", [
    "digitalmodel.solvers.orcaflex.orcaflex_optimized_parallel",
    "digitalmodel.solvers.orcaflex.orcaflex_optimized_parallel_v2",
    "digitalmodel.solvers.orcaflex.orcaflex_parallel_analysis",
])
def test_parallel_modules_do_not_configure_root_logging(module_name, monkeypatch):
    calls = []
    monkeypatch.setattr(logging, "basicConfig", lambda *a, **k: calls.append((a, k)))
    sys.modules.pop(module_name, None)
    try:
        importlib.import_module(module_name)
    except ImportError as exc:  # optional dependency missing on this host
        pytest.skip(f"{module_name} needs an optional dependency: {exc}")
    assert calls == []


@pytest.mark.parametrize("module_name, class_name", [
    ("digitalmodel.solvers.orcaflex.orcaflex_optimized_parallel", "OrcaFlexOptimizedParallelAnalysis"),
    ("digitalmodel.solvers.orcaflex.orcaflex_optimized_parallel_v2", "OrcaFlexOptimizedParallelAnalysis"),
    ("digitalmodel.solvers.orcaflex.orcaflex_parallel_analysis", "OrcaFlexParallelAnalysis"),
])
def test_parallel_classes_do_not_set_the_global_start_method(module_name, class_name, monkeypatch):
    try:
        module = importlib.import_module(module_name)
    except ImportError as exc:
        pytest.skip(f"{module_name} needs an optional dependency: {exc}")
    calls = []
    monkeypatch.setattr(module.os, "name", "nt")
    monkeypatch.setattr(multiprocessing, "set_start_method", lambda *a, **k: calls.append(a))
    getattr(module, class_name)(num_threads=1, use_processes=True)
    assert calls == []


def test_config_selection(tmp_path, monkeypatch):
    config = tmp_path / "batch.yaml"
    config.write_text("processing: {pattern: 'storm*.yml', recursive: true}")
    runner = Mock()
    runner.return_value.run.return_value = Mock(failed=0, successful=1)
    monkeypatch.setattr(universal_cli, "UniversalOrcaFlexRunner", runner)
    monkeypatch.setattr(universal_cli, "StatusReporter", Mock())
    result = CliRunner().invoke(universal_cli.main, ["-c", str(config)])
    assert result.exit_code == 0, result.output
    options = runner.return_value.run.call_args.kwargs
    assert all(options[k] is None for k in ("pattern", "recursive", "parallel"))
    assert runner.call_args.kwargs["max_workers"] is None


def test_storm_discovery(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    (tmp_path / "extreme").mkdir()
    for name in ("calm.yml", "extreme/storm01.yml"):
        (tmp_path / name).write_text("General: {StageDuration: [10, 100]}", encoding="utf-8")
    Path("batch.yaml").write_text("processing: {pattern: 'storm*.yml', recursive: true}", encoding="utf-8")
    result = CliRunner().invoke(universal_cli.main, ["--mock", "-c", "batch.yaml", "--report", "out.json"])
    assert result.exit_code == 0, result.output
    report = Path("out.json").read_text(encoding="utf-8")
    assert "storm01" in report and "calm" not in report


def test_inline_document(tmp_path):
    path = tmp_path / "model.yml"
    path.write_text("--- {General: {StageDuration: [10, 300]}}\n")
    data, header = orcaflex_load(path)
    assert data == {"General": {"StageDuration": [10, 300]}}
    orcaflex_dump(data, path, "\n".join(header))
    assert orcaflex_load(path)[0] == data


def test_yaml12_decimal_duration(tmp_path):
    path = tmp_path / "model.yml"
    path.write_text("%YAML 1.2\n---\nGeneral: {StageDuration: [010, 060]}\n")
    assert orcaflex_load(path)[0]["General"]["StageDuration"] == [10, 60]


def test_yaml12_round_trip_keeps_numeric_looking_names(tmp_path):
    path = tmp_path / "model.yml"
    path.write_text('%YAML 1.2\n---\nLines: [{Name: "008"}, {Name: "8"}, {Name: "1:30"}]\n')
    data, header = orcaflex_load(path)
    names = ["008", "8", "1:30"]
    assert [line["Name"] for line in data["Lines"]] == names
    for _ in range(2):                                  # a second save must not drift
        orcaflex_dump(data, path, "\n".join(header))
        data, header = orcaflex_load(path)
        assert [line["Name"] for line in data["Lines"]] == names


def test_yaml12_round_trip_keeps_numbers(tmp_path):
    path = tmp_path / "model.yml"
    values = {"a": 8, "b": -3, "c": 2.5, "d": 1e300, "e": float("inf"), "f": True, "g": None}
    orcaflex_dump({"General": values}, path, "%YAML 1.2")
    assert orcaflex_load(path)[0]["General"] == values


@pytest.mark.parametrize("token", ["12:00:00.0", "190:20:30", "1_000.5"])
def test_yaml12_time_only_token_is_text(tmp_path, token):
    path = tmp_path / "model.yml"
    path.write_text(f"%YAML 1.2\n---\nGeneral: {{StageDuration: [10, {token}]}}\n")
    assert orcaflex_load(path)[0]["General"]["StageDuration"] == [10, token]


@pytest.mark.parametrize("token, value", [("1.5", 1.5), ("-.5e3", -500.0), (".inf", float("inf")),
                                          ("1e3", 1000.0), ("+2.", 2.0)])
def test_yaml12_floats(tmp_path, token, value):
    path = tmp_path / "model.yml"
    path.write_text(f"%YAML 1.2\n---\nx: {token}\n")
    assert orcaflex_load(path)[0]["x"] == value
