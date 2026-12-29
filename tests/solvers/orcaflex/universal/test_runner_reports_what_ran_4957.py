"""#4957, second part: the runner and the model wrapper run the stages and
settings that were asked for, and report what the model holds.

No licensed solver is used; OrcFxAPI is replaced by stand-in objects.
"""

from __future__ import annotations

import sys
from pathlib import Path
from types import SimpleNamespace

import pytest

from digitalmodel.solvers.orcaflex.core import model_interface
from digitalmodel.solvers.orcaflex.core.configuration import OrcaFlexConfig
from digitalmodel.solvers.orcaflex.core.exceptions import ModelError
from digitalmodel.solvers.orcaflex.core.model_interface import OrcaFlexModelWrapper
from digitalmodel.solvers.orcaflex.simulation_stages import set_main_stage_duration
from digitalmodel.solvers.orcaflex.universal.batch_processor import solve_model
from digitalmodel.solvers.orcaflex.universal.status_reporter import StatusReporter
from digitalmodel.solvers.orcaflex.universal.universal_runner import UniversalOrcaFlexRunner

MODEL_TEXT = "General:\n  StageDuration: [10, 100]\nEnvironment:\n  WaterDepth: 100\n"


class _Model:
    stages = [10.0, 100.0]
    made: list = []

    def __init__(self, path=None, threadCount=None):
        self.calls = []
        self.state = SimpleNamespace(name="Reset")
        self.general = SimpleNamespace(
            StageDuration=list(self.stages), StaticsTolerance=1e-6,
            StaticsMaxIterations=400, InnerTimeStep=0.01)
        _Model.made.append(self)

    def __getitem__(self, name):
        assert name == "General"
        return self.general

    def LoadData(self, path):
        self.calls.append("load")

    def CalculateStatics(self):
        self.calls.append("statics")
        self.state = SimpleNamespace(name="InStaticState")

    simulationComplete = True

    def RunSimulation(self):
        self.calls.append("dynamics")
        self.state = SimpleNamespace(name="SimulationStopped")

    def SaveSimulation(self, path):
        Path(path).write_text("sim", encoding="utf-8")


@pytest.fixture
def api(monkeypatch):
    _Model.made = []
    monkeypatch.setattr(_Model, "stages", [10.0, 100.0])
    binding = SimpleNamespace(Model=_Model)
    monkeypatch.setitem(sys.modules, "OrcFxAPI", binding)
    monkeypatch.setattr(model_interface, "OrcFxAPI", binding)
    monkeypatch.setattr(model_interface, "ORCAFXAPI_AVAILABLE", True, raising=False)
    monkeypatch.setattr(model_interface, "ORCFXAPI_AVAILABLE", True)
    monkeypatch.delenv("ORCAFLEX_FORCE_MOCK", raising=False)
    monkeypatch.delenv("ORCAFLEX_SKIP_REAL", raising=False)
    return _Model


def _file(folder, name="a.yml"):
    folder.mkdir(parents=True, exist_ok=True)
    path = folder / name
    path.write_text(MODEL_TEXT, encoding="utf-8")
    return path


# --- which stage is run, and for how long ---------------------------------


def test_duration_goes_to_the_main_stage(api, tmp_path):
    result = solve_model(_file(tmp_path), tmp_path, "dynamic", simulation_time=50.0)
    assert result["success"], result["error"]
    assert api.made[0].general.StageDuration == [10.0, 50.0]
    assert result["stage_durations"] == [10.0, 50.0]


@pytest.mark.parametrize("stages", [[100.0], [10.0, 50.0, 60.0]])
def test_one_duration_for_other_stage_counts_is_refused(api, monkeypatch, tmp_path, stages):
    monkeypatch.setattr(_Model, "stages", stages)
    result = solve_model(_file(tmp_path), tmp_path, "dynamic", simulation_time=50.0)
    assert not result["success"] and f"{len(stages)} stage(s)" in result["error"]
    assert api.made[0].calls == [] and not (tmp_path / "a.sim").exists()


@pytest.mark.parametrize("seconds", [0, -5.0, float("nan"), float("inf"), "100", True])
def test_bad_duration_is_refused(seconds):
    general = SimpleNamespace(StageDuration=[10.0, 100.0])
    with pytest.raises(ValueError, match="positive number"):
        set_main_stage_duration(general, seconds)
    assert general.StageDuration == [10.0, 100.0]


def test_duration_the_model_does_not_take_is_an_error():
    class Fixed(list):
        def __setitem__(self, index, value):
            pass

    with pytest.raises(ValueError, match="after 50.0 s was written"):
        set_main_stage_duration(SimpleNamespace(StageDuration=Fixed([10.0, 100.0])), 50.0)


def test_dynamic_run_without_a_duration_runs_the_models_own_stages(api, tmp_path):
    runner = UniversalOrcaFlexRunner(base_dir=tmp_path)
    out = runner.run(models=[_file(tmp_path)], analysis_type="dynamic")
    assert out.results[0]["stage_durations"] == [10.0, 100.0]


# --- configuration file ----------------------------------------------------


def _config(tmp_path, text):
    path = tmp_path / "batch.cfg"
    path.write_text(text, encoding="utf-8")
    return path


def test_analysis_type_in_the_configuration_file_is_used(api, tmp_path):
    _file(tmp_path / "models" / "sub")
    config = _config(tmp_path, (
        "processing:\n  analysis_type: dynamic\n  simulation_time: 30\n  recursive: true\n"
        f"  parallel: false\n  max_workers: 3\n  input_directory: '{tmp_path / 'models'}'\n"))
    runner = UniversalOrcaFlexRunner(base_dir=tmp_path)
    out = runner.run(config_file=config)
    assert api.made[0].calls == ["dynamics"]
    assert out.results[0]["stage_durations"] == [10.0, 30.0]
    assert runner.batch_processor.max_workers == 3


def test_argument_overrides_the_configuration_file(api, tmp_path):
    config = _config(tmp_path, "processing:\n  analysis_type: dynamic\n")
    UniversalOrcaFlexRunner(base_dir=tmp_path).run(
        config_file=config, models=[_file(tmp_path)], analysis_type="static")
    assert api.made[0].calls == ["statics"]


def test_unknown_configuration_setting_is_refused(api, tmp_path):
    config = _config(tmp_path, "processing:\n  analysistype: dynamic\n")
    with pytest.raises(ValueError, match="analysistype"):
        UniversalOrcaFlexRunner(base_dir=tmp_path).run(config_file=config, models=[_file(tmp_path)])
    assert api.made == []


# --- nothing is hidden -----------------------------------------------------


@pytest.mark.parametrize("parallel", [True, False])
def test_second_model_with_the_same_output_is_failed(api, tmp_path, parallel):
    models = [_file(tmp_path / "x"), _file(tmp_path / "y"), _file(tmp_path / "x", "b.yml")]
    reporter = StatusReporter(enable_colors=False)
    out = UniversalOrcaFlexRunner(base_dir=tmp_path).run(
        models=models, output_directory=tmp_path / "sim", parallel=parallel,
        status_reporter=reporter)
    assert (out.total, out.successful, out.failed, out.status) == (3, 2, 1, "failed")
    assert "also the output of" in out.error_details[0]["error"]
    summary = reporter.generate_report()["execution_summary"]
    assert (summary["total_models"], summary["failed"]) == (3, 1)


def test_saved_report_lists_files_that_were_not_run(api, tmp_path, capsys):
    _file(tmp_path, "good.yml")
    _file(tmp_path, "good_old.yml")
    reporter = StatusReporter(enable_colors=False)
    UniversalOrcaFlexRunner(base_dir=tmp_path).run(status_reporter=reporter)
    excluded = reporter.generate_report()["excluded_models"]
    assert [Path(e["model"]).name for e in excluded] == ["good_old.yml"]
    reporter.display_summary()
    assert "Not Run: 1" in capsys.readouterr().out


def test_report_lists_exclusions_when_no_model_is_left(api, tmp_path):
    _file(tmp_path, "only_old.yml")
    reporter = StatusReporter(enable_colors=False)
    out = UniversalOrcaFlexRunner(base_dir=tmp_path).run(status_reporter=reporter)
    assert out.status == "no_models"
    assert len(reporter.generate_report()["excluded_models"]) == 1


# --- model wrapper -----------------------------------------------------------


def _wrapper(tmp_path, config=None):
    wrapper = OrcaFlexModelWrapper(config=config)
    wrapper.load_file(_file(tmp_path))
    return wrapper, wrapper.model.general


def test_statics_settings_are_applied_and_read_back(api, tmp_path):
    wrapper, general = _wrapper(tmp_path)
    result = wrapper.run_static_analysis(tolerance=1e-4, max_iterations=900)
    assert (general.StaticsTolerance, general.StaticsMaxIterations) == (1e-4, 900)
    assert (result["tolerance"], result["max_iterations"]) == (1e-4, 900)
    assert result["iterations"] is None and "not evaluated" in result["iterations_reason"]


def test_statics_without_settings_reports_the_models_own(api, tmp_path):
    wrapper, general = _wrapper(tmp_path)
    result = wrapper.run_static_analysis()
    assert (general.StaticsTolerance, general.StaticsMaxIterations) == (1e-6, 400)
    assert (result["tolerance"], result["max_iterations"]) == (1e-6, 400)


def test_configured_statics_setting_is_applied(api, tmp_path):
    config = OrcaFlexConfig(analysis={"static": {"max_iterations": 250}})
    wrapper, general = _wrapper(tmp_path, config)
    wrapper.run_static_analysis()
    assert (general.StaticsTolerance, general.StaticsMaxIterations) == (1e-6, 250)


def test_dynamic_wrapper_keeps_the_build_up_stage(api, tmp_path):
    wrapper, general = _wrapper(tmp_path)
    result = wrapper.run_dynamic_simulation(duration=40.0)
    assert general.StageDuration == [10.0, 40.0] and general.InnerTimeStep == 0.01
    assert result["duration"] == 40.0 and result["stage_durations"] == [10.0, 40.0]


def test_dynamic_wrapper_refuses_an_ambiguous_duration(api, monkeypatch, tmp_path):
    monkeypatch.setattr(_Model, "stages", [10.0, 20.0, 30.0])
    wrapper, _ = _wrapper(tmp_path)
    with pytest.raises(ModelError):
        wrapper.run_dynamic_simulation(duration=40.0)
    assert "dynamics" not in wrapper.model.calls


def test_mock_statics_does_not_claim_convergence(tmp_path):
    wrapper = OrcaFlexModelWrapper(use_mock=True)
    wrapper.load_file(_file(tmp_path))
    result = wrapper.run_static_analysis()
    assert result["mock"] is True
    assert result["converged"] is None and result["iterations"] is None



def test_paused_run_is_not_saved(api, monkeypatch, tmp_path):
    monkeypatch.setattr(api, "simulationComplete", False, raising=False)
    result = solve_model(_file(tmp_path), tmp_path, "dynamic", simulation_time=120)
    assert not result["success"]
    assert not (tmp_path / "a.sim").exists()


def _cli(monkeypatch, tmp_path, *args):
    from digitalmodel.solvers.orcaflex.universal.__main__ import main

    monkeypatch.chdir(tmp_path)
    monkeypatch.setattr(sys, "argv", ["universal", *args])
    return main()


def test_keyword_mock_preserves_result(api, tmp_path, monkeypatch):
    _file(tmp_path)
    result = _file(tmp_path / "sim", "a.sim")
    assert _cli(monkeypatch, tmp_path, "mock=true", "models=a.yml") == 0
    assert not api.made and result.read_text() == MODEL_TEXT
    assert _cli(monkeypatch, tmp_path, "mock=maybe", "models=a.yml") != 0
    assert _cli(monkeypatch, tmp_path, "mock=true", "mock=false", "models=a.yml") != 0
    assert not api.made


def test_direct_collision(api, tmp_path):
    from digitalmodel.solvers.orcaflex.universal.batch_processor import BatchProcessor

    models = [_file(tmp_path / name) for name in ("north", "south")]
    results = BatchProcessor(max_workers=1).process_batch(models, tmp_path)
    assert len(results) == 2 and sum(r["success"] for r in results) == 1
    assert len(api.made) == 1


def test_pattern_does_not_fall_back_to_all(api, tmp_path, monkeypatch):
    _file(tmp_path)
    assert _cli(monkeypatch, tmp_path, "--pattern", "Z*.yml") == 1
    assert _cli(monkeypatch, tmp_path, "--patern", "Z*.yml") != 0
    assert not api.made


def test_limit_before_solving(api, tmp_path, monkeypatch):
    files = [_file(tmp_path, f"{x}.yml").name for x in "ABCD"]
    assert _cli(monkeypatch, tmp_path, "--test", "models=" + ",".join(files)) == 0
    assert len(api.made) == 3 and not (tmp_path / "sim/D.sim").exists()


def test_literal_parentheses(api, tmp_path):
    _file(tmp_path, "Case 1.yml")
    _file(tmp_path, "Case (1).yml")
    out = UniversalOrcaFlexRunner(base_dir=tmp_path).run(pattern="Case (1).yml")
    assert [r["model"] for r in out.results] == ["Case (1).yml"]


def test_reporter_reuse(api, tmp_path):
    from digitalmodel.solvers.orcaflex.universal.batch_processor import BatchProcessor

    reporter = StatusReporter()
    processor = BatchProcessor(max_workers=1)
    models = [_file(tmp_path)]
    processor.process_batch(models, tmp_path, status_reporter=reporter)
    processor.process_batch(models, tmp_path, status_reporter=reporter,
                            processor_func=lambda *a, **kw: {"success": False, "error": "unstable"})
    out = reporter.generate_report()
    assert out["execution_summary"]["success_rate"] == 0
    assert out["output_files"]["files"] == []


@pytest.mark.parametrize("report", ["a.yml", "sim/a.sim"])
def test_report_collision(api, tmp_path, monkeypatch, report):
    model = _file(tmp_path)
    result = _file(tmp_path / "sim", "a.sim")
    assert _cli(monkeypatch, tmp_path, "--mock", "models=a.yml", "--report", report) != 0
    assert model.read_text() == result.read_text() == MODEL_TEXT


@pytest.mark.parametrize("report", ["a.yml", "sim/b.sim"])
def test_report_never_overwrites_an_unselected_model(api, tmp_path, monkeypatch, report):
    # #9060 r2 point 1: discovery finds nothing, the model must still survive.
    model = _file(tmp_path)
    result = _file(tmp_path / "sim", "b.sim")
    assert _cli(monkeypatch, tmp_path, "--mock", "--pattern", "Z*.yml", "--report", report) != 0
    assert model.read_text() == result.read_text() == MODEL_TEXT


def test_literal_name_is_still_searched_recursively(api, tmp_path):
    # #9060 r2 point 2: a.yml at the top must not hide sub/a.yml.
    _file(tmp_path)
    _file(tmp_path / "sub")
    out = UniversalOrcaFlexRunner(base_dir=tmp_path).run(pattern="a.yml", recursive=True)
    assert out.total == 2
    assert sum(r["success"] for r in out.results) == 1


def test_literal_name_only_in_a_subfolder(api, tmp_path):
    _file(tmp_path / "sub", "Case (1).yml")
    _file(tmp_path / "sub", "Case 1.yml")
    out = UniversalOrcaFlexRunner(base_dir=tmp_path).run(pattern="Case (1).yml", recursive=True)
    assert [r["model"] for r in out.results] == ["Case (1).yml"]


def test_literal_name_uses_windows_case_rule(api, tmp_path, monkeypatch):
    # #9060 r3 point 1: on Windows a.yml and sub/A.yml are the same name.
    import ntpath

    from digitalmodel.solvers.orcaflex.universal import model_discovery

    monkeypatch.setattr(model_discovery, "_normcase", ntpath.normcase)
    _file(tmp_path)
    _file(tmp_path / "sub", "A.yml")
    out = UniversalOrcaFlexRunner(base_dir=tmp_path).run(pattern="a.yml", recursive=True)
    assert out.total == 2
    assert sum(r["success"] for r in out.results) == 1
