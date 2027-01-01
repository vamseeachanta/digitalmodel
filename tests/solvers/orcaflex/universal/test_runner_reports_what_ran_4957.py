"""#4957, second part: the runner and the model wrapper run the stages and
settings that were asked for, and report what the model holds.

No licensed solver is used; OrcFxAPI is replaced by stand-in objects.
"""

from __future__ import annotations

import sys
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pytest
from pydantic import ValidationError

from digitalmodel.solvers.orcaflex.core import model_interface
from digitalmodel.solvers.orcaflex.core.base_classes import BaseAnalyzer, BaseProcessor, BaseWorkflow
from digitalmodel.solvers.orcaflex.core.configuration import OrcaFlexConfig
from digitalmodel.solvers.orcaflex.core.exceptions import ModelError
from digitalmodel.solvers.orcaflex.core.model_interface import OrcaFlexModelWrapper
from digitalmodel.solvers.orcaflex.simulation_stages import set_main_stage_duration
from digitalmodel.solvers.orcaflex.universal.batch_processor import solve_model
from digitalmodel.solvers.orcaflex.universal.status_reporter import StatusReporter
from digitalmodel.solvers.orcaflex.universal.universal_runner import UniversalOrcaFlexRunner

MODEL_TEXT = "General:\n  StageDuration: [10, 100]\nEnvironment:\n  WaterDepth: 100\n"


class _Model:
    simulationComplete = True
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



def test_explicit_mock_flag_is_boolean():
    with pytest.raises(ValueError, match="mock_mode"):
        UniversalOrcaFlexRunner(mock_mode="false")


@pytest.mark.parametrize("configured", [False, True])
def test_empty_selection_cannot_overwrite_results(api, tmp_path, configured):
    path = _file(tmp_path)
    cfg = _config(tmp_path, f"processing:\n  models: ['{path}']\n") if configured else None
    out = UniversalOrcaFlexRunner(tmp_path).run(models=[], config_file=cfg)
    assert out.total == 0 and not api.made


def test_false_analysis_is_not_statics(api, tmp_path):
    with pytest.raises(ValueError, match="analysis_type"):
        UniversalOrcaFlexRunner(tmp_path).run(
            models=[_file(tmp_path)], analysis_type=False, simulation_time=120)
    assert not api.made


def test_merge_preserves_model_settings(api, tmp_path):
    wrapper, general = _wrapper(tmp_path, OrcaFlexConfig().merge(OrcaFlexConfig(name="renamed")))
    wrapper.run_static_analysis()
    wrapper.run_dynamic_simulation()
    assert (general.StageDuration, general.InnerTimeStep, general.StaticsMaxIterations) == (
        [10, 100], .01, 400)


def test_paused_is_incomplete(api, tmp_path):
    wrapper, general = _wrapper(tmp_path)
    general.StageDuration = [10, 600]
    wrapper.model.simulationComplete = False
    wrapper.model.simulationTimeStatus = SimpleNamespace(CurrentTime=120)
    with pytest.raises(ModelError):
        wrapper.run_dynamic_simulation()
    assert wrapper.state != model_interface.ModelState.DYNAMIC_COMPLETE
    assert wrapper.progress.percent_complete == pytest.approx(20)


@pytest.mark.parametrize("override", [None, 900])
def test_no_build_up(api, tmp_path, override):
    wrapper, general = _wrapper(tmp_path)
    general.FirstStage = 1
    general.StartTime = 0
    general.RampFinishTime = 0
    general.StageDuration = [300, 600]
    if override:
        with pytest.raises(ModelError):
            wrapper.run_dynamic_simulation(duration=override)
        assert general.StageDuration == [300, 600]
    else:
        assert wrapper.run_dynamic_simulation()["duration"] == 900


def test_load_completed_history(api, monkeypatch, tmp_path):
    def load(model, path):
        model.state = SimpleNamespace(name="SimulationStopped")
        model.simulationComplete = True

    monkeypatch.setattr(api, "LoadSimulation", load, raising=False)
    monkeypatch.setattr(api, "__getitem__", lambda self, name: SimpleNamespace(TimeHistory=lambda var: [5]))
    wrapper = OrcaFlexModelWrapper()
    wrapper.load_file(_file(tmp_path, "run.sim"))
    assert wrapper.extract_results("Buoy", "X") == [5]


@pytest.mark.parametrize("suffix", [".sim", ".dat"])
def test_protect_save(api, monkeypatch, tmp_path, suffix):
    from digitalmodel.solvers.orcaflex.core.exceptions import FileError

    monkeypatch.setattr(api, "SaveData", api.SaveSimulation, raising=False)
    wrapper, _ = _wrapper(tmp_path)
    path = tmp_path / ("run" + suffix)
    path.write_text("original")
    with pytest.raises(FileError):
        wrapper.save_simulation(path)
    assert path.read_text() == "original"


def test_text_mock_flag(api):
    with pytest.raises(ValueError):
        OrcaFlexModelWrapper(use_mock="False")


def test_mock_history_refused(tmp_path):
    wrapper = OrcaFlexModelWrapper(use_mock=True)
    wrapper.load_file(_file(tmp_path))
    with pytest.raises(ModelError):
        wrapper.model["MissingLine"].TimeHistory("Effective Tension")


class Tension(BaseAnalyzer):
    def __init__(self, peak):
        super().__init__()
        self.peak = peak

    def analyze(self, model):
        return {"peak_kN": self.peak, "model": model}


class Limit(BaseProcessor):
    def process(self, data):
        return "FAIL" if data["peak_kN"] > 100 else "PASS"


def test_remove_and_append():
    workflow = BaseWorkflow()
    workflow.add_step(Tension(70))
    workflow.add_step(Tension(120))
    workflow.remove_step("Tension_0")
    workflow.add_step(Tension(80))
    assert [row["peak_kN"] for row in workflow.execute().values()] == [120, 80]


def test_processor_registration():
    workflow = BaseWorkflow()
    workflow.add_step(Limit())
    assert workflow.get_status()["total_steps"] == 1


def test_model_and_results():
    workflow = BaseWorkflow(model="case")
    workflow.add_step(Tension(120))
    workflow.add_step(Limit())
    result = workflow.execute()
    assert result["Tension_0"]["model"] == "case"
    assert result["Limit_1"] == "FAIL"


def test_nested_edits(tmp_path):
    config = OrcaFlexConfig()
    config.analysis.dynamic.duration = 10800
    config.analysis.dynamic.time_step = .02
    config.analysis.static.max_iterations = 850
    path = tmp_path / "a.yml"
    config.to_yaml(path)
    analysis = OrcaFlexConfig.from_yaml(path).analysis
    assert (analysis.dynamic.duration, analysis.dynamic.time_step, analysis.static.max_iterations) == (
        10800, .02, 850)


@pytest.mark.parametrize("section,field,value", [
    ("static", "max_iterations", True), ("static", "tolerance", True),
    ("dynamic", "time_step", True), ("dynamic", "duration", True),
    ("dynamic", "duration", float("inf")), ("dynamic", "time_step", float("inf")),
    ("iteration", "target_value", float("nan")),
])
def test_invalid_setting(section, field, value):
    with pytest.raises(ValidationError):
        OrcaFlexConfig(analysis={section: {"enabled": True, field: value}})


def test_path_reload(tmp_path):
    path = tmp_path / "config.yml"
    OrcaFlexConfig(file_management={"input_directory": "models"}).to_yaml(path)
    assert OrcaFlexConfig.from_yaml(path).file_management.input_directory == Path("models")


def _edited_collections():
    from digitalmodel.solvers.orcaflex.core.configuration import AnalysisType

    config = OrcaFlexConfig()
    config.file_management.input_files["dat"] = ["storm.dat"]
    config.analysis.dynamic.enabled = True
    config.analysis.analysis_type.append(AnalysisType.DYNAMIC)
    return config


def _kept(config):
    return (config.file_management.input_files, list(config.analysis.analysis_type),
            config.analysis.dynamic.enabled)


def test_merge_keeps_in_place_collection_edits():
    merged = _edited_collections().merge(OrcaFlexConfig(name="renamed"))
    assert merged.name == "renamed"
    assert _kept(merged) == ({"dat": ["storm.dat"]}, ["static", "dynamic"], True)


def test_save_keeps_in_place_collection_edits(tmp_path):
    path = tmp_path / "a.yml"
    _edited_collections().to_yaml(path)
    assert _kept(OrcaFlexConfig.from_yaml(path)) == ({"dat": ["storm.dat"]}, ["static", "dynamic"], True)


def test_untouched_defaults_are_not_written(tmp_path):
    path = tmp_path / "a.yml"
    OrcaFlexConfig(name="renamed").to_yaml(path)
    import yaml
    assert yaml.safe_load(path.read_text(encoding="utf-8")) == {"name": "renamed"}


def _ramped(tmp_path, **times):
    wrapper, general = _wrapper(tmp_path)
    general.FirstStage = 1
    general.StageDuration = [300, 600]
    for name, value in times.items():
        setattr(general, name, value)
    return wrapper, general


RAMP = dict(StartTime=-300, RampStartTime=-300, RampFinishTime=0)


def test_stage_labelled_one_can_be_build_up(api, tmp_path):
    wrapper, _ = _ramped(tmp_path, **RAMP)
    assert wrapper.run_dynamic_simulation()["duration"] == 600


def test_override_main_stage_after_build_up_labelled_one(api, tmp_path):
    wrapper, general = _ramped(tmp_path, **RAMP)
    assert wrapper.run_dynamic_simulation(duration=900)["duration"] == 900
    assert general.StageDuration == [300, 900]


@pytest.mark.parametrize("times, expected", [
    ({}, True),                                            # every time left at '~'
    (dict(StartTime=-1e308, RampFinishTime=1e308), True),   # native '~' sentinel
    (dict(StartTime=0, RampFinishTime=0), False),          # ramp of zero length
    (dict(RampStartTime=-300, RampFinishTime=-300), False),
    (dict(StartTime=-300, RampStartTime=1e308, RampFinishTime=0), True),
])
def test_build_up_follows_effective_ramp(times, expected):
    from digitalmodel.solvers.orcaflex.simulation_stages import has_build_up

    general = SimpleNamespace(FirstStage=1, StageDuration=[300, 600], **times)
    assert has_build_up(general) is expected


@pytest.mark.parametrize("name", ["StartTime", "RampStartTime", "RampFinishTime"])
@pytest.mark.parametrize("value", [None, float("nan"), float("inf"), True, np.bool_(False), "0",
                                   np.timedelta64(5, "s"), 1j, np.datetime64("2026-01-01")])
def test_unusable_ramp_time_is_refused(name, value):
    from digitalmodel.solvers.orcaflex.simulation_stages import has_build_up

    with pytest.raises((TypeError, ValueError)):
        has_build_up(SimpleNamespace(StageDuration=[300, 600], **{name: value}))


@pytest.mark.parametrize("stages", [[0, 600], [float("nan"), 600], [True, 600], ["300", 600]])
def test_unusable_stage_duration_is_refused(stages):
    from digitalmodel.solvers.orcaflex.simulation_stages import has_build_up

    with pytest.raises((TypeError, ValueError)):
        has_build_up(SimpleNamespace(StageDuration=stages))


def test_numpy_integer_ramp_times_are_accepted():
    from digitalmodel.solvers.orcaflex.simulation_stages import has_build_up

    general = SimpleNamespace(StageDuration=[np.int32(300), np.int64(600)],
                              RampStartTime=np.int32(-300), RampFinishTime=np.int32(0))
    assert has_build_up(general) is True


# --- round 3: the ramp is checked against the simulation interval ----------

DONE_BEFORE_START = dict(StartTime=0, RampStartTime=-300, RampFinishTime=-10)


def test_ramp_finished_before_start_is_no_build_up(api, tmp_path):
    wrapper, _ = _ramped(tmp_path, **DONE_BEFORE_START)
    assert wrapper.run_dynamic_simulation()["duration"] == 900


def test_ramp_finished_before_start_refuses_override(api, tmp_path):
    wrapper, general = _ramped(tmp_path, **DONE_BEFORE_START)
    with pytest.raises(ModelError):
        wrapper.run_dynamic_simulation(duration=900)
    assert general.StageDuration == [300, 600]
    assert "dynamics" not in wrapper.model.calls


@pytest.mark.parametrize("times, expected", [
    (DONE_BEFORE_START, False),
    (dict(StartTime=0, RampStartTime=-300, RampFinishTime=0), False),   # ends at the start
    (dict(StartTime=0, RampStartTime=-300, RampFinishTime=10), True),   # 10 s inside stage 1
    (dict(StartTime=0, RampStartTime=300, RampFinishTime=400), False),  # after the first stage
    (dict(StartTime=0, RampStartTime=290, RampFinishTime=400), True),   # begins inside it
    (dict(StartTime=0, RampStartTime=100, RampFinishTime=0), False),    # ramp-down
])
def test_build_up_lies_inside_the_first_stage(times, expected):
    from digitalmodel.solvers.orcaflex.simulation_stages import has_build_up

    assert has_build_up(SimpleNamespace(StageDuration=[300, 600], **times)) is expected


@pytest.mark.parametrize("times", [{}, dict(StartTime=0, RampStartTime=0),
                                   dict(StartTime=0, RampStartTime=0, RampFinishTime=1e308)])
def test_restart_with_default_time_is_refused(times):
    from digitalmodel.solvers.orcaflex.simulation_stages import has_build_up

    with pytest.raises(ValueError, match="restart"):
        has_build_up(SimpleNamespace(StageDuration=[300, 600], **times), restart=True)


def test_restart_with_explicit_times_is_read():
    from digitalmodel.solvers.orcaflex.simulation_stages import has_build_up

    general = SimpleNamespace(StageDuration=[300, 600], StartTime=900,
                              RampStartTime=900, RampFinishTime=1200)
    assert has_build_up(general, restart=True) is True


@pytest.mark.parametrize("flag", [1, "yes", np.bool_(True), None])
def test_restart_flag_must_be_a_bool(flag):
    from digitalmodel.solvers.orcaflex.simulation_stages import has_build_up

    with pytest.raises(TypeError):
        has_build_up(SimpleNamespace(StageDuration=[300, 600]), restart=flag)


@pytest.mark.parametrize("key, encoding", [
    ("RestartingFrom", "utf-8"),
    ("RestartingFrom", "utf-8-sig"),
    ('"RestartingFrom"', "utf-8"),
])
def test_restart_model_with_default_ramp_refuses_override(api, tmp_path, key, encoding):
    path = tmp_path / "child.yml"
    path.write_text(f"{key}: parent.yml\n" + MODEL_TEXT, encoding=encoding)
    wrapper = OrcaFlexModelWrapper()
    wrapper.load_file(path)
    with pytest.raises(ModelError):
        wrapper.run_dynamic_simulation(duration=40.0)
    assert wrapper.model.general.StageDuration == [10.0, 100.0]


@pytest.mark.parametrize("key, encoding", [
    ("RestartingFrom", "utf-8"),
    ("RestartingFrom", "utf-8-sig"),
    ('"RestartingFrom"', "utf-8"),
])
def test_batch_restart_model_with_default_ramp_refuses_override(api, tmp_path, key, encoding):
    path = tmp_path / "child.yml"
    path.write_text(f"{key}: parent.yml\n" + MODEL_TEXT, encoding=encoding)
    result = solve_model(path, tmp_path, "dynamic", simulation_time=50.0)
    assert not result["success"] and "restart" in str(result["error"]) + repr(result)
    assert api.made[0].general.StageDuration == [10.0, 100.0]
    assert not (tmp_path / "child.sim").exists()


@pytest.mark.parametrize("text, expected", [
    ("RestartingFrom: parent.sim\nGeneral: {}\n", True),
    ("General: {}\nRestartingFrom: parent.sim\n", True),
    ("General:\n  RestartingFrom: x\n", False),          # not a top-level key
    ("# RestartingFrom: parent.sim\nGeneral: {}\n", False),
])
def test_declares_restart(tmp_path, text, expected):
    from digitalmodel.solvers.orcaflex.simulation_stages import declares_restart

    path = tmp_path / "m.yml"
    path.write_text(text, encoding="utf-8")
    assert declares_restart(path) is expected
    assert declares_restart(tmp_path / "m.dat") is False and declares_restart(None) is False
