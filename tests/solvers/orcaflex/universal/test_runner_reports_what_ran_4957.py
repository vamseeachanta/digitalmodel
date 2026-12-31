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


@pytest.mark.parametrize("key, encoding", [
    ("RestartingFrom", "utf-8-sig"),
    ("'RestartingFrom'", "utf-8"),
    ('"RestartingFrom"', "utf-8"),
])
@pytest.mark.parametrize("route", ["wrapper", "batch"])
def test_restart_spelling_cannot_enable_a_duration_override(api, tmp_path, key, encoding, route):
    path = tmp_path / "child.yml"
    path.write_text(f"{key}: parent.yml\n" + MODEL_TEXT, encoding=encoding)
    if route == "wrapper":
        wrapper = OrcaFlexModelWrapper()
        wrapper.load_file(path)
        with pytest.raises(ModelError, match="restart"):
            wrapper.run_dynamic_simulation(duration=40.0)
    else:
        result = solve_model(path, tmp_path, "dynamic", simulation_time=50.0)
        assert not result["success"] and "restart" in result["error"]
    assert api.made[-1].general.StageDuration == [10, 100]
    assert not (tmp_path / "child.sim").exists()


def test_nested_restart_key_does_not_block_duration_override(api, tmp_path):
    path = tmp_path / "ordinary.yml"
    path.write_text("Notes: {RestartingFrom: example}\n" + MODEL_TEXT, encoding="utf-8")
    result = solve_model(path, tmp_path, "dynamic", simulation_time=50.0)
    assert result["stage_durations"] == [10, 50]


@pytest.mark.parametrize("finish, allowed", [(910, True), (900, False)])
def test_restart_needs_explicit_build_up_in_first_stage(api, tmp_path, finish, allowed):
    path = tmp_path / "child.yml"
    path.write_text(
        "RestartingFrom: parent.yml\nGeneral:\n  StageDuration: [10, 100]\n"
        "  StartTime: 900\n  RampStartTime: 900\n"
        f"  RampFinishTime: {finish}\n", encoding="utf-8",
    )
    result = solve_model(path, tmp_path, "dynamic", simulation_time=50.0)
    assert result["success"] is allowed
    assert api.made[-1].general.StageDuration == [10, 50 if allowed else 100]


@pytest.mark.parametrize("route", ["wrapper", "batch"])
@pytest.mark.parametrize("start, ramp, finish", [
    ("900", "900", "1000"),  # The proposed run would stop at 900 + 10 + 50.
    ("0", "010", "020"),  # YAML 1.2 decimal, not the legacy 8 to 16 s.
    ("0", "000", "012"),  # The finish alone distinguishes 12 from octal 10.
])
def test_restart_build_up_cannot_extend_into_main_stage(api, tmp_path, route, start, ramp, finish):
    path = tmp_path / "restart.yml"
    path.write_text(
        "  # model\n%YAML 1.2\n---\nRestartingFrom: parent.yml\nGeneral:\n"
        f"  StartTime: {start}\n  RampStartTime: {ramp}\n  RampFinishTime: {finish}\n"
        "  StageDuration: [10, 100]\n", encoding="utf-8-sig",
    )
    if route == "wrapper":
        wrapper = OrcaFlexModelWrapper()
        wrapper.load_file(path)
        with pytest.raises(ModelError, match="restart"):
            wrapper.run_dynamic_simulation(duration=50)
    else:
        result = solve_model(path, tmp_path, "dynamic", simulation_time=50)
        assert not result["success"] and "restart" in result["error"]
    assert api.made[-1].general.StageDuration == [10, 100]
    assert "dynamics" not in api.made[-1].calls


def test_duration_checks_native_values_before_writing():
    import numpy as np

    for bad in (True, np.bool_(True), np.ma.masked, np.nan, np.inf, None, 0, -1,
                np.timedelta64(10, "s"), np.datetime64("2026-01-01"), 10j, "10", "bad"):
        for stages in ([bad, 100], [10, bad], [bad, bad]):
            general = SimpleNamespace(StageDuration=stages.copy())
            with pytest.raises(ValueError):
                set_main_stage_duration(general, 50)
            assert general.StageDuration == stages
        with pytest.raises(ValueError):
            set_main_stage_duration(SimpleNamespace(StageDuration=[10, 100]), bad)


def test_numpy_integer_seconds_apply_to_main_stage():
    import numpy as np

    general = SimpleNamespace(StageDuration=[np.int32(10), np.int32(100)])
    assert set_main_stage_duration(general, np.int32(50)) == [10, 50]


@pytest.mark.parametrize("route", ["wrapper", "batch"])
@pytest.mark.parametrize("override", [
    "---\nGeneral: {RampFinishTime: 1000}\n",
    "---\nGeneral: {rampfinishtime: 1000}\n",
    "---\ngeneral: {RAMPSTARTTIME: 911}\n",
    "---\nGENERAL: {startTIME: .nan}\n",
    "IncludeFile: update.yml\n",
    "  IncludeFile: timing.yml\n",
    "  IncludeFile: missing.yml\n",
    "---\nGeneral: {StartTime: .nan}\n",
    "---\nGeneral: {RampStartTime: null}\n",
    "---\nGeneral: {RampFinishTime*: 1000}\n",
    "---\nGeneral: {rampstarttime*: 911}\n",
    "---\nGeneral: {StartTime*: .nan}\n",
])
def test_later_restart_timing_is_checked_before_writing(api, tmp_path, route, override):
    path = tmp_path / "child.yml"
    path.write_text(
        "RestartingFrom: parent.yml\nGeneral:\n  StageDuration: [10, 100]\n"
        "  StartTime: 900\n  RampStartTime: 900\n  RampFinishTime: 910\n" + override
    )
    (tmp_path / "update.yml").write_text("General: {RampFinishTime: 1000}\n")
    (tmp_path / "timing.yml").write_text("RampFinishTime: 1000\n")
    if route == "wrapper":
        wrapper = OrcaFlexModelWrapper()
        wrapper.load_file(path)
        with pytest.raises(ModelError, match="restart"):
            wrapper.run_dynamic_simulation(duration=50)
    else:
        result = solve_model(path, tmp_path, "dynamic", simulation_time=50)
        assert not result["success"] and "restart" in result["error"]
    assert api.made[-1].general.StageDuration == [10, 100]
    assert "dynamics" not in api.made[-1].calls


def test_last_included_finish_can_complete_the_restart_ramp(api, tmp_path):
    path = tmp_path / "child.yml"
    path.write_text(
        "RestartingFrom: parent.yml\nGeneral:\n  StartTime: 900\n"
        "  RampStartTime: 900\n  RampFinishTime: 1000\n"
        "---\nGeneral:\n  IncludeFile: timing.yml\n"
    )
    (tmp_path / "timing.yml").write_text("RampFinishTime: 910\n")
    result = solve_model(path, tmp_path, "dynamic", simulation_time=50)
    assert result["success"] and result["stage_durations"] == [10, 50]


# --- round 6: includes resolve from the file that names them ----------------


def _layout(tmp_path, base_text):
    for folder in ("base", "variations", "cases"):
        (tmp_path / folder).mkdir(exist_ok=True)
    (tmp_path / "base" / "b.yml").write_text(base_text)
    (tmp_path / "variations" / "v.yml").write_text("Environment: {WaterDepth: 200}\n")
    path = tmp_path / "cases" / "case.yml"
    path.write_text("BaseFile: ../base/b.yml\nIncludeFile: ../variations/v.yml\n")
    return path


def _run(route, path, out):
    if route == "wrapper":
        wrapper = OrcaFlexModelWrapper()
        wrapper.load_file(path)
        try:
            wrapper.run_dynamic_simulation(duration=50)
        except ModelError as exc:
            return False, str(exc)
        return True, ""
    result = solve_model(path, out, "dynamic", simulation_time=50)
    return result["success"], result["error"] or ""


@pytest.mark.parametrize("route", ["wrapper", "batch"])
def test_parent_directory_includes_keep_the_duration_override(api, tmp_path, route):
    path = _layout(tmp_path, MODEL_TEXT)
    ok, error = _run(route, path, tmp_path)
    assert ok, error
    assert api.made[-1].general.StageDuration == [10, 50]


@pytest.mark.parametrize("route", ["wrapper", "batch"])
@pytest.mark.parametrize("finish, allowed", [(910, True), (1000, False)])
def test_restart_in_a_parent_directory_base_is_checked(api, tmp_path, route, finish, allowed):
    path = _layout(tmp_path, (
        "RestartingFrom: earlier.yml\nGeneral:\n  StageDuration: [10, 100]\n"
        f"  StartTime: 900\n  RampStartTime: 900\n  RampFinishTime: {finish}\n"))
    ok, error = _run(route, path, tmp_path)
    assert ok is allowed and (allowed or "restart" in error)
    assert api.made[-1].general.StageDuration == [10, 50 if allowed else 100]


@pytest.mark.parametrize("route", ["wrapper", "batch"])
def test_base_file_clears_an_earlier_restart(api, tmp_path, route):
    (tmp_path / "plain.yml").write_text(MODEL_TEXT)
    path = tmp_path / "case.yml"
    path.write_text("RestartingFrom: earlier.yml\n---\nBaseFile: plain.yml\n")
    ok, error = _run(route, path, tmp_path)
    assert ok, error
    assert api.made[-1].general.StageDuration == [10, 50]


@pytest.mark.parametrize("route", ["wrapper", "batch"])
def test_restart_after_a_general_include_list_is_checked(api, tmp_path, route):
    (tmp_path / "t.yml").write_text("StartTime: 900\nRampStartTime: 900\nRampFinishTime: 1000\n")
    path = tmp_path / "case.yml"
    path.write_text("RestartingFrom: earlier.yml\nGeneral:\n  - IncludeFile: t.yml\n")
    ok, error = _run(route, path, tmp_path)
    assert not ok and "restart" in error
    assert api.made[-1].general.StageDuration == [10, 100]


@pytest.mark.parametrize("route", ["wrapper", "batch"])
def test_no_tracking_base_still_checks_restart(api, tmp_path, route):
    path = tmp_path / "case.yml"
    path.write_text("BaseFileNoTracking: base.yml\n")
    (tmp_path / "base.yml").write_text(
        "RestartingFrom: earlier.yml\nGeneral: {StageDuration: [10, 100], "
        "StartTime: 900, RampStartTime: 900, RampFinishTime: 1000}\n"
    )
    ok, error = _run(route, path, tmp_path)
    assert not ok and "restart" in error
    assert api.made[-1].general.StageDuration == [10, 100]


@pytest.mark.parametrize("route", ["wrapper", "batch"])
def test_zip_include_checks_contents_before_overriding(api, tmp_path, route):
    from zipfile import ZipFile

    path = tmp_path / "case.yml"
    path.write_text("General: {StageDuration: [10, 100]}\nIncludeFile: env.zip\n")
    archive = tmp_path / "env.zip"
    timing = "General: {StartTime: 900, RampStartTime: 900, RampFinishTime: 910}\n"
    (tmp_path / "parent.yml").write_text(timing)
    for content, allowed in [
        ("Environment: {WaterDepth: 100}", True),
        ("RestartingFrom: parent.yml\n", False),
        ("RestartingFrom: parent.yml\n" + timing, True),
        ("RestartingFrom: parent.yml\n" + timing.replace("910", "1000"), False),
        ("IncludeFile: env.zip", False),
    ]:
        with ZipFile(archive, "w") as bundle:
            bundle.writestr("env.yml", content)
        ok, error = _run(route, path, tmp_path)
        assert ok is allowed and (allowed or "restart" in error)
        assert api.made[-1].general.StageDuration == [10, 50 if allowed else 100]

    with ZipFile(archive, "a") as bundle:
        bundle.writestr("extra.yaml", timing)
    assert not _run(route, path, tmp_path)[0]


@pytest.mark.parametrize("change", ["directory", "replace"])
def test_loaded_restart_cannot_be_replaced(api, tmp_path, monkeypatch, change):
    path = tmp_path / "case.yml"
    path.write_text(
        "RestartingFrom: parent.yml\nGeneral:\n  StageDuration: [10, 100]\n"
        "  StartTime: 900\n  RampStartTime: 900\n  RampFinishTime: 1000\n"
    )
    monkeypatch.chdir(tmp_path)
    wrapper = OrcaFlexModelWrapper()
    wrapper.load_file(path.name)
    if change == "directory":
        monkeypatch.chdir(_file(tmp_path / "other", path.name).parent)
    else:
        path.write_text(MODEL_TEXT)

    with pytest.raises(ModelError, match="restart"):
        wrapper.run_dynamic_simulation(duration=50)
    assert wrapper.model.general.StageDuration == [10, 100]
    assert "dynamics" not in wrapper.model.calls

    # Reloading replaces the restart settings with those of the new model.
    wrapper.load_file(path.name)
    assert wrapper.run_dynamic_simulation(duration=50)["stage_durations"] == [10, 50]


@pytest.mark.parametrize("route", ["wrapper", "batch"])
def test_repeated_includes_in_one_entry_run_in_order(api, tmp_path, route):
    path = tmp_path / "case.yml"
    path.write_text("- includefile: first.yml\n  includefile: second.yml\n")
    first = tmp_path / "first.yml"
    second = tmp_path / "second.yml"
    first.write_text("General: {StageDuration: [10, 100]}\n")
    second.write_text("Environment: {WaterDepth: 100}\n")
    ok, error = _run(route, path, tmp_path)
    assert ok, error
    assert api.made[-1].general.StageDuration == [10, 50]

    first.write_text(
        "RestartingFrom: parent.yml\nGeneral: {StageDuration: [10, 100], "
        "StartTime: 900, RampStartTime: 900, RampFinishTime: 910}\n"
    )
    second.write_text("General: {RampFinishTime: 1000}\n")
    ok, error = _run(route, path, tmp_path)
    assert not ok and "restart" in error
    assert api.made[-1].general.StageDuration == [10, 100]
    assert "dynamics" not in api.made[-1].calls
