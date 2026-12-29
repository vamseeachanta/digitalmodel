"""Repeated OrcaFlex runs stop on a missing file and save under the right name.

A stand-in replaces the licensed library. It records which model file was loaded and
where the result was saved.
"""
import logging
from types import SimpleNamespace

import pytest
import yaml

from digitalmodel.solvers.orcaflex import orcaflex_iterative_runs as module


@pytest.fixture
def runs(monkeypatch):
    """Return the runner and a list of (loaded, simulation, data) records."""
    saved = []

    class Model:
        state = None
        data = None

        def LoadData(self, name):
            self.loaded = name

        def RunSimulation(self):
            pass

        def SaveSimulation(self, name):
            saved.append([self.loaded, name, None])

        def SaveData(self, name):
            saved[-1][2] = name

    monkeypatch.setattr(module, "OrcFxAPI", SimpleNamespace(Model=Model), raising=False)
    return module.OrcaflexIterativeRuns(), saved


def configure(folder, names, skip=(), missing=()):
    """Write one model and one change file for each name, and return the configuration."""
    data, paths = [], []
    for number, name in enumerate(names):
        path = folder / (name if "." in name else f"{name}.yml")
        if name not in missing:
            path.write_text("General: {}\n", encoding="utf-8")
        change = folder / f"change_{name}.yml"
        change.write_text(f"Case: {number}\n", encoding="utf-8")
        entry = {"Name": str(path)}
        if name not in skip:
            entry["iterate_yml"] = {"name": str(change), "add": [], "delete": [], "replace": []}
        data.append(entry)
        paths.append(str(path))
    return {"Files": {"data": data}, "Analysis": {"input_files": {"with_ext": paths}},
            "orcaflex": {"iterate": {"overwrite_data": True}}}


def test_missing_file_stops_before_anything_is_written(tmp_path, runs):
    runner, saved = runs
    cfg = configure(tmp_path, ["a", "b", "c"], missing=["a", "c"])
    before = sorted(tmp_path.iterdir())
    with pytest.raises(FileNotFoundError, match=r"a\.yml.*c\.yml"):
        runner.prepare_iterative_runs(cfg)
    assert sorted(tmp_path.iterdir()) == before and saved == []


def test_file_dropped_from_the_input_list_is_reported(tmp_path, runs):
    cfg = configure(tmp_path, ["a", "b"])
    del cfg["Analysis"]["input_files"]["with_ext"][0]
    with pytest.raises(ValueError, match="2 files are configured but 1 were found"):
        runs[0].prepare_iterative_runs(cfg)


def test_result_is_saved_under_its_own_name_after_a_skip(tmp_path, runs, caplog):
    """The first file is skipped, so the one run belongs to the second file."""
    runner, saved = runs
    with caplog.at_level(logging.WARNING):
        runner.prepare_iterative_runs(configure(tmp_path, ["a", "b"], skip=["a"]))
    assert [r.levelname for r in caplog.records if "a.yml ... SKIP" in r.message] == ["WARNING"]
    runner.run_iterative_simulations()
    assert saved == [[str(tmp_path / "_b_01.yml"), str(tmp_path / "b.sim"), str(tmp_path / "b.yml")]]


def test_each_file_gets_its_own_changes(tmp_path, runs):
    runs[0].prepare_iterative_runs(configure(tmp_path, ["a", "b"]))
    for number, name in enumerate("ab"):
        written = yaml.safe_load((tmp_path / f"_{name}_01.yml").read_text(encoding="utf-8"))
        assert written["Case"] == number


def test_only_the_extension_becomes_sim(tmp_path, runs):
    """A folder name that holds the extension must not change."""
    folder = tmp_path / "yml_models"
    folder.mkdir()
    runner, saved = runs
    runner.prepare_iterative_runs(configure(folder, ["a"]))
    runner.run_iterative_simulations()
    assert saved[0][1] == str(folder / "a.sim")


def test_second_call_does_not_repeat_the_first(tmp_path, runs):
    runner, saved = runs
    for name in ("one", "two"):
        (tmp_path / name).mkdir()
        runner.prepare_iterative_runs(configure(tmp_path / name, ["a"]))
    runner.run_iterative_simulations()
    assert len(saved) == 1 and "two" in saved[0][1]


@pytest.mark.parametrize("other", ["_a", "_a_01"])
def test_iteration_copy_preserves_inputs(tmp_path, runs, other):
    cfg = configure(tmp_path, ["a", other])
    target = tmp_path / f"{other}.yml"
    target.write_text("WaterDepth: 200")
    with pytest.raises(ValueError, match="overwrite"):
        runs[0].prepare_iterative_runs(cfg)
    assert target.read_text() == "WaterDepth: 200"


@pytest.mark.parametrize("target, overwrite", [
    ("_a.yml", False), ("_a_01.yml", False), ("a.sim", False), ("a.yml", True),
])
def test_iteration_protects_later_template_before_any_copy(tmp_path, runs, target, overwrite):
    cfg = configure(tmp_path, ["a", "b"])
    cfg["orcaflex"]["iterate"]["overwrite_data"] = overwrite
    template = tmp_path / target
    template.write_text("Environment: {WaterDepth: 200}\n", encoding="utf-8")
    cfg["Files"]["data"][1]["iterate_yml"]["name"] = str(template)
    before = {p.name: p.read_bytes() for p in tmp_path.iterdir()}
    with pytest.raises(ValueError, match="overwrite"):
        runs[0].prepare_iterative_runs(cfg)
    assert {p.name: p.read_bytes() for p in tmp_path.iterdir()} == before


@pytest.mark.parametrize("source", ["a.dat", "a.yaml"])
def test_iteration_protects_actual_yaml_trial(tmp_path, runs, source):
    cfg = configure(tmp_path, [source, "_a_01"], skip=["_a_01"])
    cfg["orcaflex"]["iterate"]["overwrite_data"] = False
    before = {p.name: p.read_bytes() for p in tmp_path.iterdir()}
    with pytest.raises(ValueError, match="overwrite"):
        runs[0].prepare_iterative_runs(cfg)
    assert {p.name: p.read_bytes() for p in tmp_path.iterdir()} == before


@pytest.mark.parametrize("source", ["a.dat", "a.yaml", "a.dat.dat"])
def test_iteration_loads_the_written_yaml_trial(tmp_path, runs, source):
    runner, saved = runs
    cfg = configure(tmp_path, [source])
    cfg["orcaflex"]["iterate"]["overwrite_data"] = False
    runner.prepare_iterative_runs(cfg)
    runner.run_iterative_simulations()
    stem = (tmp_path / source).stem
    trial = tmp_path / f"_{stem}_01.yml"
    assert saved == [[str(trial), str(tmp_path / f"{stem}.sim"), None]]
    assert yaml.safe_load(trial.read_text(encoding="utf-8"))["BaseFile"] == "_" + source


def test_overwrite_requires_boolean(tmp_path, runs):
    runner, saved = runs
    cfg = configure(tmp_path, ["a"])
    cfg["orcaflex"]["iterate"]["overwrite_data"] = "false"
    runner.prepare_iterative_runs(cfg)
    with pytest.raises(ValueError, match="overwrite_data"):
        runner.run_iterative_simulations()
    assert not saved
    cfg["orcaflex"]["iterate"].clear()
    runner.run_iterative_simulations()
    assert saved[0][2] is None
