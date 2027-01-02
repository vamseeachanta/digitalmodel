"""Repeated OrcaFlex runs stop on a missing file and save under the right name.

Outside the solver test, a stand-in records the model loaded and the result saved.
"""
import logging
from types import SimpleNamespace

import numpy as np
import pytest
import yaml

from digitalmodel.solvers.orcaflex import orcaflex_iterative_runs as module
from digitalmodel.solvers.orcaflex.modular_generator.writers import (
    load_variation_document,
    validate_resolved_variation,
)
from digitalmodel.solvers.orcaflex.yaml_utils import OrcaFlexLoader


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
        path = folder / f"{name}.yml"
        if name not in missing:
            path.write_text(
                "6DBuoys:\n  - Name: Body\n    BuoyType: Lumped buoy\n    Mass: 3.5\n"
                "Lines:\n  - Name: Sling\n    EndAConnection: Body\n"
                "Shapes:\n  - Name: Attachment\n    Connection: Body\n",
                encoding="utf-8",
            )
        change = folder / f"change_{name}.yml"
        change.write_text(
            f"BaseFile: placeholder.yml\n6DBuoys:\n  - Name: Body\n    Mass: {number + 1}.25\n",
            encoding="utf-8",
        )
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
        trial = tmp_path / f"_{name}_01.yml"
        assert (tmp_path / f"{name}.yml").read_bytes() == (tmp_path / f"_{name}.yml").read_bytes()
        assert load_variation_document(trial) == {
            "BaseFile": f"_{name}.yml",
            "6DBuoys": {"Body": {"Mass": number + 1.25}},
        }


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


@pytest.mark.parametrize("edit", [
    "6DBuoys: [{Mass: 1}]",
    "6DBuoys: [{Name: .nan}]",
    "6DBuoys: [{Name: true}]",
    "6DBuoys: [{Name: null}]",
    "6DBuoys: [{Name: Body}, {Name: body}]",
    "6DBuoys: {New: Body}",
    "6DBuoys: {Body: {Name: Other}}",
    "6DBuoys: [{Name: Body}]\n6DBuoys: {}",
    "IncludeFile: other.yml",
    "6DBuoys: [{Name: 2020-01-01}]",
    "6DBuoys: [{Name: ''}]",
    "6DBuoys: [{Name: Body}, {Name: Sling}, {}]",
])
def test_unsafe_iteration_does_not_write_trial(tmp_path, runs, edit):
    cfg = configure(tmp_path, ["a"])
    master = tmp_path / "a.yml"
    before = master.read_bytes()
    (tmp_path / "change_a.yml").write_text(edit, encoding="utf-8")
    with pytest.raises(ValueError):
        runs[0].prepare_iterative_runs(cfg)
    assert not (tmp_path / "_a_01.yml").exists()
    assert master.read_bytes() == before


def test_packaged_line_edits_keep_first_and_last_names(tmp_path, runs, monkeypatch):
    template = (
        b"Lines: [{Name: A, 'Length[1]': 1}, {Name: B, 'Length[1]': 2}, "
        b"{Name: C, 'Length[1]': 3}]"
    )
    monkeypatch.setattr(module.pkgutil, "get_data", lambda package, name: template)
    cfg = {"name": "edits.yml", "add": [], "delete": [], "replace": []}
    document = runs[0].get_iterative_yaml(cfg, str(tmp_path / "_a.yml"))
    assert list(document) == ["BaseFile", "Lines"]
    assert document["Lines"] == {
        "A": {"Length[1]": 1}, "B": {"Length[1]": 2}, "C": {"Length[1]": 3},
    }


@pytest.mark.solver
def test_native_iteration_preserves_buoy_connections(tmp_path):
    """Compare independent Standard exports without running a simulation."""
    cfg = configure(tmp_path, ["a"])
    master = tmp_path / "a.yml"
    before = master.read_bytes()
    module.OrcaflexIterativeRuns().prepare_iterative_runs(cfg)
    trial = tmp_path / "_a_01.yml"
    assert load_variation_document(trial)["6DBuoys"] == {"Body": {"Mass": 1.25}}

    if module.OrcFxAPI is None:
        pytest.skip("OrcFxAPI unavailable")
    snapshots = []
    for path in (master, trial):
        model = module.OrcFxAPI.Model(threadCount=1)
        model.LoadData(str(path))
        if path == trial:
            model.general.ModelType = module.OrcFxAPI.ModelType.Standard.value
        assert model["Sling"].EndAConnection == "Body"
        assert model["Attachment"].Connection == "Body"
        export = tmp_path / f"{path.stem}_standard.yml"
        model.SaveData(str(export))
        snapshots.append(yaml.load(export.read_bytes(), Loader=OrcaFlexLoader))

    assert snapshots[0]["6DBuoys"][0]["Mass"] == 3.5
    validate_resolved_variation(*snapshots, {("6DBuoys", 0, "Mass"): 1.25})
    assert master.read_bytes() == before


@pytest.mark.parametrize("field", ["filename", "name", "add", "delete", "replace"])
def test_iteration_refuses_non_path_or_non_list_inputs(tmp_path, runs, field):
    cfg = configure(tmp_path, ["a"])["Files"]["data"][0]["iterate_yml"]
    for bad in (None, False, np.bool_(True), np.int32(0), np.ma.masked, float("nan"),
                np.timedelta64(1, "D"), np.datetime64("2020-01-01"), 1j, "   "):
        filename = str(tmp_path / "_a.yml")
        if field == "filename":
            filename = bad
        else:
            cfg[field] = bad
        with pytest.raises(ValueError, match=field):
            runs[0].get_iterative_yaml(cfg, filename)
