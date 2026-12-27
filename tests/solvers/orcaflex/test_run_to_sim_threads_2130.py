"""#2130: run_to_sim forwards and checks an explicit native thread count.

Orcina documents that ``Model()`` without ``threadCount`` uses the number of
processing cores, so the worker pool size alone sets no CPU budget.
"""

import datetime
from pathlib import Path
from unittest.mock import patch

import numpy as np
import pytest

from digitalmodel.solvers.orcaflex import run_to_sim


class _FakeModel:
    """Stands in for OrcFxAPI.Model and records the constructor keywords."""

    calls: list = []
    readback_override = None

    def __init__(self, *args, **kwargs):
        type(self).calls.append(kwargs)
        self.threadCount = (
            type(self).readback_override
            if type(self).readback_override is not None
            else kwargs.get("threadCount", 20)
        )

    def LoadData(self, path):
        pass

    def CalculateStatics(self):
        pass

    def SaveSimulation(self, path):
        Path(path).write_text("sim", encoding="utf-8")


class _FakeApi:
    Model = _FakeModel

    @staticmethod
    def DLLVersion():
        return "11.5a"


@pytest.fixture
def fake_api():
    _FakeModel.calls = []
    _FakeModel.readback_override = None
    with patch.object(run_to_sim, "ORCAFLEX_AVAILABLE", True), \
            patch.object(run_to_sim, "OrcFxAPI", _FakeApi), \
            patch.object(run_to_sim, "check_before_load", lambda *a: None), \
            patch.object(run_to_sim, "check_statics", lambda *a, **k: None):
        yield _FakeModel


def _model_file(tmp_path: Path) -> Path:
    path = tmp_path / "case.yml"
    path.write_text("General: {}\n")
    return path


@pytest.mark.parametrize("threads", [1, 4, np.int32(2), np.int64(3), 2.0])
def test_explicit_threads_are_forwarded_and_read_back(fake_api, tmp_path, threads):
    runner = run_to_sim.OrcaFlexModelRunner(solver_threads=threads)
    result = runner.run_single_model(_model_file(tmp_path))
    assert result["success"], result["error"]
    assert fake_api.calls == [{"threadCount": int(threads)}]
    assert result["solver_threads_requested"] == int(threads)
    assert result["solver_threads"] == int(threads)
    assert type(result["solver_threads"]) is int


def test_omitted_threads_keep_native_default(fake_api, tmp_path):
    result = run_to_sim.OrcaFlexModelRunner().run_single_model(_model_file(tmp_path))
    assert result["success"], result["error"]
    assert fake_api.calls == [{}]
    assert result["solver_threads_requested"] is None
    assert result["solver_threads"] == 20


def test_readback_mismatch_fails_the_case(fake_api, tmp_path):
    fake_api.readback_override = 8
    runner = run_to_sim.OrcaFlexModelRunner(solver_threads=2)
    result = runner.run_single_model(_model_file(tmp_path))
    assert not result["success"]
    assert "thread count 8 != 2" in result["error"]
    assert not (tmp_path / "case.sim").exists()


def test_run_models_passes_threads_to_runner(fake_api, tmp_path):
    model = _model_file(tmp_path)
    summary = run_to_sim.run_models(models=[str(model)], threads=1, solver_threads=3)
    assert summary["successful"] == 1
    assert fake_api.calls == [{"threadCount": 3}]


@pytest.mark.parametrize(
    "bad",
    [0, -1, 2.5, float("nan"), float("inf"), True, np.bool_(True), "2", 2 + 0j,
     np.ma.masked, datetime.timedelta(seconds=2), np.timedelta64(2),
     np.datetime64("2020-01-01")],
)
def test_bad_thread_counts_are_refused(bad):
    with patch.object(run_to_sim, "ORCAFLEX_AVAILABLE", True):
        with pytest.raises((TypeError, ValueError), match="solver_threads must"):
            run_to_sim.OrcaFlexModelRunner(solver_threads=bad)


def test_bad_thread_count_refused_in_mock_mode_too():
    with pytest.raises(ValueError, match="solver_threads must"):
        run_to_sim.OrcaFlexModelRunner(mock_mode=True, solver_threads=0)


def test_colliding_sim_outputs_refused_before_work(tmp_path):
    runner = run_to_sim.OrcaFlexModelRunner(mock_mode=True)
    with patch.object(runner, "run_single_model") as submit:
        with pytest.raises(ValueError, match="duplicate"):
            runner.run_batch([tmp_path / "A/base.yml", tmp_path / "B/base.yml"], tmp_path, max_workers=1)
        submit.assert_not_called()


def test_explicit_empty_models_do_not_discover(tmp_path):
    _model_file(tmp_path)
    with patch.object(run_to_sim, "find_model_files", return_value=[tmp_path / "base.yml"]) as find:
        result = run_to_sim.run_models(directory=tmp_path, models=[], mock=True)
    find.assert_not_called()
    assert result["total"] == 0
