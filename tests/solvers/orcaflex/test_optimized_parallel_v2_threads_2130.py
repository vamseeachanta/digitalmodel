"""#2130: the second optimized parallel runner forwards and checks threads.

Orcina documents that ``Model()`` without ``threadCount`` uses the number of
processing cores, so the pool size alone sets no CPU budget. These tests use
a stand-in for OrcFxAPI; no solver is imported or run.
"""

import datetime
from pathlib import Path
from unittest.mock import patch

import numpy as np
import pytest

from digitalmodel.solvers.orcaflex import orcaflex_optimized_parallel_v2 as opp


class _FakeModel:
    """Stands in for OrcFxAPI.Model and records the constructor keywords."""

    calls: list = []
    readback_override = None
    loaded = False

    def __init__(self, *args, **kwargs):
        type(self).calls.append(kwargs)
        self.threadCount = (
            type(self).readback_override
            if type(self).readback_override is not None
            else kwargs.get("threadCount", 20)
        )

    def LoadData(self, path):
        type(self).loaded = True

    def CalculateStatics(self):
        pass

    def SaveSimulation(self, path):
        Path(path).write_text("sim", encoding="utf-8")


class _FakeApi:
    Model = _FakeModel


@pytest.fixture
def fake_api():
    _FakeModel.calls = []
    _FakeModel.readback_override = None
    _FakeModel.loaded = False
    with patch.object(opp, "ORCAFLEX_AVAILABLE", True), \
            patch.object(opp, "OrcFxAPI", _FakeApi), \
            patch.object(opp, "check_statics", lambda *a, **k: None):
        yield _FakeModel


def _info(tmp_path: Path, **extra) -> dict:
    path = tmp_path / "case.dat"
    path.write_text("General: {}\n", encoding="utf-8")
    return {"file_path": str(path),
            "config": {"output_dir": str(tmp_path / "out")}, **extra}


@pytest.mark.parametrize("threads", [1, 4, np.int32(2), np.int64(3), 2.0, 1.0])
def test_explicit_threads_are_forwarded_and_read_back(fake_api, tmp_path, threads):
    result = opp.process_single_file_worker(_info(tmp_path, solver_threads=threads))
    assert result["status"] == "success", result["error"]
    assert fake_api.calls == [{"threadCount": int(threads)}]
    assert result["solver_threads_requested"] == int(threads)
    assert result["solver_threads"] == int(threads)
    assert type(result["solver_threads"]) is int


def test_decimal_built_count_on_whole_value_is_accepted(fake_api, tmp_path):
    # 0.1 * 3 * 10 is 3.0000000000000004 in binary floating point: on the
    # whole-number edge within rel_tol=1e-9, so it counts as three threads.
    result = opp.process_single_file_worker(
        _info(tmp_path, solver_threads=0.1 * 3 * 10)
    )
    assert result["status"] == "success", result["error"]
    assert fake_api.calls == [{"threadCount": 3}]


@pytest.mark.parametrize("extra", [{}, {"solver_threads": None}])
def test_omitted_threads_keep_native_default(fake_api, tmp_path, extra):
    result = opp.process_single_file_worker(_info(tmp_path, **extra))
    assert result["status"] == "success", result["error"]
    assert fake_api.calls == [{}]
    assert result["solver_threads_requested"] is None
    assert result["solver_threads"] == 20


def test_readback_mismatch_fails_before_load(fake_api, tmp_path):
    fake_api.readback_override = 8
    result = opp.process_single_file_worker(_info(tmp_path, solver_threads=2))
    assert result["status"] == "failed"
    assert "thread count 8 != 2" in result["error"]
    assert fake_api.loaded is False
    assert result["output_files"] == []


def test_bad_count_in_worker_fails_before_model(fake_api, tmp_path):
    result = opp.process_single_file_worker(_info(tmp_path, solver_threads=True))
    assert result["status"] == "failed"
    assert "solver_threads must" in result["error"]
    assert fake_api.calls == []


def test_batch_forwards_threads_to_each_model(fake_api, tmp_path):
    info = _info(tmp_path)
    with patch.object(
        opp.SimpleResourceManager, "calculate_optimal_threads",
        staticmethod(lambda files: 1),
    ):
        summary = opp.OrcaFlexOptimizedParallelAnalysis(
            num_threads=1, use_processes=False, solver_threads=3
        ).process_files_parallel([info["file_path"]], info["config"])
    assert [r["status"] for r in summary["results"]] == ["success"]
    assert fake_api.calls == [{"threadCount": 3}]


def test_convenience_function_passes_threads_to_analysis():
    with patch.object(
        opp.OrcaFlexOptimizedParallelAnalysis, "process_files_parallel",
        lambda self, files, config: self.solver_threads,
    ):
        assert opp.run_optimized_parallel_analysis(
            ["case.dat"], solver_threads=np.int32(2)
        ) == 2
        assert opp.run_optimized_parallel_analysis(["case.dat"]) is None


@pytest.mark.parametrize(
    "bad",
    [0, -1, 0.5, 2.5, 3.000001, float("nan"), float("inf"), True, np.bool_(True),
     "2", 2 + 0j, np.ma.masked, datetime.timedelta(seconds=2),
     np.timedelta64(2), np.datetime64("2020-01-01")],
)
def test_bad_thread_counts_are_refused(bad):
    with pytest.raises((TypeError, ValueError), match="solver_threads must"):
        opp.OrcaFlexOptimizedParallelAnalysis(use_processes=False, solver_threads=bad)
