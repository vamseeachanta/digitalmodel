"""#2130: the universal runner forwards and checks native thread counts.

Orcina documents that ``Model()`` without ``threadCount`` uses the number of
processing cores, so the pool size alone sets no CPU budget. No licensed
solver is used; OrcFxAPI is replaced by a stand-in.
"""

from __future__ import annotations

import datetime
import sys
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.solvers.orcaflex.universal.batch_processor import (
    BatchProcessor,
    solve_model,
)
from digitalmodel.solvers.orcaflex.universal.universal_runner import (
    UniversalOrcaFlexRunner,
)


class _Model:
    calls: list = []
    readback = None

    def __init__(self, *args, **kwargs):
        type(self).calls.append((args, kwargs))
        self.threadCount = (
            type(self).readback
            if type(self).readback is not None
            else kwargs.get("threadCount", 20)
        )
        self.state = SimpleNamespace(name="Reset")

    def CalculateStatics(self):
        self.state = SimpleNamespace(name="InStaticState")

    def SaveSimulation(self, path):
        Path(path).write_text("sim", encoding="utf-8")


@pytest.fixture
def api(monkeypatch):
    _Model.calls = []
    _Model.readback = None
    monkeypatch.setitem(sys.modules, "OrcFxAPI", SimpleNamespace(Model=_Model))
    return _Model


def _file(tmp_path: Path) -> Path:
    path = tmp_path / "case.yml"
    path.write_text("General: {}\n", encoding="utf-8")
    return path


@pytest.mark.parametrize("threads", [1, 4, np.int32(2), np.int64(3), 2.0])
def test_explicit_threads_forwarded_and_read_back(api, tmp_path, threads):
    result = solve_model(_file(tmp_path), tmp_path, solver_threads=threads)
    assert result["success"], result["error"]
    assert api.calls[0][1] == {"threadCount": int(threads)}
    assert result["solver_threads_requested"] == int(threads)
    assert result["solver_threads"] == int(threads)
    assert type(result["solver_threads"]) is int


def test_omitted_threads_keep_native_default(api, tmp_path):
    result = solve_model(_file(tmp_path), tmp_path)
    assert result["success"], result["error"]
    assert api.calls[0][1] == {}
    assert result["solver_threads_requested"] is None
    assert "solver_threads" not in result


def test_readback_mismatch_stops_before_solve(api, tmp_path):
    api.readback = 8
    result = solve_model(_file(tmp_path), tmp_path, solver_threads=2)
    assert not result["success"]
    assert "8 != 2" in result["error"]
    assert not (tmp_path / "case.sim").exists()


@pytest.mark.parametrize(
    "bad",
    [0, -1, 1.5, float("nan"), float("inf"), True, np.bool_(True), "2",
     "two", 2 + 0j, np.ma.masked, datetime.timedelta(1),
     datetime.datetime(2026, 1, 1)],
)
def test_invalid_threads_refused(api, tmp_path, bad):
    with pytest.raises((TypeError, ValueError), match="solver_threads must"):
        solve_model(_file(tmp_path), tmp_path, solver_threads=bad)
    with pytest.raises((TypeError, ValueError), match="solver_threads must"):
        BatchProcessor(max_workers=1, solver_threads=bad)
    with pytest.raises((TypeError, ValueError), match="solver_threads must"):
        UniversalOrcaFlexRunner(base_dir=tmp_path, solver_threads=bad)
    assert api.calls == []


def test_batch_processor_forwards_threads(api, tmp_path):
    processor = BatchProcessor(max_workers=1, solver_threads=np.int32(3))
    [result] = processor.process_batch([_file(tmp_path)], tmp_path)
    assert result["success"], result["error"]
    assert api.calls[0][1] == {"threadCount": 3}


def test_runner_forwards_threads_on_both_paths(api, tmp_path):
    runner = UniversalOrcaFlexRunner(base_dir=tmp_path, solver_threads=2)
    assert runner.batch_processor.solver_threads == 2
    result = runner._process_single_model(_file(tmp_path), tmp_path)
    assert result["success"], result["error"]
    assert api.calls[0][1] == {"threadCount": 2}
