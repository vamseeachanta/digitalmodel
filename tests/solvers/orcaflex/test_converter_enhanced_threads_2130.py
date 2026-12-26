"""#2130: the enhanced converter forwards and checks native threads.

Orcina documents that ``Model()`` without ``threadCount`` uses the number of
processing cores, so ``max_workers`` alone sets no CPU budget for parallel
conversion. These tests use a stand-in for OrcFxAPI; no solver is imported.
"""

import datetime
from pathlib import Path
from unittest.mock import patch

import numpy as np
import pytest

from digitalmodel.solvers.orcaflex import orcaflex_converter_enhanced as oce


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

    def LoadSimulation(self, path):
        type(self).loaded = True

    def SaveData(self, path):
        Path(path).write_text("General: {}\n", encoding="utf-8")


class _FakeApi:
    Model = _FakeModel

    @staticmethod
    def Version():
        return "fake"


@pytest.fixture
def fake_api(monkeypatch):
    _FakeModel.calls = []
    _FakeModel.readback_override = None
    _FakeModel.loaded = False
    monkeypatch.setitem(__import__("sys").modules, "OrcFxAPI", _FakeApi)
    yield _FakeModel


def _convert(tmp_path, **kwargs):
    src = tmp_path / "case.dat"
    src.write_text("binary", encoding="utf-8")
    conv = oce.OrcaFlexConverterEnhanced(
        output_dir=tmp_path / "out", validate=False, max_retries=0, **kwargs
    )
    _FakeModel.calls = []  # drop the connection probe in _initialize_api
    return conv.convert_file(src)


@pytest.mark.parametrize("threads", [1, 4, np.int32(2), np.int64(3), 2.0])
def test_explicit_threads_are_forwarded_and_read_back(fake_api, tmp_path, threads):
    ok, _, err = _convert(tmp_path, solver_threads=threads)
    assert ok, err
    assert fake_api.calls == [{"threadCount": int(threads)}]
    assert type(fake_api.calls[0]["threadCount"]) is int


def test_decimal_built_count_on_whole_value_is_accepted(fake_api, tmp_path):
    # 0.1 * 3 * 10 is 3.0000000000000004: on the whole-number edge.
    ok, _, err = _convert(tmp_path, solver_threads=0.1 * 3 * 10)
    assert ok, err
    assert fake_api.calls == [{"threadCount": 3}]


def test_omitted_threads_keep_native_default(fake_api, tmp_path):
    ok, _, err = _convert(tmp_path)
    assert ok, err
    assert fake_api.calls == [{}]


def test_readback_mismatch_fails_before_load(fake_api, tmp_path):
    fake_api.readback_override = 8
    ok, out, err = _convert(tmp_path, solver_threads=2)
    assert not ok and out is None
    assert "thread count 8 != 2" in err
    assert fake_api.loaded is False
    assert not (tmp_path / "out" / "case.yml").exists()


def test_cli_passes_threads(fake_api, tmp_path):
    src = tmp_path / "case.dat"
    src.write_text("binary", encoding="utf-8")
    argv = ["prog", str(src), "-o", str(tmp_path / "out"), "--no-validate",
            "--solver-threads", "2"]
    with patch.object(oce.sys, "argv", argv):
        assert oce.main() == 0
    assert fake_api.calls[-1] == {"threadCount": 2}


@pytest.mark.parametrize(
    "bad",
    [0, -1, 0.5, 2.5, 3.000001, float("nan"), float("inf"), True, np.bool_(True),
     "2", 2 + 0j, np.ma.masked, datetime.timedelta(seconds=2),
     np.timedelta64(2), np.datetime64("2020-01-01")],
)
def test_bad_thread_counts_are_refused(bad):
    with pytest.raises((TypeError, ValueError), match="solver_threads must"):
        oce.OrcaFlexConverterEnhanced(use_mock=True, solver_threads=bad)
