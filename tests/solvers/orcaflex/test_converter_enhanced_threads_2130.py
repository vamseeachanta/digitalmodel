"""#2130: the enhanced converter forwards and checks native threads.

Orcina documents that ``Model()`` without ``threadCount`` uses the number of
processing cores, so ``max_workers`` alone sets no CPU budget for parallel
conversion. These tests use a stand-in for OrcFxAPI; no solver is imported.
"""

import datetime
import functools
import multiprocessing
from concurrent.futures import ProcessPoolExecutor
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


@pytest.mark.parametrize("observed", [2, 8])
def test_parallel_workers_import_api_and_check_threads(tmp_path, monkeypatch, observed):
    _run_pool_case(tmp_path, monkeypatch, observed)


_START_METHODS = [m for m in ("spawn", "forkserver", "fork")
                  if m in multiprocessing.get_all_start_methods()]


@pytest.mark.parametrize("observed", [2, 8])
@pytest.mark.parametrize("method", _START_METHODS)
def test_parallel_workers_under_each_start_method(tmp_path, monkeypatch, method, observed):
    # Pins the pool under spawn, the only method on Windows, as well as the
    # POSIX methods: workers re-import the API and check readback.
    ctx = multiprocessing.get_context(method)
    monkeypatch.setattr(oce, "ProcessPoolExecutor",
                        functools.partial(ProcessPoolExecutor, mp_context=ctx))
    _run_pool_case(tmp_path, monkeypatch, observed)


def _run_pool_case(tmp_path, monkeypatch, observed):
    # A real module exercises process-pool serialization and works with spawn.
    (tmp_path / "OrcFxAPI.py").write_text(
        "from pathlib import Path\n"
        "class Model:\n"
        "    def __init__(self, threadCount=None):\n"
        "        self.requested = threadCount\n"
        f"        self.threadCount = {observed}\n"
        "    def LoadData(self, path):\n"
        "        Path(path).with_suffix('.loaded').write_text(str(self.requested), encoding='utf-8')\n"
        "    def SaveData(self, path):\n"
        "        Path(path).write_text('General: {}', encoding='utf-8')\n",
        encoding="utf-8",
    )
    monkeypatch.syspath_prepend(str(tmp_path))
    monkeypatch.setitem(oce.sys.modules, "OrcFxAPI", None)
    monkeypatch.delitem(oce.sys.modules, "OrcFxAPI")
    files = [tmp_path / f"case{i}.dat" for i in range(3)]
    for file in files:
        file.write_text("synthetic", encoding="utf-8")
    converter = oce.OrcaFlexConverterEnhanced(
        output_dir=tmp_path / "out", parallel=True, max_workers=2,
        solver_threads=2, validate=False, max_retries=0,
    )
    batch = converter.convert_batch(files)
    if observed == 2:
        assert batch["statistics"]["successful"] == 3, batch["results"]
        assert all(f.with_suffix(".loaded").read_text(encoding="utf-8") == "2" for f in files)
    else:
        assert batch["statistics"]["failed"] == 3
        assert all("thread count 8 != 2" in r["error"] for r in batch["results"])
        assert not list(tmp_path.glob("*.loaded"))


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
