"""Strict MYSTRAN timeout, checked before stale outputs are removed (issue 3040).

subprocess.run is replaced, so no solver is started.
"""

import datetime

import numpy as np
import pytest

from digitalmodel.solvers.mystran import fem_chain as module
from digitalmodel.solvers.mystran.fem_chain import MystranChain


@pytest.fixture
def chain(tmp_path, monkeypatch):
    calls = []

    class Done:
        returncode, stdout, stderr = 0, "", ""

    monkeypatch.setattr(module, "find_mystran", lambda: "mystran")
    monkeypatch.setattr(
        module.subprocess, "run", lambda *a, **k: calls.append(k) or Done()
    )
    run = MystranChain(work_dir=tmp_path)
    run._bdf_path = tmp_path / "mystran_analysis.bdf"
    run.stale = tmp_path / "mystran_analysis.F06"
    run.stale.write_text("stale")
    run.calls = calls
    return run


@pytest.mark.parametrize("value", [300.0, 1, np.int32(60), np.float64(0.5)])
def test_positive_finite_timeouts_reach_the_solver(chain, value):
    chain.solve(timeout=value)
    assert chain.calls[0]["timeout"] == float(value)
    assert type(chain.calls[0]["timeout"]) is float


@pytest.mark.parametrize(
    "value",
    [True, np.bool_(True), "300", None, float("nan"), float("inf"), 0, -1.0,
     np.float64("nan"), 1 + 0j, np.ma.masked, datetime.timedelta(seconds=5),
     datetime.datetime(2026, 1, 1)],
)
def test_invalid_timeouts_are_refused_before_outputs_are_removed(chain, value):
    with pytest.raises((TypeError, ValueError)):
        chain.solve(timeout=value)
    assert chain.calls == []
    assert chain.stale.read_text() == "stale"
