"""Strict ccx thread counts, checked before launch (issue 3040).

subprocess.run is replaced, so no solver is started.
"""

import datetime
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.solvers.calculix import fem_chain as module
from digitalmodel.solvers.calculix.fem_chain import FEMChain


@pytest.fixture
def chain(tmp_path, monkeypatch):
    calls = []

    class Done:
        returncode, stdout, stderr = 0, "", ""

    monkeypatch.setattr(module, "is_calculix_available", lambda: True)
    monkeypatch.setattr(
        module.subprocess, "run", lambda *a, **k: calls.append(k) or Done()
    )
    fem = FEMChain(work_dir=tmp_path)
    fem._inp_path = tmp_path / "fem_analysis.inp"
    fem.calls = calls
    return fem


@pytest.mark.parametrize("value", [1, 4, np.int32(2), np.int64(3), np.uint8(1)])
def test_integer_thread_counts_reach_the_solver(chain, value):
    assert chain.solve(n_threads=value)["success"] is True
    assert chain.calls[0]["env"]["OMP_NUM_THREADS"] == str(int(value))


@pytest.mark.parametrize(
    "value",
    [True, np.bool_(True), "4", 2.0, 2.9, float("nan"), float("inf"), None,
     1 + 0j, Decimal("2"), np.float64(2.0), np.ma.masked,
     datetime.timedelta(seconds=2), datetime.datetime(2026, 1, 1)],
)
def test_non_integer_thread_counts_are_refused_before_launch(chain, value):
    with pytest.raises((TypeError, ValueError)):
        chain.solve(n_threads=value)
    assert chain.calls == []


@pytest.mark.parametrize("value", [0, -1, np.int32(0), np.int64(-4)])
def test_non_positive_thread_counts_are_refused_before_launch(chain, value):
    with pytest.raises(ValueError):
        chain.solve(n_threads=value)
    assert chain.calls == []
