"""Hosted enrollment refusal for the issue 3040 adapters; no solver is imported.

Expected statuses are the classification table in
docs/solvers/hosted-execution.md (every listed adapter NOT_ENROLLED), not
code-derived output.
"""

import datetime
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.workflows import hosted_execution as guards

ADAPTERS = (
    "workflows/orcaflex_run_batch.py",
    "workflows/orcaflex_reproduce.py",
    "solvers/calculix/fem_chain.py",
    "solvers/mystran/fem_chain.py",
    "hydrodynamics/bemrosetta/core/runner.py",
    "hydrodynamics/diffraction/aqwa_runner.py",
    "hydrodynamics/diffraction/orcawave_runner.py",
    "solvers/orcawave/diffraction/orchestrator.py",
)
DOC = Path(__file__).resolve().parents[2] / "docs/solvers/hosted-execution.md"


def test_registry_matches_documented_classification():
    assert guards.HOSTED_ADAPTER_STATUS == {name: "NOT_ENROLLED" for name in ADAPTERS}
    text = DOC.read_text(encoding="utf-8")
    for name in ADAPTERS:
        assert f"| `{name}` |" in text
        assert (Path(__file__).resolve().parents[2] / "src/digitalmodel" / name).is_file()


@pytest.mark.parametrize("name", ADAPTERS)
def test_every_classified_adapter_is_refused(name):
    with pytest.raises(PermissionError, match="NOT_ENROLLED"):
        guards.require_hosted_enrollment(name)


@pytest.mark.parametrize(
    "name",
    ["workflows/unknown.py", "", "workflows/../solvers/calculix/fem_chain.py",
     "/abs/workflows/orcaflex_run_batch.py", "WORKFLOWS/ORCAFLEX_RUN_BATCH.PY",
     " workflows/orcaflex_run_batch.py", "workflows\\orcaflex_run_batch.py"],
)
def test_unknown_or_malformed_names_are_refused(name):
    with pytest.raises(PermissionError, match="unclassified"):
        guards.require_hosted_enrollment(name)


@pytest.mark.parametrize(
    "value",
    [None, True, np.bool_(False), 1, np.int32(1), 1.5, math.nan, 1j,
     np.ma.masked, datetime.timedelta(1), datetime.datetime(2026, 1, 1),
     Path("workflows/orcaflex_run_batch.py"), b"workflows/orcaflex_run_batch.py",
     np.str_("workflows/orcaflex_run_batch.py"), ["workflows/orcaflex_run_batch.py"]],
)
def test_non_text_names_are_refused(value):
    with pytest.raises(TypeError, match="adapter name"):
        guards.require_hosted_enrollment(value)


def test_enrolled_status_returns_name(monkeypatch):
    """A synthetic enrolled entry passes; only the exact string is accepted."""
    monkeypatch.setitem(guards.HOSTED_ADAPTER_STATUS, "workflows/synthetic.py", "ENROLLED")
    assert guards.require_hosted_enrollment("workflows/synthetic.py") == "workflows/synthetic.py"
