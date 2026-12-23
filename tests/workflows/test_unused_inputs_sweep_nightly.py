"""Nightly sweep: no registry workflow may add a silent input (#5415, PRO-107).

Each offline registry workflow is run with its example input, with a misspelled
key added at the top level and in each block, and with each numeric or Boolean
leaf changed in turn (``scripts/audits/unused_inputs.py``). A misspelled key
that is accepted silently, or a changed input with no effect, must already be
listed in ``docs/audits/unused-inputs-2026-12-20.csv`` with a disposition other
than ``used``. A new workflow, or a new input of an old one, that is silent
fails here until it is used, refused, named beside the result or listed with a
reason. A misspelled top-level or ``default`` key must always be refused: the
engine checks those keys before it merges them.

The sweep runs many forked engine runs, so the test is marked ``slow``: the PR
fast gate leaves it out and the nightly full run on main keeps it.
"""

from __future__ import annotations

import csv
import importlib.util
import os
import sys
from pathlib import Path

import pytest

from digitalmodel.workflow_registry import load_registry

ROOT = Path(__file__).resolve().parents[2]
CSV = ROOT / "docs/audits/unused-inputs-2026-12-20.csv"
SILENT = {"accepted silently", "no effect"}

pytestmark = [
    pytest.mark.slow,
    pytest.mark.skipif(sys.platform != "linux", reason="the sweep forks each run (Linux only)"),
]


@pytest.fixture(scope="module")
def sweep():
    # Match the audit CLI. Each trial still runs in a fresh fork, with the
    # engine import already complete even if this file has a worker of its own.
    import digitalmodel.engine  # noqa: F401

    spec = importlib.util.spec_from_file_location("unused_inputs_sweep", ROOT / "scripts/audits/unused_inputs.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def _rows():
    registry = load_registry()
    return [
        row for row in registry["workflows"]
        if row.get("runtime", "offline") == "offline" and "invocation" not in row
    ]


@pytest.fixture(scope="module")
def listed():
    """(workflow, input) -> status of every row the list records as not used."""
    with CSV.open(encoding="utf-8", newline="") as file:
        return {
            (row["workflow"], row["input"]): row["status"]
            for row in csv.DictReader(file)
            if row["status"] != "used"
        }


ROWS = _rows()

# Runs of one workflow overlap only while processors are idle (``isolated_all``),
# so the sweep's last, longest workflows no longer run one at a time at the end
# of a full run. Each run keeps its own fork and deadline.
RUNS_AT_A_TIME = max(1, (os.cpu_count() or 1) // 4)


@pytest.mark.parametrize("row", ROWS, ids=[row["id"] for row in ROWS])
def test_no_new_silent_input(row, sweep, listed):
    found = sweep.audit((row, 60.0, RUNS_AT_A_TIME))
    if found and found[0][3] == "baseline":
        pytest.skip(f"{row['id']}: no reproducible baseline here ({found[0][4]})")
    new = []
    for workflow, _version, name, change, effect, _status in found:
        top_or_default = change == "added" and (name == sweep.TYPO or name == f"default.{sweep.TYPO}")
        if top_or_default and not effect.startswith("refused"):
            new.append(f"{name}: {effect} (the engine must refuse it)")
        elif effect in SILENT and (workflow, name) not in listed:
            new.append(f"{name}: {effect}")
    assert not new, (
        f"{row['id']}: inputs without a message that the list does not record: {new}. "
        "Use the input, refuse it, name it in inputs_not_used, or list it in "
        f"{CSV.relative_to(ROOT)} with the reason."
    )
