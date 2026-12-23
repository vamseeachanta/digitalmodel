"""Every pipeline pressure module imports first in a fresh interpreter.

``pipeline_pressure`` re-exports the API RP 1111 workflow names and the
DNV-ST-F101 collapse names for backward compatibility, and both
``pipeline_pressure_workflow`` (#5044) and ``pipeline_pressure_dnv`` (#5797)
import ``pipeline_pressure``. An eager re-export made either module fail with a
circular ImportError when it was the first to load. Import order is process
state, so each check runs in its own interpreter.
"""

from __future__ import annotations

import subprocess
import sys

import pytest

WORKFLOW = "digitalmodel.subsea.pipeline.pipeline_pressure_workflow"
PRESSURE = "digitalmodel.subsea.pipeline.pipeline_pressure"
DNV = "digitalmodel.subsea.pipeline.pipeline_pressure_dnv"
DNV_NAMES = (
    "dnv_collapse_pressure",
    "dnv_external_collapse_check",
    "dnv_propagating_buckle_pressure",
    "dnv_propagating_buckle_check",
    "dnv_combined_loading_check",
)
NAMES = (
    "DF_BURST",
    "api_burst_pressure",
    "api_internal_pressure_check",
    "api_combined_loading_check",
    "WallThicknessSizingWorkflow",
    "run_sizing_from_yaml",
)


def _run(code: str) -> None:
    proc = subprocess.run([sys.executable, "-c", code], capture_output=True, text=True, timeout=120)
    assert proc.returncode == 0, proc.stderr[-2000:]


@pytest.mark.parametrize("first", [WORKFLOW, PRESSURE])
def test_reexports_are_the_workflow_objects(first):
    _run(
        f"import importlib\n"
        f"importlib.import_module({first!r})\n"
        f"import {WORKFLOW} as w\n"
        f"from {PRESSURE} import {', '.join(NAMES)}\n"
        f"assert all(globals()[n] is getattr(w, n) for n in {NAMES!r})\n"
    )


@pytest.mark.parametrize("first", [DNV, WORKFLOW, PRESSURE])
def test_dnv_reexports_are_the_dnv_objects(first):
    _run(
        f"import importlib\n"
        f"importlib.import_module({first!r})\n"
        f"import {DNV} as d\n"
        f"from {PRESSURE} import {', '.join(DNV_NAMES)}\n"
        f"assert all(globals()[n] is getattr(d, n) for n in {DNV_NAMES!r})\n"
    )


def test_star_import_includes_the_workflow_names():
    _run(f"from {PRESSURE} import *\nassert callable(api_burst_pressure) and DF_BURST > 0\n")


def test_star_import_includes_the_dnv_names():
    _run(
        f"from {PRESSURE} import *\n"
        f"assert all(callable(globals()[n]) for n in {DNV_NAMES!r})\n"
    )


def test_combined_loading_before_any_workflow_reexport():
    # D/t = 25. Burst pressure = 0.9 * (450 + 550) / (25 - 1) = 37.5 MPa.
    _run(
        f"from {PRESSURE} import PipeMaterial, api_combined_loading_internal_check\n"
        "mat = PipeMaterial('steel', 450, 550)\n"
        "result = api_combined_loading_internal_check(10, 0, 0, 0, 0.25, 0.01, mat)\n"
        "assert abs(result['p_b'] - 37.5) < 1e-10\n"
    )
