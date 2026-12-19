"""Either pipeline pressure module can be imported first (no circular ImportError)."""

import subprocess
import sys

import pytest


@pytest.mark.parametrize(
    "first",
    [
        "digitalmodel.subsea.pipeline.pipeline_pressure_workflow",
        "digitalmodel.subsea.pipeline.pipeline_pressure",
    ],
)
def test_import_order(first):
    code = (
        f"import {first}\n"
        "from digitalmodel.subsea.pipeline.pipeline_pressure import DF_BURST, api_burst_pressure\n"
        "from digitalmodel.subsea.pipeline.pipeline_pressure_workflow import api_burst_pressure as b\n"
        "assert api_burst_pressure is b and DF_BURST == 0.72\n"
    )
    subprocess.run([sys.executable, "-c", code], check=True)
