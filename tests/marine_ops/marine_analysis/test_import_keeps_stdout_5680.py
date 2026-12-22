"""Importing marine_analysis must not close stdout/stderr (#5680) or edit sys.path (#5695).

Two example/runner modules used to re-wrap ``sys.stdout`` in a new
``io.TextIOWrapper`` at import time. When the first wrapper was garbage
collected it closed the shared buffer, so the next ``print`` raised
``ValueError: I/O operation on closed file``. Under pytest a
``'pytest' not in sys.modules`` guard hid the bug, so these checks run the
import in a fresh interpreter, outside pytest.
"""

from __future__ import annotations

import os
import subprocess
import sys
from pathlib import Path

import pytest

SRC = Path(__file__).resolve().parents[3] / "src"

MODULES = [
    "digitalmodel.marine_ops.marine_analysis",
    "digitalmodel.marine_ops.marine_analysis.validation",
    "digitalmodel.marine_ops.marine_analysis.profiling",
    "digitalmodel.marine_ops.marine_analysis.visualization.integration_charts",
    "digitalmodel.marine_ops.marine_analysis.analysis",
    "digitalmodel.marine_ops.marine_analysis.analysis.hydro_usage_example",
    "digitalmodel.marine_ops.marine_analysis.extraction",
    "digitalmodel.marine_ops.marine_analysis.extraction.run_extraction",
]

PROBE = """
import gc, sys
out, err, path = sys.stdout, sys.stderr, list(sys.path)
import {module}
gc.collect()
assert sys.stdout is out, "stdout was replaced on import"
assert sys.stderr is err, "stderr was replaced on import"
# A package folder on sys.path makes 'import parsers' or 'import models'
# resolve to marine_analysis subpackages (#5695).
assert sys.path == path, [p for p in sys.path if p not in path]
print("after import")
sys.stderr.write("stderr ok\\n")
"""


def _env() -> dict[str, str]:
    env = dict(os.environ)
    extra = [str(SRC)]
    if env.get("PYTHONPATH"):
        extra.append(env["PYTHONPATH"])
    env["PYTHONPATH"] = os.pathsep.join(extra)
    # Plain interpreter, as a user script would run: no forced UTF-8 mode.
    env.pop("PYTHONUTF8", None)
    env.pop("PYTHONIOENCODING", None)
    return env


@pytest.mark.parametrize("module", MODULES)
def test_import_then_print_in_fresh_interpreter(module: str) -> None:
    proc = subprocess.run(
        [sys.executable, "-c", PROBE.format(module=module)],
        capture_output=True,
        env=_env(),
        timeout=300,
    )
    stdout = proc.stdout.decode("utf-8", "replace")
    stderr = proc.stderr.decode("utf-8", "replace")
    assert proc.returncode == 0, stderr[-2000:]
    assert "after import" in stdout
    assert "stderr ok" in stderr
