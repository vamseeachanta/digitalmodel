"""Issue 2155: structural findings that are not identifiers stay cleared.

Each line below matched a structural rule of the identifier checker without
naming anything private: a placeholder workspace drive in an example config,
this repository's own public SSH remote, a versioned file name, OrcaFlex YAML
text and synthetic UNC strings in a path-pattern test. Each line now carries
the documented ``identifier-gate: example`` marker, which skips the structural
rules for that line only; denied names are still checked on it.
"""

from __future__ import annotations

import subprocess
import sys
from pathlib import Path

import pytest

REPO = Path(__file__).resolve().parents[2]
CHECKER = REPO / "scripts" / "legal" / "check_identifiers.py"

FILES = [
    "config/solver-queue/hosts.example.yaml",
    "tests/solver/test_solver_queue.py",
    "tests/workflows/test_registry_versioning.py",
    "tests/solvers/orcaflex/test_parameterised_model.py",
    "tests/legal/test_published_pages_have_no_internal_paths.py",
]

pytestmark = pytest.mark.skipif(not CHECKER.exists(), reason="identifier checker not installed")


@pytest.mark.parametrize("path", FILES)
def test_file_has_no_identifier_findings(path):
    out = subprocess.run(
        [sys.executable, str(CHECKER), path],
        cwd=REPO, capture_output=True, text=True, encoding="utf-8", errors="replace",
    )
    assert "scanned 1 file" in out.stdout
    assert out.returncode == 0, out.stdout


def test_marker_does_not_clear_a_real_finding_on_an_unmarked_line(tmp_path):
    sample = tmp_path / "sample.yaml"
    sample.write_text(
        "a: 'D:" + "\\workspace'  # identifier-gate: " + "example\n"
        "b: 'D:" + "\\workspace'\n",
        encoding="utf-8",
    )
    out = subprocess.run(
        [sys.executable, str(CHECKER), str(sample)],
        cwd=REPO, capture_output=True, text=True, encoding="utf-8", errors="replace",
    )
    assert out.returncode == 1, out.stdout
    assert out.stdout.count("[mapped-drive-path]") == 1
