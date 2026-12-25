"""Guard: the public tree holds no fixture folder or text marked as real field data.

Public fixtures are synthetic or published data. The test fails when

- any tracked path has a ``test_data/real_*`` folder or file under ``tests/``, or
- any tracked path, or the text of any tracked file, carries the marker
  ``real`` + ``_inspection`` (the name of the field-data fixture folder this
  guard was written against).

The marker is assembled at run time so that this file does not match itself.
"""

from __future__ import annotations

import fnmatch
import subprocess
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MARKER = "real" + "_inspection"
REAL_FIXTURE_GLOBS = ("tests/*test_data/real_*", "tests/**/test_data/real_*")


def _tracked_paths(root: Path) -> list[str]:
    run = subprocess.run(
        ["git", "-C", str(root), "ls-files", "-z"],
        capture_output=True, check=True,
    )
    return [p for p in run.stdout.decode("utf-8", "surrogateescape").split("\0") if p]


def _files_with_text(root: Path, needle: str) -> list[str]:
    # -I skips binary files; exit status 1 means no match.
    run = subprocess.run(
        ["git", "-C", str(root), "grep", "-l", "-I", "-F", "-i", "-e", needle, "--"],
        capture_output=True, text=True,
    )
    assert run.returncode in (0, 1), run.stderr
    return sorted(run.stdout.split())


def real_data_paths(paths: list[str]) -> list[str]:
    """Paths under tests/**/test_data/real_* or paths carrying the marker."""
    return sorted(
        p for p in paths
        if any(fnmatch.fnmatch(p, g) or fnmatch.fnmatch(p, g + "/*") for g in REAL_FIXTURE_GLOBS)
        or MARKER in p.lower()
    )


def test_no_real_data_fixture_paths_in_public_tree():
    found = real_data_paths(_tracked_paths(ROOT))
    assert not found, f"real-data fixture paths in the public tree: {found[:20]}"


def test_no_text_carries_the_real_data_marker():
    found = _files_with_text(ROOT, MARKER)
    assert not found, f"files whose text names the real-data fixture marker: {found[:20]}"


def test_detector_flags_real_fixture_paths():
    assert real_data_paths([
        "tests/asset_integrity/test_data/real_scans/grid.csv",
        "tests/x/y/test_data/real_register.csv",
        "docs/" + MARKER + "/a.csv",
        "tests/asset_integrity/test_data/synthetic_riser_inspection/grid.csv",
        "tests/asset_integrity/test_data/surreal.csv",
    ]) == sorted([
        "tests/asset_integrity/test_data/real_scans/grid.csv",
        "tests/x/y/test_data/real_register.csv",
        "docs/" + MARKER + "/a.csv",
    ])
