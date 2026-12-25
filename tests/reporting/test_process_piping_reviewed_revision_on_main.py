# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""The process_piping report's reviewed revision must survive a squash merge (#7204).

A branch commit is dropped when its PR is squash-merged, so a clone of main
cannot find it and check_reviewed_revision fails. The revision must be an
ancestor of HEAD. Kept out of the report test because that file is a bound
source: editing it would change the digest the revision must hold.
"""
import json
import subprocess
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
MANIFEST = ROOT / "docs/reports/modules/process_piping/manifest.json"


def _git(*args):
    return subprocess.run(["git", "-C", str(ROOT), *args], capture_output=True, check=False)


def test_reviewed_revision_is_an_ancestor_of_head():
    revision = json.loads(MANIFEST.read_text(encoding="utf-8"))["reviewed_source_revision"]
    if _git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
        pytest.skip("shallow checkout cannot prove ancestry")
    result = _git("merge-base", "--is-ancestor", revision, "HEAD")
    assert result.returncode == 0, f"{revision} is not an ancestor of HEAD"
