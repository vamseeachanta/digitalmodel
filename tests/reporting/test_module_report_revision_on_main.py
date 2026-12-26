# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""A module report's reviewed revision must be a commit on main (#8532).

A squash merge drops the branch commits, so a manifest that names one fails
check_reviewed_revision in CI, where only main's history is fetched. A local
clone may still hold the dropped commit, so the byte check alone passes here;
this test asks git whether the revision is an ancestor of HEAD.
"""
import json
import subprocess
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
MANIFESTS = sorted((ROOT / "docs/reports/modules").glob("*/manifest.json"))
# Reports whose revision is not yet on main; follow-up issue #8557 fixes them.
# strict=True: each entry must be removed once its report names a main commit.
PENDING = {"capping_stack", "foam_system", "parachute", "structural_analysis",
           "subsea_trees_connectors", "technical_safety"}


def _git(*args):
    return subprocess.run(["git", "-C", str(ROOT), *args], capture_output=True, text=True)


def _cases():
    for path in MANIFESTS:
        revision = json.loads(path.read_text(encoding="utf-8")).get("reviewed_source_revision")
        if revision is None:
            continue
        marks = [pytest.mark.xfail(strict=True, reason="#8557")] if path.parent.name in PENDING else []
        yield pytest.param(revision, id=path.parent.name, marks=marks)


@pytest.mark.parametrize("revision", list(_cases()))
def test_reviewed_revision_is_on_main(revision):
    if _git("rev-parse", "--is-shallow-repository").stdout.strip() == "true":
        pytest.skip("shallow checkout: ancestry cannot be decided")
    result = _git("merge-base", "--is-ancestor", revision, "HEAD")
    assert result.returncode == 0, (
        f"reviewed revision {revision} is not an ancestor of HEAD; name the "
        "squash-merge commit on main that holds the bound bytes")
