# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""The newest process_diagrams report revision describes its reviewed commit truthfully (#8505).

Kept outside test_process_diagrams_module_report.py, whose bytes the report binds.
"""
import importlib.util
import subprocess
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_process_diagrams_module_report.py"
MERGE_PHRASE = "merge commit of the pull request"


def builder():
    spec = importlib.util.spec_from_file_location("process_diagrams_report_text", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_latest_revision_text_names_the_reviewed_commit_truthfully():
    module = builder()
    text = module.SPEC.changes[-1]["change"]
    sha = module.SPEC.reviewed_revision
    if "reviewed revision is" not in text:
        pytest.skip("the latest revision does not describe the reviewed commit")
    says_merge = MERGE_PHRASE in text
    if not says_merge:
        assert sha[:8] in text, (sha, text)
    try:
        parents = subprocess.run(["git", "-C", str(ROOT), "log", "-1", "--format=%P", sha],
                                 capture_output=True, text=True, check=True).stdout.split()
    except (OSError, subprocess.CalledProcessError) as error:
        pytest.skip(f"reviewed revision not readable from git: {error}")
    assert says_merge == (len(parents) > 1), (sha, parents, text)
