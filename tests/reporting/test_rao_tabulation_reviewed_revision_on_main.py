# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""The rao_tabulation report's reviewed revision must be a commit of main (#8817).

A round of #8817 named d2b1b338, a commit of the pull request branch that a
squash merge leaves out of main, and dropped the qualifier "with the
correction of this report" although that commit did not hold the bound
bytes. The revision must be an ancestor of ``refs/remotes/origin/main``
(skip if unavailable or shallow). If it holds every bound source byte for
byte, the full check runs; otherwise the report must say that it reviews the
revision with its own correction. Kept out of the report test because that
file is a bound source.
"""
import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports/modules/rao_tabulation"
SCRIPT = ROOT / "scripts/reports/build_rao_tabulation_module_report.py"
MAIN = "refs/remotes/origin/main"
QUALIFIER = "with the correction of this report"


def builder():
    spec = importlib.util.spec_from_file_location("rao_tabulation_report_revision", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def holds_bound_bytes(kit, ref, manifest):
    for path, digest in manifest["sources"].items():
        shown = kit._git("show", f"{ref}:{path}")
        if shown.returncode or hashlib.sha256(shown.stdout).hexdigest() != digest:
            return False
    return True


def test_reviewed_revision_is_on_main_and_described_truthfully():
    module = builder()
    kit = module.kit
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    revision = manifest["reviewed_source_revision"]
    assert revision == module.SPEC.reviewed_revision, "manifest revision differs from the builder"
    if kit._git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
        pytest.skip("shallow checkout cannot prove ancestry")
    if kit._git("rev-parse", "--verify", "--quiet", MAIN).returncode:
        pytest.skip("origin/main is unavailable, cannot prove ancestry")
    assert kit._git("merge-base", "--is-ancestor", revision, MAIN).returncode == 0, \
        f"{revision} is not an ancestor of {MAIN}"
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    sentence = f"Reviewed source revision: <code>{revision}</code>"
    assert sentence in page
    if holds_bound_bytes(kit, revision, manifest):
        kit.check_reviewed_revision(module.SPEC, manifest)
    else:
        assert f"{sentence} {QUALIFIER}." in page, \
            f"{revision} does not hold the bound bytes, so the report must say '{QUALIFIER}'"
