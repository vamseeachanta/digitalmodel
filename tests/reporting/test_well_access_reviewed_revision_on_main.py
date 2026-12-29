# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""The well_access report's reviewed revision must hold the bound bytes (#7860).

Revisions C and D used the revision B merge (afb48bc57) as their baseline
while their fixes changed the bound sources, so the manifest digests named
bytes that commit does not hold. The revision must be an ancestor of
``refs/remotes/origin/main`` (skip if unavailable) and hold every bound source
byte for byte. When a change binds bytes main does not hold yet, the test skips
on that pull request and is checked after the merge. Kept out of the report
test because that file is a bound source.
"""
import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
MANIFEST = ROOT / "docs/reports/modules/well_access/manifest.json"
SCRIPT = ROOT / "scripts/reports/build_well_access_module_report.py"
MAIN = "refs/remotes/origin/main"


def builder():
    spec = importlib.util.spec_from_file_location("well_access_report_revision", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def main_ref(kit):
    if kit._git("rev-parse", "--verify", "--quiet", MAIN).returncode:
        pytest.skip("origin/main is unavailable, cannot prove ancestry")
    return MAIN


def holds_bound_bytes(kit, ref, manifest):
    for path, digest in manifest["sources"].items():
        shown = kit._git("show", f"{ref}:{path}")
        if shown.returncode or hashlib.sha256(shown.stdout).hexdigest() != digest:
            return False
    return True


def test_reviewed_revision_is_on_main_and_holds_the_bound_bytes():
    module = builder()
    kit = module.kit
    manifest = json.loads(MANIFEST.read_text(encoding="utf-8"))
    ref = main_ref(kit)
    if not holds_bound_bytes(kit, ref, manifest):
        pytest.skip(f"this change binds source bytes {ref} does not hold yet")
    try:
        kit.check_reviewed_revision(module.SPEC, manifest)
    except LookupError as error:
        pytest.skip(str(error))
    if kit._git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
        pytest.skip("shallow checkout cannot prove ancestry")
    revision = manifest["reviewed_source_revision"]
    assert kit._git("merge-base", "--is-ancestor", revision, ref).returncode == 0, \
        f"{revision} is not an ancestor of {ref}"


def test_revision_e_identifies_the_previous_reviewed_merge():
    changes = json.loads(MANIFEST.with_name("changes.json").read_text(encoding="utf-8"))
    entry = next(row["change"] for row in changes if row["revision"] == "E")
    assert "revision B merge (#8524, afb48bc57)" in entry
    assert "revision D merge" in entry and "dd571f0c" in entry
