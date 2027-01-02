# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""The well_access report's reviewed revision must hold the bound bytes (#7860).

Revisions B to D left the reviewed revision at revision A's commit afb48bc5
while their fixes changed the bound sources, so the manifest digests named
bytes that commit does not hold. The revision must be an ancestor of
``refs/remotes/origin/main`` (skip if unavailable) and hold every bound source
byte for byte. Check the named revision even if the PR also changes an input
that main does not hold yet (#7331). Kept out of the report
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
    # A pull request changing a bound source keeps the reviewed digests (#9788).
    for path, digest in kit.reviewed_digests(manifest)[0].items():
        shown = kit._git("show", f"{ref}:{path}")
        if shown.returncode or hashlib.sha256(shown.stdout).hexdigest() != digest:
            return False
    return True


def test_reviewed_revision_is_on_main_and_holds_the_bound_bytes():
    module = builder()
    kit = module.kit
    manifest = json.loads(MANIFEST.read_text(encoding="utf-8"))
    ref = main_ref(kit)
    # KeyError is a LookupError. Check both required fields before the shallow-history skip.
    assert "reviewed_source_revision" in manifest, "the manifest names no reviewed revision"
    assert isinstance(manifest.get("sources"), dict) and manifest["sources"], "the manifest binds no sources"
    try:
        kit.check_reviewed_revision(module.SPEC, manifest)
    except LookupError as error:
        pytest.skip(str(error))
    if kit._git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
        pytest.skip("shallow checkout cannot prove ancestry")
    revision = manifest["reviewed_source_revision"]
    assert kit._git("merge-base", "--is-ancestor", revision, ref).returncode == 0, \
        f"{revision} is not an ancestor of {ref}"
    assert holds_bound_bytes(kit, revision, manifest), f"{revision} differs from the manifest"


@pytest.mark.parametrize("field,reason", [
    ("reviewed_source_revision", "names no reviewed revision"),
    ("sources", "binds no sources"),
])
def test_missing_review_field_fails_rather_than_skips(tmp_path, monkeypatch, field, reason):
    """Neither missing field may be mistaken for an unavailable Git revision."""
    manifest = json.loads(MANIFEST.read_text(encoding="utf-8"))
    del manifest[field]
    stripped = tmp_path / "manifest.json"
    stripped.write_text(json.dumps(manifest), encoding="utf-8")
    monkeypatch.setitem(globals(), "MANIFEST", stripped)
    monkeypatch.setitem(globals(), "main_ref", lambda kit: MAIN)
    try:
        with pytest.raises(AssertionError, match=reason):
            test_reviewed_revision_is_on_main_and_holds_the_bound_bytes()
    except pytest.skip.Exception:
        pytest.fail(f"missing {field} skipped the revision check")
