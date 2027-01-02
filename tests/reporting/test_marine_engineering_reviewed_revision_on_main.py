# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Verify the marine engineering review on main and the delivered build (#7849).

A squash merge discards branch commits. Keep the reviewed baseline on main
and verify the current sources at HEAD, as for the plate capacity report.
Only the shared validator changed since the review at fcba79c8 (#6557).
The report test itself is a bound source, so these checks live separately.
"""
import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
MANIFEST = ROOT / "docs/reports/modules/marine_engineering/manifest.json"
SCRIPT = ROOT / "scripts/reports/build_marine_engineering_module_report.py"
MAIN = "refs/remotes/origin/main"


def builder():
    spec = importlib.util.spec_from_file_location("marine_engineering_report_revision", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def main_ref(kit):
    return MAIN if kit._git("rev-parse", "--verify", "--quiet", MAIN).returncode == 0 else "HEAD"


def holds_bound_bytes(kit, ref, manifest):
    for path, digest in manifest["sources"].items():
        shown = kit._git("show", f"{ref}:{path}")
        if shown.returncode or hashlib.sha256(shown.stdout).hexdigest() != digest:
            return False
    return True


def reviewed_manifest(manifest):
    """Pin both validator versions independently of the generated manifest."""
    validator = "src/digitalmodel/common/validate.py"
    sources = manifest["sources"].copy()
    assert sources[validator] == "57eb1007ad8009e1d1b697097da1bf2508069c3a792330dcb6f6e2b7b95d590c"
    sources[validator] = "400b14efc4da912ebb465ff4c60b07bf57c6f3ea6a46240b0a5f122fb837a835"
    return dict(manifest, sources=sources)


def test_reviewed_revision_is_on_main_and_holds_the_bound_bytes():
    module = builder()
    kit = module.kit
    manifest = json.loads(MANIFEST.read_text(encoding="utf-8"))
    if kit._git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
        pytest.skip("shallow checkout cannot prove ancestry")
    ref = main_ref(kit)
    manifest = reviewed_manifest(manifest)
    revision = manifest["reviewed_source_revision"]
    assert isinstance(revision, str) and kit.FULL_SHA.fullmatch(revision), revision
    assert kit._git("merge-base", "--is-ancestor", revision, ref).returncode == 0, \
        f"{revision} is not an ancestor of {ref}. Rebuild with a main commit holding the bound sources."
    kit.check_reviewed_revision(module.SPEC, manifest)
    # The kit checks SPEC.sources. The manifest also binds the report test and style files.
    assert holds_bound_bytes(kit, revision, manifest), f"{revision} differs from the manifest"


def test_reviewed_revision_is_in_this_branch_and_binds_every_source_and_the_builder():
    """Check the reviewed ancestor and every source used by this build (#8848)."""
    module = builder()
    kit = module.kit
    manifest = json.loads(MANIFEST.read_text(encoding="utf-8"))
    if kit._git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
        pytest.skip("shallow checkout cannot prove ancestry")
    revision = manifest["reviewed_source_revision"]
    assert kit._git("merge-base", "--is-ancestor", revision, "HEAD").returncode == 0, \
        f"{revision} is not an ancestor of HEAD"
    kit.check_reviewed_revision(module.SPEC, reviewed_manifest(manifest))
    assert holds_bound_bytes(kit, "HEAD", manifest), "HEAD differs from the build manifest"
    assert set(module.SPEC.sources) <= set(manifest["sources"])
    assert manifest["generator"] == module.SPEC.builder
    for key, path in (("generator_sha256", manifest["generator"]), ("kit_sha256", manifest["kit"])):
        digest = hashlib.sha256((ROOT / path).read_bytes()).hexdigest()
        assert digest == manifest[key], f"{path} has SHA-256 {digest[:12]}, manifest binds {manifest[key][:12]}"
