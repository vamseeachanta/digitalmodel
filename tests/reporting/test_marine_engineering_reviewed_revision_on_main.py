# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""The marine_engineering report's reviewed revision must hold the bound bytes (#7849).

Revision B named a21ee9dc, the base of its branch, where
``spread_mooring_screen.py`` still had its revision A bytes, so
check_reviewed_revision failed. The revision must be a commit of main (an
ancestor of ``refs/remotes/origin/main``, else HEAD) that holds every reviewed
source byte for byte. The build also binds the current files separately.
Kept out of the report test because that file is a bound source.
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
    reviewed = manifest["reviewed_sources"]
    current = manifest["sources"]
    assert reviewed.keys() == current.keys()
    changed = sorted(path for path in reviewed if reviewed[path] != current[path])
    assert changed == manifest["changed_since_review"] == [
        "src/digitalmodel/marine_ops/marine_engineering/calm_buoy_fatigue.py",
        "tests/marine_ops/marine_engineering/test_calm_buoy_fatigue_inputs_7849.py",
    ]
    for path, digest in current.items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path
    return dict(manifest, sources=reviewed)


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
    """Check the current branch as well as the main review baseline (#8848).

    The reviewed revision must be an ancestor of HEAD and hold every reviewed
    SPEC source byte for byte. The manifest's generator and kit digests must match
    the merged builder and kit, so the delivered report comes from this tree.
    """
    module = builder()
    kit = module.kit
    manifest = json.loads(MANIFEST.read_text(encoding="utf-8"))
    if kit._git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
        pytest.skip("shallow checkout cannot prove ancestry")
    revision = manifest["reviewed_source_revision"]
    assert kit._git("merge-base", "--is-ancestor", revision, "HEAD").returncode == 0, \
        f"{revision} is not an ancestor of HEAD"
    kit.check_reviewed_revision(module.SPEC, reviewed_manifest(manifest))
    assert set(module.SPEC.sources) <= set(manifest["sources"])
    assert manifest["generator"] == module.SPEC.builder
    for key, path in (("generator_sha256", manifest["generator"]), ("kit_sha256", manifest["kit"])):
        digest = hashlib.sha256((ROOT / path).read_bytes()).hexdigest()
        assert digest == manifest[key], f"{path} has SHA-256 {digest[:12]}, manifest binds {manifest[key][:12]}"
