# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""The foam_system report's reviewed revision must be a commit of main (#8178).

Revision A named 436ead9e, a commit of the pull request branch that the
squash merge a55c07bd left out of main, so the after-merge clone could not
find it. The revision must be an ancestor of ``refs/remotes/origin/main``
(skip if unavailable) and hold every bound source byte for byte. When a change binds
bytes main does not hold yet, the test skips on that pull request and is
checked after the merge. Kept out of the report test because that file is a
bound source.
"""
import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_foam_system_module_report.py"
MAIN = "refs/remotes/origin/main"


def builder():
    spec = importlib.util.spec_from_file_location("foam_system_report_revision", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def delivered():
    """The built report files: the report folder commits only README.md and history rows."""
    module = builder()
    return module.kit.delivered(module.SPEC, module.build)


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
    manifest = json.loads((delivered() / "manifest.json").read_text(encoding="utf-8"))
    if kit._git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
        pytest.skip("shallow checkout cannot prove ancestry")
    ref = main_ref(kit)
    if not holds_bound_bytes(kit, ref, manifest):
        pytest.skip(f"this change binds source bytes {ref} does not hold yet")
    kit.check_reviewed_revision(module.SPEC, manifest)
    revision = manifest["reviewed_source_revision"]
    assert kit._git("merge-base", "--is-ancestor", revision, ref).returncode == 0, \
        f"{revision} is not an ancestor of {ref}"


def test_reviewed_revision_covers_every_package_module():
    """Revision M (#7993): the reviewed revision checks every public module.

    Revision L bound workflow.py only by a digest pin, so the reviewed revision
    did not cover it. Every ``foam_system`` Python module must be a reviewed
    source, so a new module cannot ship outside the check.
    """
    module = builder()
    package = ROOT / module.PACKAGE
    modules = {p.relative_to(ROOT).as_posix() for p in package.glob("*.py")}
    assert modules, "no foam_system modules found"
    assert modules <= set(module.SPEC.sources), sorted(modules - set(module.SPEC.sources))
