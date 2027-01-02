# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""The process_piping report's reviewed revision must be a commit of main (#7204).

A branch commit is dropped when its PR is squash-merged, so a clone of main
cannot find it and check_reviewed_revision fails there. The revision must be an
ancestor of main's tip, not of HEAD: on a pull request HEAD is the merge ref, and
every branch commit of that PR is an ancestor of it, so a HEAD test passes the
fault. Main's tip is ``refs/remotes/origin/main``, which the PR gate's history
step fetches; when that ref is absent (a checkout with no origin remote) HEAD is
used. A local clone should fetch main first: a stale origin/main can make the
test skip or fail there.

The reviewed baseline and build have separate digests. Check the baseline
against main even while the branch contains changes awaiting review.

The test calls check_reviewed_revision, so fast_gate.needs_history fetches the
history for its shard.
"""
import hashlib
import importlib.util
import json
from dataclasses import replace
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_process_piping_module_report.py"
MAIN = "refs/remotes/origin/main"


def builder():
    spec = importlib.util.spec_from_file_location("process_piping_report_revision", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def delivered():
    """The built report files: the report folder commits only README.md and history rows."""
    module = builder()
    return module.kit.delivered(module.SPEC, module.build)


def main_ref(kit):
    """Main's tip: origin/main when this checkout has it, else HEAD."""
    return MAIN if kit._git("rev-parse", "--verify", "--quiet", MAIN).returncode == 0 else "HEAD"


def holds_bound_bytes(kit, ref, manifest):
    """True when every source the manifest binds has the bound bytes at ``ref``."""
    for path, digest in manifest["sources"].items():
        shown = kit._git("show", f"{ref}:{path}")
        if shown.returncode or hashlib.sha256(shown.stdout).hexdigest() != digest:
            return False
    return True


def check_revision_on_main(kit, manifest, ref):
    """Assert the manifest's revision is a full SHA and an ancestor of ``ref``.

    Accepted input: ``manifest["reviewed_source_revision"]`` is a full lowercase
    40-hex SHA string. A missing key, None, NaN, a number, "", "HEAD" or a short
    SHA raises AssertionError, never TypeError or KeyError.
    """
    revision = manifest.get("reviewed_source_revision")
    assert isinstance(revision, str) and kit.FULL_SHA.fullmatch(revision), \
        f"reviewed revision must be a full lowercase 40-hex SHA, got {revision!r}"
    result = kit._git("merge-base", "--is-ancestor", revision, ref)
    assert result.returncode == 0, \
        f"{revision} is not an ancestor of {ref}; name a commit of main that holds the bound bytes"


def reviewed_manifest():
    """Check the current delivery independently of the reviewed main revision."""
    manifest = json.loads((delivered() / "manifest.json").read_text(encoding="utf-8"))
    reviewed = manifest["reviewed_sources"]
    assert reviewed.keys() == manifest["sources"].keys()
    changed = []
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path
        if digest != reviewed[path]:
            changed.append(path)
    assert sorted(changed) == manifest["changed_since_review"]
    return dict(manifest, sources=reviewed)


def test_reviewed_revision_holds_every_manifest_source():
    """The revision shown to readers must hold every source bound by the manifest."""
    module = builder()
    kit = module.kit
    manifest = reviewed_manifest()
    sources = kit.all_sources(module.SPEC)
    assert set(manifest["sources"]) == set(sources)
    assert manifest["reviewed_source_revision"] == module.SPEC.reviewed_revision
    page = (delivered() / "index.html").read_text(encoding="utf-8")
    assert f"Reviewed source revision: <code>{module.SPEC.reviewed_revision}</code>" in page
    # The shared revision check normally reads only the package files in SPEC.sources.
    try:
        kit.check_reviewed_revision(replace(module.SPEC, sources=sources), manifest)
    except LookupError as error:
        pytest.skip(str(error))


def test_reviewed_revision_is_an_ancestor_of_main():
    module = builder()
    kit = module.kit
    manifest = reviewed_manifest()
    if kit._git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
        pytest.skip("shallow checkout cannot prove ancestry")
    ref = main_ref(kit)
    check_revision_on_main(kit, manifest, ref)
    kit.check_reviewed_revision(module.SPEC, manifest)


def test_9633_merged_sources_on_main():
    """Check the #9618 squash against the report even if main's files later change."""
    kit = builder().kit
    manifest = reviewed_manifest()
    revision = "57a051936feb79f0002e276e265b0e1eae996193"
    assert manifest["reviewed_source_revision"] == revision
    assert len(manifest["sources"]) == 16
    if kit._git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
        pytest.skip("shallow checkout cannot prove ancestry")
    if main_ref(kit) != MAIN:
        pytest.skip("origin/main is unavailable")
    check_revision_on_main(kit, manifest, MAIN)
    # Replay the first-parent path from the main tip fetched for #9208.
    # The distance stays fixed even as origin/main advances.
    main_at_review = "c92f1c02de4c0edc4e6e7d2786df3b6cfe4c6133"
    ancestor = kit._git("rev-parse", "--verify", f"{main_at_review}~122")
    assert ancestor.returncode == 0, ancestor.stderr
    assert ancestor.stdout.strip() == revision.encode("ascii")
    assert holds_bound_bytes(kit, revision, manifest), f"{revision} differs from the manifest"


@pytest.mark.parametrize("value", [None, float("nan"), 0, True, "", "HEAD", "0a046a9",
                                   "B50BAC21BAD8353805D587417A5EA1AC9F4DB44E", "b50bac21 "])
def test_malformed_revision_is_refused(value):
    kit = builder().kit
    with pytest.raises(AssertionError, match="full lowercase 40-hex SHA"):
        check_revision_on_main(kit, {"reviewed_source_revision": value}, "HEAD")


def test_missing_revision_is_refused():
    kit = builder().kit
    with pytest.raises(AssertionError, match="full lowercase 40-hex SHA"):
        check_revision_on_main(kit, {}, "HEAD")


def test_branch_commit_is_refused():
    """A commit that is not an ancestor of the ref fails: 40 zeros is no commit here."""
    kit = builder().kit
    with pytest.raises(AssertionError, match="not an ancestor"):
        check_revision_on_main(kit, {"reviewed_source_revision": "0" * 40}, "HEAD")
