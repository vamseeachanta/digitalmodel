# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""The technical_safety report's reviewed revision must be a commit of main (#8540).

A branch commit is dropped when its PR is squash-merged, so a clone of main
cannot find it and check_reviewed_revision fails there. The revision must be an
ancestor of main's tip, not of HEAD: on a pull request HEAD is the merge ref, and
every branch commit of that PR is an ancestor of it, so a HEAD test passes the
fault. Main's tip is ``refs/remotes/origin/main``, which the PR gate's history
step fetches. The test skips if that ref is absent. A local clone should
fetch main first. A stale origin/main can make the
test skip or fail there.

Limit, by design: when a change binds source bytes that main does not hold yet,
no main commit can hold them before the merge, so the test skips on that pull
request and detects the fault after the merge: in the "Main after merge" run
(main-after-merge.yml), which reruns the merge commit's fast-gate selection on
every push to main and fetches main's history for it, and in the nightly Full
Matrix Sweep (full-matrix-sweep.yml). A change that binds bytes main already
holds is checked before the merge.

The test calls check_reviewed_revision, so fast_gate.needs_history fetches the
history for its shard. Kept out of the report test because that file is a bound
source: editing it would change the digest the revision must hold.
"""
import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
MANIFEST = ROOT / "docs/reports/modules/technical_safety/manifest.json"
SCRIPT = ROOT / "scripts/reports/build_technical_safety_module_report.py"
MAIN = "refs/remotes/origin/main"


def builder():
    spec = importlib.util.spec_from_file_location("technical_safety_report_revision", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def main_ref(kit):
    """A branch checkout alone cannot establish membership in main."""
    if kit._git("rev-parse", "--verify", "--quiet", MAIN).returncode:
        pytest.skip("origin/main is unavailable, cannot prove ancestry")
    return MAIN


def holds_bound_bytes(kit, ref, manifest):
    """True when every source the manifest binds has the bound bytes at ``ref``."""
    sources = manifest.get("sources")
    assert isinstance(sources, dict) and sources, "expected nonempty manifest sources"
    # A pull request changing a bound source keeps the reviewed digests (#9788).
    for path, digest in kit.reviewed_digests(manifest)[0].items():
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
    # merge-base peels annotated tags, whose objects a no-tags fetch can omit.
    assert kit._git("cat-file", "-t", revision).stdout.strip() == b"commit", \
        f"{revision} does not identify a commit object"
    result = kit._git("merge-base", "--is-ancestor", revision, ref)
    assert result.returncode == 0, \
        f"{revision} is not an ancestor of {ref}; name a commit of main that holds the bound bytes"


def test_reviewed_revision_is_an_ancestor_of_main():
    module = builder()
    kit = module.kit
    manifest = json.loads(MANIFEST.read_text(encoding="utf-8"))
    if kit._git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
        pytest.skip("shallow checkout cannot prove ancestry")
    ref = main_ref(kit)
    if not holds_bound_bytes(kit, ref, manifest):
        pytest.skip(f"this change binds source bytes {ref} does not hold yet; "
                    "ancestry is checked after the merge, in the Main after merge run")
    check_revision_on_main(kit, manifest, ref)
    kit.check_reviewed_revision(module.SPEC, manifest)


@pytest.mark.parametrize("value", [None, float("nan"), 0, -1, 10**100, True, "", "HEAD",
                                   "0a046a9", "a" * 39, "a" * 41,
                                   "B50BAC21BAD8353805D587417A5EA1AC9F4DB44E", "b50bac21 "])
def test_malformed_revision_is_refused(value):
    kit = builder().kit
    with pytest.raises(AssertionError, match="full lowercase 40-hex SHA"):
        check_revision_on_main(kit, {"reviewed_source_revision": value}, "HEAD")


def test_missing_revision_is_refused():
    kit = builder().kit
    with pytest.raises(AssertionError, match="full lowercase 40-hex SHA"):
        check_revision_on_main(kit, {}, "HEAD")


@pytest.mark.parametrize("sources", [{}, None, float("nan"), True, "", "text", 0, -1, 10**100])
def test_invalid_sources_cannot_prove_a_match(sources):
    with pytest.raises(AssertionError, match="sources"):
        holds_bound_bytes(builder().kit, "HEAD", {"sources": sources})


def test_unknown_commit_is_refused():
    with pytest.raises(AssertionError, match="commit object"):
        check_revision_on_main(builder().kit, {"reviewed_source_revision": "0" * 40}, "HEAD")


@pytest.fixture
def history(tmp_path, monkeypatch):
    kit = builder().kit
    monkeypatch.setattr(kit, "ROOT", tmp_path)

    def git(*args):
        result = kit._git("-c", "user.name=Test", "-c", "user.email=test@example.org", *args)
        result.check_returncode()
        return result.stdout.decode().strip()

    git("init", "-q", "-b", "feature")
    git("commit", "--allow-empty", "-qm", "base")
    return kit, git


def test_missing_main_cannot_substitute_branch_head(history):
    kit, _ = history
    with pytest.raises(pytest.skip.Exception, match="origin/main"):
        main_ref(kit)


def test_tag_of_main_commit_is_refused(history):
    kit, git = history
    git("update-ref", MAIN, "HEAD")
    git("tag", "-a", "review", "-m", "review")
    with pytest.raises(AssertionError, match="commit"):
        check_revision_on_main(kit, {"reviewed_source_revision": git("rev-parse", "review")}, MAIN)


def test_branch_commit_is_refused(history):
    kit, git = history
    git("update-ref", MAIN, "HEAD")
    git("commit", "--allow-empty", "-qm", "branch only")
    with pytest.raises(AssertionError, match="not an ancestor"):
        check_revision_on_main(kit, {"reviewed_source_revision": git("rev-parse", "HEAD")}, main_ref(kit))
