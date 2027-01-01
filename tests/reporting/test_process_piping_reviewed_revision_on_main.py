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
from dataclasses import replace
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
MANIFEST = ROOT / "docs/reports/modules/process_piping/manifest.json"
SCRIPT = ROOT / "scripts/reports/build_process_piping_module_report.py"
MAIN = "refs/remotes/origin/main"


def builder():
    spec = importlib.util.spec_from_file_location("process_piping_report_revision", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def main_ref(kit):
    """Main's tip: origin/main when this checkout has it, else HEAD."""
    return MAIN if kit._git("rev-parse", "--verify", "--quiet", MAIN).returncode == 0 else "HEAD"


def holds_bound_bytes(kit, ref, manifest, field="sources"):
    """True when every digest in ``manifest[field]`` matches the file at ``ref``.

    ``field`` is "sources" for the bytes this build binds, or "reviewed_sources"
    for the bytes at the reviewed revision (#8748).
    """
    for path, digest in manifest[field].items():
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


def test_reviewed_revision_holds_every_manifest_source():
    """The revision shown to readers must hold every source bound by the manifest."""
    module = builder()
    kit = module.kit
    manifest = json.loads(MANIFEST.read_text(encoding="utf-8"))
    sources = kit.all_sources(module.SPEC)
    assert set(manifest["sources"]) == set(sources)
    assert manifest["reviewed_source_revision"] == module.SPEC.reviewed_revision
    page = MANIFEST.with_name("index.html").read_text(encoding="utf-8")
    assert f"Reviewed source revision: <code>{module.SPEC.reviewed_revision}</code>" in page
    # The shared revision check normally reads only the package files in SPEC.sources.
    try:
        kit.check_reviewed_revision(replace(module.SPEC, sources=sources),
                                    dict(manifest, sources=manifest["reviewed_sources"]))
    except LookupError as error:
        pytest.skip(str(error))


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
    kit.check_reviewed_revision(module.SPEC, dict(manifest, sources=manifest["reviewed_sources"]))


def test_9633_merged_sources_on_main():
    """Check the #9618 squash against the report even if main's files later change."""
    kit = builder().kit
    manifest = json.loads(MANIFEST.read_text(encoding="utf-8"))
    revision = "57a051936feb79f0002e276e265b0e1eae996193"
    assert manifest["reviewed_source_revision"] == revision
    assert len(manifest["sources"]) == 16
    if kit._git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
        pytest.skip("shallow checkout cannot prove ancestry")
    if main_ref(kit) != MAIN:
        pytest.skip("origin/main is unavailable")
    check_revision_on_main(kit, manifest, MAIN)
    assert holds_bound_bytes(kit, revision, manifest, "reviewed_sources"), \
        f"{revision} differs from the manifest's reviewed_sources"
    assert manifest["changed_since_review"] == sorted(
        path for path, digest in manifest["sources"].items()
        if manifest["reviewed_sources"][path] != digest)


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
