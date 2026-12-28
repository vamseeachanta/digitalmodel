# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Module report reviewed revisions must be commits of main (#8557).

A squash merge leaves the pull request branch commits out of main, so a report
that names one fails in any checkout holding only main's history. Each report
here must name an ancestor of ``refs/remotes/origin/main`` (skip if unavailable) that
holds every reviewed package source (``src/``) byte for byte. Structural analysis
records both the original calculation baseline and today's package hashes
(#8978, #8730). Verify each set at its own revision. The builder and the
report test are bound too, but they change when the revision is repinned, so
only the package bytes are compared. For reports with one set of digests,
a change that main does not hold yet is verified after merge.
foam_system has its own test; technical_safety is repinned in its own change;
tug joined in #8532.
Kept out of the report tests because those files are bound sources.
"""
import hashlib
import importlib.util
import json
import re
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
MAIN = "refs/remotes/origin/main"
FULL_SHA = re.compile(r"[0-9a-f]{40}")
REPORTS = ("capping_stack", "parachute", "structural_analysis", "subsea_trees_connectors", "tug")


def kit():
    path = ROOT / "scripts/reports/module_report_kit.py"
    spec = importlib.util.spec_from_file_location("revision_on_main_kit", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def builder_revision(report):
    text = (ROOT / f"scripts/reports/build_{report}_module_report.py").read_text(encoding="utf-8")
    found = re.findall(r'^REVIEWED_REVISION = "([^"]*)"$', text, flags=re.M)
    assert len(found) == 1, f"{report} builder must set REVIEWED_REVISION once"
    return found[0]


def package_sources(manifest):
    sources = manifest["sources"] if isinstance(manifest.get("sources"), dict) else {}
    return {path: digest for path, digest in sources.items() if path.startswith("src/")}


def holds(git, ref, sources):
    for path, digest in sources.items():
        shown = git("show", f"{ref}:{path}")
        if shown.returncode or hashlib.sha256(shown.stdout).hexdigest() != digest:
            return False
    return True


@pytest.mark.parametrize("report", REPORTS)
def test_reviewed_revision_is_on_main_and_holds_the_package_bytes(report):
    git = kit()._git
    manifest = json.loads((ROOT / f"docs/reports/modules/{report}/manifest.json").read_text(encoding="utf-8"))
    revision = manifest["reviewed_source_revision"]
    assert revision == builder_revision(report), "manifest revision differs from the builder"
    assert isinstance(revision, str) and FULL_SHA.fullmatch(revision), revision
    sources = package_sources(manifest)
    assert sources, f"{report} binds no package source"
    if report == "structural_analysis":
        # Check the manifest contract even when history is unavailable.
        required = {"reviewed_sources", "changed_since_review", "sources_differing_from_baseline"}
        assert required <= manifest.keys(), f"missing structural fields: {required - manifest.keys()}"
    reviewed = manifest.get("reviewed_sources", sources)
    assert reviewed.keys() == sources.keys(), "review must cover every package source"
    changed = {path for path in sources if sources[path] != reviewed[path]}
    assert changed == set(manifest.get("changed_since_review", []))
    if report == "structural_analysis":
        differences = manifest["sources_differing_from_baseline"]
        assert changed == {path for path in differences if path.startswith("src/")}
        assert holds(git, "HEAD", sources), "current package hashes differ from HEAD"
    if git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
        pytest.skip("shallow checkout cannot prove ancestry")
    if git("rev-parse", "--verify", "--quiet", MAIN).returncode:
        pytest.skip("origin/main is unavailable, cannot prove ancestry")
    if report != "structural_analysis" and not holds(git, MAIN, sources):
        pytest.skip(f"this change binds package bytes {MAIN} does not hold yet")
    assert git("merge-base", "--is-ancestor", revision, MAIN).returncode == 0, \
        f"{revision} is not an ancestor of {MAIN}"
    assert holds(git, revision, reviewed), f"{revision} does not hold the reviewed package bytes"


def test_missing_main_cannot_certify_a_branch_commit(monkeypatch):
    from types import SimpleNamespace

    def no_main(*args):
        return SimpleNamespace(returncode=int(MAIN in args), stdout=b"false")

    monkeypatch.setitem(globals(), "kit", lambda: SimpleNamespace(_git=no_main))
    monkeypatch.setitem(globals(), "holds", lambda *args: True)
    with pytest.raises(pytest.skip.Exception, match="origin/main"):
        test_reviewed_revision_is_on_main_and_holds_the_package_bytes("capping_stack")


def test_foam_rebind_preserves_criteria_library_revision():
    directory = ROOT / "docs/reports/modules/foam_system"
    changes = json.loads((directory / "changes.json").read_text(encoding="utf-8"))
    entries = {row["revision"]: row["change"] for row in changes}
    assert "criteria_library" in entries["F"]
    assert "31423c7e" in entries["G"]
