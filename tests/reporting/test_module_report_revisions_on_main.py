# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Module report reviewed revisions must be commits of main (#8557).

A squash merge leaves the pull request branch commits out of main, so a report
that names one fails in any checkout holding only main's history. Each report
here must name an ancestor of ``refs/remotes/origin/main`` (skip if unavailable) that
holds every reviewed package source (``src/``) byte for byte. Structural analysis
records separate digests for the reviewed baseline and current sources (#8730).
The builder and report test change when the revision is repinned, so only
the package bytes are compared. When a change binds package bytes main
does not hold yet, the test skips on that pull request and runs after merge.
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
    if git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
        pytest.skip("shallow checkout cannot prove ancestry")
    if git("rev-parse", "--verify", "--quiet", MAIN).returncode:
        pytest.skip("origin/main is unavailable, cannot prove ancestry")
    ref = MAIN
    if not holds(git, ref, sources):
        pytest.skip(f"this change binds package bytes {ref} does not hold yet")
    assert git("merge-base", "--is-ancestor", revision, ref).returncode == 0, \
        f"{revision} is not an ancestor of {ref}"
    reviewed = manifest.get("reviewed_sources", sources)
    assert reviewed.keys() == sources.keys(), "review must cover every package source"
    changed = {path for path in sources if sources[path] != reviewed[path]}
    assert changed == set(manifest.get("changed_since_review", []))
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


def test_subsea_revision_h_covers_the_complete_package_tree():
    """Check the squash tree independently of the manifest's list of files."""
    git = kit()._git
    revision = "e17630103bf23dc12e81f62584118a3962b8c7e9"
    path = ROOT / "docs/reports/modules/subsea_trees_connectors/manifest.json"
    manifest = json.loads(path.read_text(encoding="utf-8"))
    assert manifest["reviewed_source_revision"] == revision
    if git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
        pytest.skip("shallow checkout cannot prove ancestry")
    assert git("merge-base", "--is-ancestor", revision, "HEAD").returncode == 0
    tree = git("rev-parse", f"{revision}^{{tree}}")
    assert tree.stdout.strip() == b"bdae0331794fcae47c99c42f520a7b62a64a5980"
    listing = git("ls-tree", "-r", "-z", "--name-only", revision, "--",
                  "src/digitalmodel/subsea/trees", "src/digitalmodel/subsea/connectors")
    assert listing.returncode == 0, listing.stderr
    modules = {p.decode() for p in listing.stdout.split(b"\0") if p.endswith(b".py")}
    assert modules == package_sources(manifest).keys()


@pytest.mark.parametrize("report", [
    "assessment", "hipps", "jacket_topside", "on_bottom_stability", "pipelay",
    "plate_capacity", "process_diagrams", "subsea_trees_connectors",
])
def test_reviewed_baseline_survives_squash(report):
    """Check ancestry even when a build includes corrections not yet on main."""
    git = kit()._git
    if git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
        pytest.skip("shallow checkout cannot prove ancestry")
    if git("rev-parse", "--verify", "--quiet", MAIN).returncode:
        pytest.skip("origin/main is unavailable")
    manifest = json.loads((ROOT / f"docs/reports/modules/{report}/manifest.json").read_text(encoding="utf-8"))
    revision = manifest["reviewed_source_revision"]
    assert git("merge-base", "--is-ancestor", revision, MAIN).returncode == 0, revision
    sources = {**package_sources(manifest), **manifest.get("dependencies", {})}
    # Prove both the reviewed baseline and the exact bytes used for the build.
    if report in {"plate_capacity", "process_diagrams"}:
        changed = "src/digitalmodel/common/validate.py"
    elif report == "on_bottom_stability":
        changed = "src/digitalmodel/subsea/on_bottom_stability/dnv_rp_f109.py"
        # The public wrappers also changed when the F109 references were qualified.
        # Check the build bytes first, then verify the reviewed bytes at the pin.
        for name, reviewed_digest in {
            "__init__.py": "42ab6093c70d7d8a4b3791f74f1530d278c3822c9cb66ec77d17241be6f943ff",
            "simplified.py": "b540e83a8d2de82e86837ef5ed42833305403eb1b16f1e01b4817fd07a7d6da7",
        }.items():
            path = f"src/digitalmodel/subsea/on_bottom_stability/{name}"
            assert sources[path] == hashlib.sha256((ROOT / path).read_bytes()).hexdigest()
            sources[path] = reviewed_digest
    else:
        changed = "src/digitalmodel/common/limits.py"
    if report == "pipelay":
        # The weld-repair notes changed after review. Verify both versions.
        pack = "src/digitalmodel/installation/pipelay/docs/agent-pack.md"
        assert sources[pack] == hashlib.sha256((ROOT / pack).read_bytes()).hexdigest()
        sources[pack] = "ae84abbbf4108f024615937621324306275c92877e75f4ce2363fe1e6ddcfb9d"
    assert sources[changed] == hashlib.sha256((ROOT / changed).read_bytes()).hexdigest()
    # Pin the reviewed dependencies independently of the rebuilt manifests.
    # Assessment and subsea trees and connectors both include the shared limits update.
    # Process diagrams was reviewed again after the validator correction (#9383).
    sources[changed] = {
        "src/digitalmodel/common/limits.py": (
            "2d4b40151c80abda3ca0907d56643b335d1af502451a8be23ce714de09df009d"
            if report in {"assessment", "subsea_trees_connectors"} else
            "e61d965cbea44f59bdce03642d483a9eba70af51c011ef8f0f90e80272f310db"
        ),
        "src/digitalmodel/common/validate.py": (
            "400b14efc4da912ebb465ff4c60b07bf57c6f3ea6a46240b0a5f122fb837a835"
            if report == "process_diagrams" else
            "2fffad9d96fdf04e3b623b167ab776beb55695d9f37880f4045055d8247c0e62"
        ),
        "src/digitalmodel/subsea/on_bottom_stability/dnv_rp_f109.py":
            "b62485b7be6ce18673a90687f7239d50c95f235a7e5ab9ba70ff1828b2fd84b0",
    }[changed]
    assert holds(git, revision, sources)
