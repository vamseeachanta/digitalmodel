# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Module report reviewed revisions must be commits of main (#8557).

A squash merge leaves the pull request branch commits out of main, so a report
that names one fails in any checkout holding only main's history. The PR gate
checks ancestry for every explicit pin. For reports with byte checks it
verifies the reviewed inputs even when a PR changes them. Structural
analysis records separate digests for the reviewed baseline and current
sources (#8730); the gate requires that review to cover every package source
and to list each changed one. Every report with byte checks must name its
revision, so dropping the key cannot skip them (#9788). The builder and report
test change when the revision is repinned, so the package checks exclude them.
"""
import hashlib
import importlib.util
import json
import re
import subprocess
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
MAIN = "refs/remotes/origin/main"
FULL_SHA = re.compile(r"[0-9a-f]{40}")
REPORTS = ("capping_stack", "parachute", "structural_analysis", "subsea_trees_connectors", "tug")
# These reports bind the entire input set at one revision, including scenarios
# and tests. Historical reviews with documented corrections have separate checks.
EXACT_REPORTS = {
    "drilling", "foam_system", "jacket_topside", "marine_engineering", "process_diagrams",
    "process_piping", "subsea_pipeline", "technical_safety", "umbilicals", "well_access",
}


def report_manifests(root):
    """Read PR edits and pick up intervening rebuilds on main for untouched reports."""
    def paths(*args):
        names = subprocess.check_output(
            ["git", *args, "-z", "--", "docs/reports/modules/*/manifest.json", "docs/audits/*.json"],
            cwd=root, text=True,
        )
        return set(names.split("\0")[:-1])

    # Even a fresh run can check out an old PR merge ref (#9509, #9607).
    base = subprocess.check_output(["git", "merge-base", "HEAD", MAIN], cwd=root, text=True).strip()
    diff = ("diff", "--name-only", "--no-renames")
    crossed = paths(*diff, "--diff-filter=AM", base, MAIN)
    if crossed:
        crossed -= paths(*diff, base)
    for path in sorted(paths("ls-files") | crossed):
        if path in crossed:
            data = subprocess.check_output(["git", "show", f"{MAIN}:{path}"], cwd=root)
        else:
            data = (root / path).read_bytes()
        yield path, json.loads(data)


def check_report_revisions(root):
    """Check main membership and the reviewed inputs in the PR gate's pinned test."""
    history = subprocess.run(["git", "rev-list", MAIN], cwd=root, capture_output=True, text=True)
    assert history.returncode == 0, "Fetch origin/main with its history before checking report revisions"
    commits = set(history.stdout.splitlines())
    invalid = []
    for path, report in report_manifests(root):
        for field in ("reviewed_source_revision", "source_revision"):
            if field in report:
                revision = report[field]
                if not isinstance(revision, str) or revision not in commits:
                    invalid.append(f"{path} {field}={revision!r}")

        name = Path(path).parent.name
        if name not in EXACT_REPORTS and name not in REPORTS:
            continue
        # Without a revision the byte checks below would be skipped silently.
        if "reviewed_source_revision" not in report:
            invalid.append(f"{path} has no reviewed_source_revision")
            continue
        revision = report["reviewed_source_revision"]
        if not isinstance(revision, str) or revision not in commits:
            continue
        if name in EXACT_REPORTS:
            sources = report.get("sources")
        else:
            current = package_sources(report)
            sources = report.get("reviewed_sources", current)
            # Apply the full test's coverage rule, so no package source escapes review.
            if not isinstance(sources, dict) or sources.keys() != current.keys():
                invalid.append(f"{path} review must cover every package source")
                continue
            changed = {source for source in current if current[source] != sources[source]}
            listed = report.get("changed_since_review", [])
            if not isinstance(listed, list) or changed != set(listed):
                invalid.append(f"{path} changed_since_review must list {sorted(changed)}")
        assert isinstance(sources, dict) and sources, f"{path} binds no reviewed sources"
        for source, digest in sources.items():
            blob = subprocess.run(["git", "cat-file", "blob", f"{revision}:{source}"], cwd=root, capture_output=True)
            if blob.returncode or hashlib.sha256(blob.stdout).hexdigest() != digest:
                invalid.append(f"{path} {revision} does not hold {source} at SHA-256 {digest}")
    assert not invalid, (
        "A squash merge drops branch commits. Set the builder or config to the full SHA "
        "of an origin/main commit holding the reviewed sources, or use source digests "
        "where supported, then rebuild these reports. " + ", ".join(invalid)
    )


def test_report_revisions_survive_squash():
    check_report_revisions(ROOT)


def test_local_branch_commit_is_refused_even_when_present(tmp_path):
    def git(*args):
        return subprocess.check_output(
            ["git", "-c", "user.name=Test", "-c", "user.email=test@example.invalid",
             "-c", "commit.gpgsign=false", *args], cwd=tmp_path, text=True,
        ).strip()

    git("init", "-q", "-b", "main")
    git("commit", "--allow-empty", "-qm", "base")
    base = git("rev-parse", "HEAD")
    git("switch", "-qc", "feature")
    git("commit", "--allow-empty", "-qm", "branch only")
    branch = git("rev-parse", "HEAD")
    manifest = tmp_path / "docs/reports/modules/example/manifest.json"
    manifest.parent.mkdir(parents=True)
    manifest.write_text(json.dumps({"reviewed_source_revision": branch}))
    git("add", ".")
    with pytest.raises(AssertionError, match="Fetch origin/main"):
        check_report_revisions(tmp_path)
    git("update-ref", MAIN, base)
    with pytest.raises(AssertionError, match="origin/main") as failure:
        check_report_revisions(tmp_path)
    for term in ("example", branch, "rebuild", "digest"):
        assert term in str(failure.value)
    manifest.write_text(json.dumps({"reviewed_source_revision": base}))
    check_report_revisions(tmp_path)
    manifest.write_text(json.dumps({"sources": {"input.py": "a" * 64}}))
    check_report_revisions(tmp_path)


@pytest.mark.parametrize("base,after,report,crossed,source", [
    pytest.param("b9777ddac2", "9ad87344bc", "jacket_topside", False, "damaged_member_screen.py",
                 id="originating-5953"),
    pytest.param("df8ab8163c", "4c616d7bc3", "jacket_topside", True, "damaged_member_screen.py",
                 id="53042318954-9509"),
    pytest.param("4c95d8bf3d", "e4c792a66a", "well_access", False, "intervention_rates.py",
                 id="53056544491-7331"),
    pytest.param("4c95d8bf3d", "e867b19475", "jacket_topside", True, "damaged_member_screen.py",
                 id="53068591274-9607"),
])
def test_stale_review_in_pr_gate(tmp_path, monkeypatch, base, after, report, crossed, source):
    """Replay the checked PR base and the main tip just before each squash."""
    def git(*args):
        return subprocess.check_output(["git", *args], cwd=tmp_path).strip()

    # Share the historical blobs read-only. Only the one manifest needs a checkout.
    objects = subprocess.check_output(
        ["git", "rev-parse", "--path-format=absolute", "--git-path", "objects"], cwd=ROOT, text=True,
    ).strip()
    git("init", "-q")
    monkeypatch.setenv("GIT_ALTERNATE_OBJECT_DIRECTORIES", objects)
    git("update-ref", "HEAD", base)
    git("update-ref", MAIN, after + "^")
    path = f"docs/reports/modules/{report}/manifest.json"
    # #5953 and #7331 changed the report themselves. The crossing PRs
    # still had the jacket manifest from before #5953 in their checkouts.
    git("checkout", base if crossed else after, "--", path)
    with pytest.raises(AssertionError, match=source) as failure:
        check_report_revisions(tmp_path)
    if report == "well_access":
        assert "intervention_demand_scenario.yml" in str(failure.value)

    # Once the changed sources are on main a matching pin must pass.
    git("update-ref", MAIN, after)
    git("checkout", after, "--", path)
    manifest = json.loads((tmp_path / path).read_bytes())
    manifest["reviewed_source_revision"] = git("rev-parse", after).decode()
    (tmp_path / path).write_text(json.dumps(manifest), encoding="utf-8")
    check_report_revisions(tmp_path)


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
    assert git("merge-base", "--is-ancestor", revision, MAIN).returncode == 0, \
        f"{revision} is not an ancestor of {MAIN}"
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
    if report == "subsea_trees_connectors":
        reviewed = manifest["reviewed_sources"]
        assert reviewed.keys() == package_sources(manifest).keys()
        for path, digest in reviewed.items():
            assert sources[path] == hashlib.sha256((ROOT / path).read_bytes()).hexdigest(), path
            sources[path] = digest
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
        # The new pin includes the updated weld-repair notes. Check the
        # original review separately and keep the build digest for the new pin.
        pack = "src/digitalmodel/installation/pipelay/docs/agent-pack.md"
        assert sources[pack] == hashlib.sha256((ROOT / pack).read_bytes()).hexdigest()
        original = "f9c91371aaf463b2d85d14b0747552e79b043dd2"
        assert git("merge-base", "--is-ancestor", original, revision).returncode == 0
        assert holds(git, original, {pack: "ae84abbbf4108f024615937621324306275c92877e75f4ce2363fe1e6ddcfb9d"})
    assert sources[changed] == hashlib.sha256((ROOT / changed).read_bytes()).hexdigest()
    # Pin the reviewed dependencies independently of the rebuilt manifests.
    # The four newer revisions, including jacket (#5953), postdate the limits.py change in #8946.
    sources[changed] = {
        "src/digitalmodel/common/limits.py": (
            "2d4b40151c80abda3ca0907d56643b335d1af502451a8be23ce714de09df009d"
            if report in {"assessment", "jacket_topside", "pipelay", "subsea_trees_connectors"} else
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


def test_replacement_commits_hold_pre_rebind_sources():
    """Replay #9622 against the original manifests, independent of later rebuilds.

    The parachute and passing-ship report tests and the passing-ship builder
    embed the revision. Use their digests from before the pin was replaced.
    """
    git = kit()._git
    before = "12a3f79f1d7d99b680d3f16165a4261b81b90a8c"
    shared = "4ee637112ffa856e418b14085de19a95ab8ba9dd"
    modules = {
        "assessment": "9c76f392a75cf3994c3e07500991b6e51b0b48af",
        "fatigue": "13233f892e8880f3adc4f145e8d87bb240929c11",
        "fatigue_apps": "7a34822b678612844be986d2b438be186d7239b5",
        "foam_system": "490a90528f5e1ad65b1ad747a1e99f600d37ebcd",
        "hull_library": "3c5c562bb424cc8023932c8d990c1c202c1e91a6",
        "marine_analysis": "a78abfd0f108a2a527bbb3c65d3f9bb3a937fe6d",
        "parachute": shared,
        "parametric_hull_analysis": shared,
        "passing_ship": shared,
        "pipe_capacity": shared,
        "pipelay": "fe4bb075bdc4083a4575e97f42841e3a53be3b15",
        "technical_safety": "0eb09a54e4bf1487f5ed4da506405fb387fe5e71",
    }
    utility = "scripts/risers/analytical_riser_regression.py"
    audit_name = Path(utility).stem.replace("_", "-")
    audit_path = f"docs/audits/{audit_name}.json"
    riser = "c1f5bccbe222afa7404f33655c406225089b464f"
    assert git("merge-base", "--is-ancestor", before, MAIN).returncode == 0
    for revision in {*modules.values(), riser}:
        assert git("merge-base", "--is-ancestor", revision, before).returncode == 0, revision

    for name, revision in modules.items():
        path = f"docs/reports/modules/{name}/manifest.json"
        sources = json.loads(git("show", f"{before}:{path}").stdout)["sources"]
        assert sources and holds(git, revision, sources), name

    audit = json.loads(git("show", f"{before}:{audit_path}").stdout)
    inputs = {row["path"]: row["sha256"] for row in audit["sources"].values()}
    inputs[utility] = audit["utility_sha256"]
    assert holds(git, riser, inputs), audit_path


def test_pipelay_limits_digest_changed_between_snapshot_and_review():
    """The review snapshot predates the limits.py change in #8946."""
    git = kit()._git
    snapshot = "8a4a7892be9c59b5cead1edd0ec734897117bf3e"
    change = "a38c3a3933eee65a6cd04cb68cc4b12c62e6afdf"
    pipelay = "fe4bb075bdc4083a4575e97f42841e3a53be3b15"
    path = "src/digitalmodel/common/limits.py"
    old = "e61d965cbea44f59bdce03642d483a9eba70af51c011ef8f0f90e80272f310db"
    new = "2d4b40151c80abda3ca0907d56643b335d1af502451a8be23ce714de09df009d"
    assert git("merge-base", "--is-ancestor", snapshot, change).returncode == 0
    assert git("merge-base", "--is-ancestor", change, pipelay).returncode == 0
    for revision, expected in ((snapshot, old), (change + "^", old), (change, new), (pipelay, new)):
        blob = git("show", f"{revision}:{path}")
        assert blob.returncode == 0, revision
        assert hashlib.sha256(blob.stdout).hexdigest() == expected, revision


def _gate_repo(tmp_path, report, manifest):
    """One-commit repository on main holding a source file and the given manifest."""
    def git(*args):
        return subprocess.check_output(
            ["git", "-c", "user.name=Test", "-c", "user.email=test@example.invalid",
             "-c", "commit.gpgsign=false", *args], cwd=tmp_path, text=True,
        ).strip()

    git("init", "-q", "-b", "main")
    for name, data in (("a.py", b"a = 1\n"), ("b.py", b"b = 1\n")):
        (tmp_path / "src/pkg").mkdir(parents=True, exist_ok=True)
        (tmp_path / "src/pkg" / name).write_bytes(data)
    git("add", ".")
    git("commit", "-qm", "sources")
    revision = git("rev-parse", "HEAD")
    git("update-ref", MAIN, revision)
    path = tmp_path / f"docs/reports/modules/{report}/manifest.json"
    path.parent.mkdir(parents=True)
    path.write_text(json.dumps(manifest(revision)), encoding="utf-8")
    git("add", ".")
    return path


def _digest(data):
    return hashlib.sha256(data).hexdigest()


A, B, B2 = _digest(b"a = 1\n"), _digest(b"b = 1\n"), _digest(b"b = 2\n")


@pytest.mark.parametrize("reviewed,changed,match", [
    pytest.param({"src/pkg/a.py": A}, ["src/pkg/b.py"], "cover every package source", id="omitted-source"),
    pytest.param({"src/pkg/a.py": A, "src/pkg/b.py": B}, [], "changed_since_review", id="unlisted-change"),
    pytest.param({"src/pkg/a.py": A, "src/pkg/b.py": B}, ["src/pkg/a.py"], "changed_since_review",
                 id="wrong-change"),
    pytest.param({"src/pkg/a.py": A, "src/pkg/b.py": B}, "src/pkg/b.py", "changed_since_review",
                 id="change-not-a-list"),
    pytest.param(["src/pkg/a.py"], ["src/pkg/b.py"], "cover every package source", id="review-not-a-map"),
    pytest.param({"src/pkg/a.py": A, "src/pkg/b.py": B, "src/pkg/c.py": A}, ["src/pkg/b.py"],
                 "cover every package source", id="extra-source"),
])
def test_gate_requires_full_review_coverage(tmp_path, reviewed, changed, match):
    """The fast gate applies the full test's coverage and change rules."""
    def manifest(revision):
        return {"reviewed_source_revision": revision, "sources": {"src/pkg/a.py": A, "src/pkg/b.py": B2},
                "reviewed_sources": reviewed, "changed_since_review": changed}

    _gate_repo(tmp_path, "structural_analysis", manifest)
    with pytest.raises(AssertionError, match=match):
        check_report_revisions(tmp_path)


def test_gate_accepts_complete_review(tmp_path):
    _gate_repo(tmp_path, "structural_analysis", lambda revision: {
        "reviewed_source_revision": revision, "sources": {"src/pkg/a.py": A, "src/pkg/b.py": B2},
        "reviewed_sources": {"src/pkg/a.py": A, "src/pkg/b.py": B},
        "changed_since_review": ["src/pkg/b.py"]})
    check_report_revisions(tmp_path)


@pytest.mark.parametrize("report", ["well_access", "structural_analysis"])
def test_gate_requires_a_revision_for_byte_checked_reports(tmp_path, report):
    """Dropping the key must not turn a stale manifest into a pass."""
    path = _gate_repo(tmp_path, report, lambda revision: {
        "reviewed_source_revision": revision, "sources": {"src/pkg/a.py": A, "src/pkg/b.py": B}})
    check_report_revisions(tmp_path)
    stale = {"sources": {"src/pkg/a.py": A, "src/pkg/b.py": B2}}
    path.write_text(json.dumps(stale), encoding="utf-8")
    with pytest.raises(AssertionError, match="has no reviewed_source_revision"):
        check_report_revisions(tmp_path)
    # Reports outside both sets keep their digest-only manifests.
    path.rename(path.parent.parent / "example.json")
    other = tmp_path / "docs/reports/modules/example/manifest.json"
    other.parent.mkdir()
    other.write_text(json.dumps(stale), encoding="utf-8")
    subprocess.check_call(["git", "add", "-A", "docs"], cwd=tmp_path)
    check_report_revisions(tmp_path)


@pytest.mark.parametrize("revision", [None, float("nan"), 7, "", True])
def test_gate_refuses_malformed_revision_in_byte_checked_report(tmp_path, revision):
    _gate_repo(tmp_path, "well_access", lambda _: {
        "reviewed_source_revision": revision, "sources": {"src/pkg/a.py": A}})
    with pytest.raises(AssertionError, match="reviewed_source_revision="):
        check_report_revisions(tmp_path)
