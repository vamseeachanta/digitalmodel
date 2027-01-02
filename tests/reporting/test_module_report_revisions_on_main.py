# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Module report reviewed revisions must be commits of main (#8557).

A squash merge leaves the pull request branch commits out of main, so a report
that names one fails in any checkout holding only main's history. The PR gate
checks ancestry for every explicit pin, even when source bytes change.
Additional checks compare selected package sources byte for byte. Structural
analysis records separate digests for the reviewed baseline and current
sources (#8730). The builder and report test change when the revision is
repinned, so the package checks exclude them.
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


def check_report_revisions(root):
    """Walk main once. Every entry is a full commit ID, including the tip."""
    history = subprocess.run(["git", "rev-list", MAIN], cwd=root, capture_output=True, text=True)
    assert history.returncode == 0, "Fetch origin/main with its history before checking report revisions"
    commits = set(history.stdout.splitlines())
    paths = subprocess.check_output(
        ["git", "ls-files", "-z", "docs/reports/modules/*/manifest.json",
         "docs/reports/modules/*/history/*.json", "docs/audits/*.json"],
        cwd=root, text=True,
    )
    invalid = []
    for path in paths.split("\0")[:-1]:
        report = json.loads((root / path).read_text(encoding="utf-8"))
        for field in ("reviewed_source_revision", "source_revision"):
            if field in report:
                revision = report[field]
                if not isinstance(revision, str) or revision not in commits:
                    invalid.append(f"{path} {field}={revision!r}")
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


def kit():
    path = ROOT / "scripts/reports/module_report_kit.py"
    spec = importlib.util.spec_from_file_location("revision_on_main_kit", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def report_file(report, name):
    """A report's delivered file; reports built at read time are built first."""
    folder = ROOT / f"docs/reports/modules/{report}"
    if not (folder / "history").is_dir():
        return folder / name
    path = ROOT / f"scripts/reports/build_{report}_module_report.py"
    spec = importlib.util.spec_from_file_location(f"revision_on_main_{report}", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module.kit.delivered(module.SPEC, module.build) / name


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
    manifest = json.loads(report_file(report, "manifest.json").read_text(encoding="utf-8"))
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
    changes = json.loads(report_file("foam_system", "changes.json").read_text(encoding="utf-8"))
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
    manifest = json.loads(report_file(report, "manifest.json").read_text(encoding="utf-8"))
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
    if report == "jacket_topside":
        # The output path checks in #5953 postdate the review. Check the
        # build digest first, then use the original digest for the review.
        screen = "src/digitalmodel/structural/jacket_topside/damaged_member_screen.py"
        assert sources[screen] == hashlib.sha256((ROOT / screen).read_bytes()).hexdigest(), screen
        sources[screen] = "9bce351e86d888a24c7d1da47191e59cae23b2472a96350c5d5d00ddd9254680"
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
    # Assessment, pipelay and the subsea squash (#9124) postdate the limits.py change in #8946.
    sources[changed] = {
        "src/digitalmodel/common/limits.py": (
            "2d4b40151c80abda3ca0907d56643b335d1af502451a8be23ce714de09df009d"
            if report in {"assessment", "pipelay", "subsea_trees_connectors"} else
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
