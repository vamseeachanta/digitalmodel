# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Module report reviewed revisions must be commits of main (#8557).

A squash merge leaves the pull request branch commits out of main, so a report
that names one fails in any checkout holding only main's history. The PR gate
checks ancestry for every explicit pin. For reports with byte checks it
checks the builder inputs against both the delivery and the named revision.
Package checks cover src/ while exact checks include scenarios, tests and style
files. A report may keep its reviewed digests and list the paths changed
since, but only the change that modifies a path may add it to that list.
The builder or its config must name the same revision. An intervening rebuild
on main is usable only if the PR leaves its manifest and bound inputs untouched
and adds no new files selected by the builder.
"""
import hashlib
import importlib.util
import io
import json
import os
import re
import subprocess
import sys
import tarfile
import tempfile
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
MAIN = "refs/remotes/origin/main"
FULL_SHA = re.compile(r"[0-9a-f]{40}")
REPORTS = ("capping_stack", "parachute", "structural_analysis", "subsea_trees_connectors", "tug")
# The review covers the full input set, including scenarios and tests.
EXACT_REPORTS = {
    "drilling", "foam_system", "jacket_topside", "marine_engineering", "process_diagrams",
    "process_piping", "subsea_pipeline", "technical_safety", "umbilicals", "well_access",
}
BYTE_CHECKED = EXACT_REPORTS.union(REPORTS)
BEFORE_REBIND = "6e4f409e2ad4"  # #9750, before this PR corrects the well-access pin


def report_manifests(root):
    """Read tracked JSON manifests from a checkout Path with a fetched main ref."""
    assert isinstance(root, Path) and root.is_dir(), "expected a checkout directory"
    manifests = ("docs/reports/modules/*/manifest.json", "docs/audits/*.json")

    def paths(*args, scope=manifests):
        names = subprocess.check_output(
            ["git", *args, "-z", "--", *scope],
            cwd=root, text=True,
        )
        return set(names.split("\0")[:-1])

    # Even a fresh run can check out an old PR merge ref (#9509, #9607).
    base = subprocess.check_output(["git", "merge-base", "HEAD", MAIN], cwd=root, text=True).strip()
    diff = ("diff", "--name-only", "--no-renames")
    crossed = paths(*diff, "--diff-filter=AM", base, MAIN)
    # Include unstaged changes as well as changes committed on the PR.
    edits = paths(*diff, base, scope=()) if crossed else set()
    crossed -= edits
    for path in sorted(paths("ls-files") | crossed):
        if path not in crossed:
            yield path, json.loads((root / path).read_bytes()), "tree"
            continue
        report = json.loads(subprocess.check_output(["git", "show", f"{MAIN}:{path}"], cwd=root))
        name = Path(path).parent.name
        if name in BYTE_CHECKED and isinstance(report, dict) and isinstance(report.get("sources"), dict):
            inputs = set(report["sources"])
            inputs.add(f"scripts/reports/build_{name}_module_report.py")
            inputs.add(f"examples/reporting/modules/{name}.yaml")
            inputs.update(report[k] for k in ("generator", "kit") if isinstance(report.get(k), str))
            overlap = sorted(edits & inputs)
            assert not overlap, f"{path} rebuilt on main. Reconcile PR changes to {overlap} before checking it."
        yield path, report, "main"


# Runs in a child process so each tree's builders and helpers load on their own.
DECLARED = r"""
import importlib.util, json, sys
from pathlib import Path
from unittest.mock import patch
out = {}
for name in sys.argv[2:]:
    path = Path(sys.argv[1], "scripts", "reports", f"build_{name}_module_report.py")
    try:
        spec = importlib.util.spec_from_file_location(f"declared_{name}", path)
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
        report = getattr(module, "SPEC", None)
        if name == "process_diagrams":
            # Capture the spec passed to the kit, including build-only dependencies.
            # No calculations, rendering or file writes are needed.
            with (patch.object(module, "calculate"), patch.object(module, "sections"),
                  patch.object(module.kit, "build") as build):
                module.build(None, None)
                report = build.call_args.args[0]
        if report is not None:
            declared = module.kit.all_sources(report)
            # #8673 added these paths only inside build(). The rebound spec includes them.
            declared.extend(getattr(module, "REVISION_L_SOURCES", ()))
            revision = report.reviewed_revision
        else:
            revision = module.REVIEWED_REVISION
            if name == "subsea_trees_connectors":
                # The builder records the shared limit check separately under dependencies.
                declared = [p for p in module.source_evidence() if p.startswith("src/digitalmodel/subsea/")]
            else:
                declared = module.SOURCES
        assert isinstance(declared, (list, tuple)) and all(
            isinstance(item, str) and item.strip() for item in declared
        ), "declared inputs must be paths"
        assert isinstance(revision, str), "the builder must name a reviewed revision"
        out[name] = {"sources": sorted(set(declared)), "revision": revision}
    except Exception as error:
        out[name] = f"{type(error).__name__}: {error}"
print(json.dumps(out))
"""


def declared_inputs(tree, names):
    """Read revisions and input paths for byte-checked report names in a directory Path."""
    assert isinstance(tree, Path) and tree.is_dir(), "expected a checkout directory"
    assert isinstance(names, (set, frozenset, list, tuple)) and all(
        isinstance(name, str) and name in BYTE_CHECKED for name in names
    ), "expected byte-checked report names"
    if not names:
        return {}
    env = {**os.environ, "PYTHONDONTWRITEBYTECODE": "1"}
    done = subprocess.run([sys.executable, "-c", DECLARED, str(tree), *sorted(names)], cwd=tree,
                          capture_output=True, text=True, env=env)
    assert done.returncode == 0, f"builder inputs could not be read: {done.stderr[-2000:]}"
    return json.loads(done.stdout.splitlines()[-1])


def main_declared_inputs(root, names):
    """Run main's builders with the paths added by the PR visible for discovery.

    Accept a Git checkout directory Path with fetched main and a set, frozenset,
    list or tuple of byte-checked report names.
    """
    assert isinstance(root, Path) and root.is_dir(), "expected a checkout directory"
    assert isinstance(names, (set, frozenset, list, tuple)) and all(
        isinstance(name, str) and name in BYTE_CHECKED for name in names
    ), "expected byte-checked report names"
    if not names:
        return {}
    listed = subprocess.check_output(
        ["git", "ls-tree", "-rz", "--name-only", MAIN, "--", "tests", "docs"], cwd=root, text=True)
    # A new glob match cannot appear in main's manifest yet. Let the builder
    # decide which additions count, including the destination of a rename.
    added = subprocess.check_output(
        ["git", "diff", "-z", "--name-only", "--no-renames", "--diff-filter=A", "--merge-base", MAIN],
        cwd=root, text=True)
    # The uninstalled package obtains its version from pyproject.toml.
    parts = ("pyproject.toml", "src/digitalmodel", "scripts/reports", "scripts/reusable", "examples/reporting")
    present = [part for part in parts
               if subprocess.run(["git", "cat-file", "-e", f"{MAIN}:{part}"], cwd=root).returncode == 0]
    assert "scripts/reports" in present, "builder declares no readable inputs (main has no report builders)"
    archive = subprocess.check_output(["git", "archive", MAIN, "--", *present], cwd=root)
    with tempfile.TemporaryDirectory() as scratch:
        with tarfile.open(fileobj=io.BytesIO(archive)) as tar:
            tar.extractall(scratch, filter="data")
        # Only paths matter here. The delivery check reads the real bytes from Git.
        for name in (listed + added).split("\0")[:-1]:
            placeholder = Path(scratch, name)
            placeholder.parent.mkdir(parents=True, exist_ok=True)
            placeholder.touch()
        return declared_inputs(Path(scratch), names)


def check_report_revisions(root):
    """Check a Git checkout with a fetched origin/main and JSON report manifests.

    The root must be an existing directory Path. Revisions are full main commit
    IDs matching the builder or configuration. Source maps bind repository-relative
    paths to lowercase SHA-256 strings. Change records are lists of those paths.
    """
    assert isinstance(root, Path) and root.is_dir(), "expected a checkout directory"
    root = root.resolve()
    history = subprocess.run(["git", "rev-list", MAIN], cwd=root, capture_output=True, text=True)
    assert history.returncode == 0, "Fetch origin/main with its history before checking report revisions"
    commits = set(history.stdout.splitlines())
    invalid = []
    manifests = list(report_manifests(root))
    modified = modified_paths(root)
    origins = {Path(path).parent.name: origin for path, _, origin in manifests
               if Path(path).parent.name in BYTE_CHECKED and path.startswith("docs/reports/modules/")}
    declared = {**declared_inputs(root, {name for name, origin in origins.items() if origin == "tree"}),
                **main_declared_inputs(root, {name for name, origin in origins.items() if origin == "main"})}
    for path, report, origin in manifests:
        assert isinstance(report, dict), f"{path} must be a JSON object"
        for field in ("reviewed_source_revision", "source_revision"):
            if field in report:
                revision = report[field]
                if not isinstance(revision, str) or revision not in commits:
                    invalid.append(f"{path} {field}={revision!r}")

        name = Path(path).parent.name
        if name not in BYTE_CHECKED:
            continue
        # Without a revision the byte checks below would be skipped silently.
        if "reviewed_source_revision" not in report:
            invalid.append(f"{path} has no reviewed_source_revision")
            continue
        revision = report["reviewed_source_revision"]
        if not isinstance(revision, str) or revision not in commits:
            continue
        current = report.get("sources") if name in EXACT_REPORTS else package_sources(report)
        assert isinstance(current, dict) and current, f"{path} binds no reviewed sources"
        declaration = declared.get(name)
        if not isinstance(declaration, dict):
            invalid.append(f"{path} builder declares no readable inputs ({declaration})")
            continue
        if declaration["revision"] != revision:
            invalid.append(f"{path} manifest revision differs from the builder ({declaration['revision']})")
        inputs = [p for p in declaration["sources"] if name in EXACT_REPORTS or p.startswith("src/")]
        if not inputs:
            invalid.append(f"{path} builder declares no readable inputs")
        invalid.extend(f"{path} does not bind {source} declared by its builder"
                       for source in inputs if source not in current)

        # A PR that changes a bound source keeps the reviewed main commit. Its
        # rebuild records the reviewed digests and lists the changed paths.
        reviewed, listed = current, []
        if "changed_since_review" in report and "reviewed_sources" not in report:
            invalid.append(f"{path} lists changed_since_review without reviewed_sources")
        if "reviewed_sources" in report:
            reviewed = report["reviewed_sources"]
            listed = report.get("changed_since_review", [])
            scope = "bound" if name in EXACT_REPORTS else "package"
            if not isinstance(listed, list) or not all(isinstance(p, str) for p in listed):
                invalid.append(f"{path} changed_since_review must list paths")
                continue
            if name not in EXACT_REPORTS and isinstance(reviewed, dict):
                # A kit package report also records its style files and test;
                # the gate checks only the src/ part, like current.
                reviewed = package_sources({"sources": reviewed})
                listed = [p for p in listed if p.startswith("src/")]
            # Only a path added since the review may lack a reviewed digest.
            if not isinstance(reviewed, dict) or not set(reviewed) <= set(current) or any(
                    source not in reviewed and (source not in listed or holds_path(root, revision, source))
                    for source in current):
                invalid.append(f"{path} review must cover every {scope} source")
                continue
            changed = sorted(source for source in current if current[source] != reviewed.get(source))
            if sorted(listed) != changed:
                invalid.append(f"{path} changed_since_review must list {changed}")
            # A later PR cannot relabel drift that it did not make (#9583, #7331).
            unmade = sorted(set(listed) - set(base_listed(root, path)) - modified[origin])
            if unmade:
                invalid.append(f"{path} changed_since_review lists {unmade}, which this change does not modify")

        for source in current:
            if not source.strip() or "\0" in source or Path(source).is_absolute() or ".." in Path(source).parts:
                invalid.append(f"{path} invalid source path {source!r}")
                continue
            if origin == "main":
                delivery = subprocess.run(["git", "cat-file", "blob", f"{MAIN}:{source}"],
                                          cwd=root, capture_output=True)
                data = delivery.stdout if delivery.returncode == 0 else None
            else:
                file = (root / source).resolve()
                data = file.read_bytes() if file.is_relative_to(root) and file.is_file() else None
            if data is None or not isinstance(current[source], str) or _digest(data) != current[source]:
                invalid.append(f"{path} delivery does not match {source}")
            if source not in reviewed:
                continue
            digest = reviewed[source]
            blob = subprocess.run(["git", "cat-file", "blob", f"{revision}:{source}"], cwd=root, capture_output=True)
            if blob.returncode or not isinstance(digest, str) or _digest(blob.stdout) != digest:
                invalid.append(f"{path} {revision} does not hold {source} at SHA-256 {digest}")
    assert not invalid, (
        "A squash merge drops branch commits. Set the builder or config to the full SHA "
        "of an origin/main commit holding the reviewed sources, then rebuild these reports. "
        "A pull request that changes a bound source keeps the reviewed revision and rebuilds: "
        "the manifest then records reviewed_sources, the digests at that revision, and lists "
        "the changed paths in changed_since_review. Declare the reviewed digests in review_baseline "
        "(kit SPEC or config YAML), REVIEW_BASELINE (jacket_topside, subsea_pipeline), "
        "REVIEWED_PACKAGE_DIGESTS (structural_analysis) or REVIEWED_TREE_DIGESTS "
        "(subsea_trees_connectors). capping_stack and parachute have no such declaration yet (#9912). "
        "After the merge, rebind to the squash commit and rebuild to clear both. " + ", ".join(invalid)
    )


def holds_path(root, revision, source):
    """True when a full commit ID string names a commit holding a relative path string."""
    return subprocess.run(["git", "cat-file", "-e", f"{revision}:{source}"], cwd=root,
                          capture_output=True).returncode == 0


def base_listed(root, path):
    """changed_since_review of a manifest path at the merge base of HEAD and main, else []."""
    base = subprocess.check_output(["git", "merge-base", "HEAD", MAIN], cwd=root, text=True).strip()
    shown = subprocess.run(["git", "show", f"{base}:{path}"], cwd=root, capture_output=True)
    if shown.returncode:
        return []
    try:
        listed = json.loads(shown.stdout).get("changed_since_review", [])
    except (ValueError, AttributeError):
        return []
    return [p for p in listed if isinstance(p, str)] if isinstance(listed, list) else []


def modified_paths(root):
    """Paths changed since the merge base: by the checkout ("tree") and by main ("main")."""
    base = subprocess.check_output(["git", "merge-base", "HEAD", MAIN], cwd=root, text=True).strip()

    def names(*args):
        return set(subprocess.check_output(["git", *args, "-z"], cwd=root, text=True).split("\0")[:-1])

    tree = names("diff", "--name-only", "--no-renames", base) | names("ls-files", "--others", "--exclude-standard")
    return {"tree": tree, "main": names("diff", "--name-only", "--no-renames", base, MAIN)}


def test_report_revisions_survive_squash():
    check_report_revisions(ROOT)


def test_main_drilling_builder_loads_from_archive(monkeypatch):
    """A source checkout needs its own project metadata to import the drilling provider."""
    monkeypatch.setitem(globals(), "MAIN", BEFORE_REBIND)
    path = "docs/reports/modules/drilling/manifest.json"
    manifest = json.loads(kit()._git("show", f"{BEFORE_REBIND}:{path}").stdout)
    assert main_declared_inputs(ROOT, {"drilling"})["drilling"] == {
        "sources": sorted(manifest["sources"]), "revision": manifest["reviewed_source_revision"],
    }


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
def test_stale_review_in_pr_gate(tmp_path, history, base, after, report, crossed, source):
    """Replay the checked PR base and the main tip just before each squash."""
    git = history
    git("update-ref", "HEAD", base)
    git("update-ref", MAIN, after + "^")
    path = f"docs/reports/modules/{report}/manifest.json"
    # #5953 and #7331 changed the report themselves. The crossing PRs
    # still had the jacket manifest from before #5953 in their checkouts.
    delivery = base if crossed else after
    sources = json.loads(git("show", f"{delivery}:{path}"))["sources"]
    git("checkout", delivery, "--", path, *sources, *builder_paths(tmp_path, delivery))
    with pytest.raises(AssertionError, match=source) as failure:
        check_report_revisions(tmp_path)
    if report == "well_access":
        assert "intervention_demand_scenario.yml" in str(failure.value)

    # Once the changed sources are on main both declarations must move together.
    git("update-ref", MAIN, after)
    manifest = json.loads(git("show", f"{after}:{path}"))
    git("checkout", after, "--", path, *manifest["sources"], *builder_paths(tmp_path, after))
    old = manifest["reviewed_source_revision"]
    manifest["reviewed_source_revision"] = git("rev-parse", after)
    (tmp_path / path).write_text(json.dumps(manifest), encoding="utf-8")
    with pytest.raises(AssertionError, match="manifest revision differs from the builder"):
        check_report_revisions(tmp_path)
    script = tmp_path / f"scripts/reports/build_{report}_module_report.py"
    script.write_text(script.read_text(encoding="utf-8").replace(old, manifest["reviewed_source_revision"]),
                      encoding="utf-8")
    check_report_revisions(tmp_path)


def builder_paths(repo, revision):
    """The builder directories present at a revision, for a sparse replay checkout."""
    return [part for part in ("scripts/reports", "scripts/reusable", "examples/reporting")
            if subprocess.run(["git", "cat-file", "-e", f"{revision}:{part}"], cwd=repo).returncode == 0]


@pytest.fixture
def history(tmp_path, monkeypatch):
    """Use the repository's real Git objects read-only with independent refs and index."""
    def git(*args):
        return subprocess.check_output(
            ["git", "-c", "user.name=Test", "-c", "user.email=test@example.invalid",
             "-c", "commit.gpgsign=false", *args], cwd=tmp_path, text=True,
        ).strip()

    objects = subprocess.check_output(
        ["git", "rev-parse", "--path-format=absolute", "--git-path", "objects"], cwd=ROOT, text=True,
    ).strip()
    git("init", "-q")
    monkeypatch.setenv("GIT_ALTERNATE_OBJECT_DIRECTORIES", objects)
    return git


@pytest.fixture(params=["tree", "main"])
def replay(tmp_path, history, request):
    """Replay one real report locally or as a subsequent rebuild on main."""
    git = history

    def install(name, manifest, head=BEFORE_REBIND, *, builder=None):
        path = f"docs/reports/modules/{name}/manifest.json"
        git("update-ref", "HEAD", head)
        git("update-ref", MAIN, head)
        sources = json.loads(git("show", f"{head}:{path}"))["sources"]
        git("checkout", head, "--", path, *sources, *builder_paths(tmp_path, head))
        script = f"scripts/reports/build_{name}_module_report.py"
        if builder is not None:
            (tmp_path / script).write_bytes(builder)
        (tmp_path / path).write_text(json.dumps(manifest), encoding="utf-8")
        if request.param == "main":
            git("add", path, script)
            rebuild = git("commit-tree", git("write-tree"), "-p", head, "-m", "rebuild")
            git("update-ref", MAIN, rebuild)
            git("checkout", head, "--", path, script)
        check_report_revisions(tmp_path)

    return install


@pytest.mark.parametrize("dropped", [
    "src/digitalmodel/foam_system/workflow.py",
    "docs/domains/fire_safety/foam-system-sizing.md",
    "tests/fire_safety/test_foam_system_sizing.py",
])
def test_foam_requires_revision_l_inputs(replay, dropped):
    """Rebind #8673 to its squash commit and omit one of the three routed inputs."""
    git = kit()._git
    head = "7d4f22b0a3fc"
    manifest = json.loads(git("show", f"{head}:docs/reports/modules/foam_system/manifest.json").stdout)
    old = manifest["reviewed_source_revision"]
    manifest["reviewed_source_revision"] = git("rev-parse", head).stdout.decode().strip()
    # Main's original builder extends its spec at build time. Move only its pin.
    script = git("show", f"{head}:scripts/reports/build_foam_system_module_report.py").stdout
    builder = script.replace(old.encode(), manifest["reviewed_source_revision"].encode())
    del manifest["sources"][dropped]
    with pytest.raises(AssertionError, match=f"does not bind {re.escape(dropped)} declared by its builder"):
        replay("foam_system", manifest, head, builder=builder)


def test_intervening_rebuild_cannot_hide_pr_input(tmp_path, history):
    """#9208 rebuilt other inputs while the PR edited a bound piping source."""
    git = history
    base = "f554edece4"
    path = "docs/reports/modules/process_piping/manifest.json"
    source = "src/digitalmodel/process_piping/b31_wall_thickness.py"
    git("update-ref", "HEAD", base)
    git("update-ref", MAIN, "ad129eaa82")
    sources = json.loads(git("show", f"{base}:{path}"))["sources"]
    git("checkout", base, "--", path, *sources, *builder_paths(tmp_path, base))
    file = tmp_path / source
    original = file.read_bytes()
    file.write_bytes(original + b"\n# PR edit\n")
    with pytest.raises(AssertionError, match=source):
        check_report_revisions(tmp_path)
    file.write_bytes(original)
    check_report_revisions(tmp_path)


def test_intervening_rebuild_cannot_hide_new_package_source(tmp_path, history):
    """Replay #9126 with a new file selected by the builder on main."""
    git = history
    base = "30a1afe0c554"
    path = "docs/reports/modules/subsea_trees_connectors/manifest.json"
    git("update-ref", "HEAD", base)
    git("update-ref", MAIN, "b4f4d19761b6")
    manifest = json.loads(git("show", f"{base}:{path}"))
    git("checkout", base, "--", path, *manifest["sources"], *manifest["dependencies"])
    package = "src/digitalmodel/subsea/trees"
    notes = f"{package}/actuator.txt"
    (tmp_path / notes).touch()
    git("add", notes)
    check_report_revisions(tmp_path)

    source = f"{package}/actuator.py"
    (tmp_path / source).touch()
    git("add", source)
    with pytest.raises(AssertionError, match=re.escape(source)):
        check_report_revisions(tmp_path)


def test_manifest_only_rebind_keeps_stale_builder(replay):
    """The revision M bytes match the corrected manifest while the builder still names D."""
    git = kit()._git
    path = "docs/reports/modules/well_access/manifest.json"
    manifest = json.loads(git("show", f"{BEFORE_REBIND}:{path}").stdout)
    manifest["reviewed_source_revision"] = git("rev-parse", "e4c792a66a").stdout.decode().strip()
    with pytest.raises(AssertionError, match="manifest revision differs from the builder"):
        replay("well_access", manifest)


@pytest.mark.parametrize("head,pin,dropped", [
    pytest.param("d827a93ce1", None, "src/digitalmodel/well_access/wed_calibration.py", id="9096"),
    pytest.param("e4c792a66a", "b94bd5ddfb", "src/digitalmodel/base_configs/modules/well_access/"
                 "intervention_demand_scenario.yml", id="revision-m-parent-pin"),
])
def test_gate_requires_every_declared_input(replay, head, pin, dropped):
    """Removing the sole mismatched source must not turn a stale exact report into a pass."""
    git = kit()._git
    manifest = json.loads(git("show", f"{head}:docs/reports/modules/well_access/manifest.json").stdout)
    if pin:
        manifest["reviewed_source_revision"] = git("rev-parse", pin).stdout.decode().strip()
    revision = manifest["reviewed_source_revision"]
    assert not holds(git, revision, {dropped: manifest["sources"].pop(dropped)})
    assert holds(git, revision, manifest["sources"])
    with pytest.raises(AssertionError, match=f"does not bind {re.escape(dropped)} declared by its builder"):
        replay("well_access", manifest, head)


@pytest.mark.parametrize("name,dropped", [
    ("process_diagrams", "src/digitalmodel/common/validate.py"),
    ("structural_analysis", "src/digitalmodel/structural/analysis/wall_thickness.py"),
])
def test_gate_checks_effective_builder_inputs(replay, name, dropped):
    manifest = json.loads(kit()._git("show", f"{BEFORE_REBIND}:docs/reports/modules/{name}/manifest.json").stdout)
    del manifest["sources"][dropped]
    if name == "structural_analysis":
        del manifest["reviewed_sources"][dropped]
        del manifest["sources_differing_from_baseline"][dropped]
        manifest["changed_since_review"].remove(dropped)
    with pytest.raises(AssertionError, match=f"does not bind {re.escape(dropped)} declared by its builder"):
        replay(name, manifest)


@pytest.mark.parametrize("digest", [None, "", float("nan"), "0" * 64, True, 7, "valid"])
def test_gate_checks_delivered_bytes(replay, digest):
    path = "docs/reports/modules/process_piping/manifest.json"
    manifest = json.loads(kit()._git("show", f"{BEFORE_REBIND}:{path}").stdout)
    source = "src/digitalmodel/process_piping/floater_screen.py"
    if digest == "valid":
        replay("process_piping", manifest)
    else:
        manifest["sources"][source] = digest
        with pytest.raises(AssertionError, match="delivery.*floater_screen"):
            replay("process_piping", manifest)


def test_gate_rejects_separate_well_access_baseline(replay):
    git = kit()._git
    manifest = json.loads(git("show", f"{BEFORE_REBIND}:docs/reports/modules/well_access/manifest.json").stdout)
    revision = manifest["reviewed_source_revision"]
    sources = manifest["sources"]
    reviewed = {p: _digest(git("show", f"{revision}:{p}").stdout) for p in sources}
    manifest["reviewed_sources"] = reviewed
    manifest["changed_since_review"] = [p for p in sources if sources[p] != reviewed[p]]
    assert len(manifest["changed_since_review"]) == 7
    with pytest.raises(AssertionError, match="which this change does not modify") as failure:
        replay("well_access", manifest)
    assert "intervention_rates.py" in str(failure.value)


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
    reviewed = package_sources({"sources": manifest.get("reviewed_sources", sources)})
    assert reviewed.keys() == sources.keys(), "review must cover every package source"
    changed = {path for path in sources if sources[path] != reviewed[path]}
    assert changed == {p for p in manifest.get("changed_since_review", []) if p.startswith("src/")}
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
    if report == "jacket_topside":
        # #5953 is now the pin. Keep #9750's original screen check at its own revision.
        screen = "src/digitalmodel/structural/jacket_topside/damaged_member_screen.py"
        assert sources[screen] == hashlib.sha256((ROOT / screen).read_bytes()).hexdigest(), screen
        original = "3bf22882c8eca0153300680b09f1d3da557e6412"
        assert git("merge-base", "--is-ancestor", original, revision).returncode == 0
        assert holds(git, original, {
            screen: "9bce351e86d888a24c7d1da47191e59cae23b2472a96350c5d5d00ddd9254680",
        })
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


def _gate_repo(tmp_path, report, manifest, declared=("src/pkg/a.py",)):
    """One main commit holding two sources, with a staged builder and manifest.

    Supply a temporary directory Path, report slug, manifest factory and optional
    source paths. The stub uses the jacket and subsea pipeline declarations.
    """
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
    if declared is not None:
        builder = tmp_path / f"scripts/reports/build_{report}_module_report.py"
        builder.parent.mkdir(parents=True)
        builder.write_text(f"REVIEWED_REVISION = {revision!r}\nSOURCES = {list(declared)!r}\n", encoding="utf-8")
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
    # Non-src/ entries are ignored for package reports, so they cannot stand in for src/ ones.
    pytest.param({"docs/style.css": A, "tests/t.py": B}, ["src/pkg/b.py"], "cover every package source",
                 id="only-non-src-review"),
    pytest.param({"src/pkg/a.py": float("nan"), "src/pkg/b.py": B}, ["src/pkg/b.py"],
                 "changed_since_review must list", id="nan-digest"),
    pytest.param({"src/pkg/a.py": A, "src/pkg/b.py": B, "tests/t.py": B}, ["tests/t.py"],
                 "changed_since_review must list", id="non-src-listed-only"),
])
def test_gate_requires_full_review_coverage(tmp_path, reviewed, changed, match):
    """The fast gate applies the full test's coverage and change rules."""
    def manifest(revision):
        return {"reviewed_source_revision": revision, "sources": {"src/pkg/a.py": A, "src/pkg/b.py": B2},
                "reviewed_sources": reviewed, "changed_since_review": changed}

    _gate_repo(tmp_path, "structural_analysis", manifest)
    (tmp_path / "src/pkg/b.py").write_bytes(b"b = 2\n")
    with pytest.raises(AssertionError, match=match):
        check_report_revisions(tmp_path)


def test_gate_accepts_complete_review(tmp_path):
    _gate_repo(tmp_path, "structural_analysis", lambda revision: {
        "reviewed_source_revision": revision, "sources": {"src/pkg/a.py": A, "src/pkg/b.py": B2},
        "reviewed_sources": {"src/pkg/a.py": A, "src/pkg/b.py": B},
        "changed_since_review": ["src/pkg/b.py"]})
    (tmp_path / "src/pkg/b.py").write_bytes(b"b = 2\n")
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


def _exact(revision, sources=None, **extra):
    return {"reviewed_source_revision": revision,
            "sources": {"src/pkg/a.py": A, "src/pkg/b.py": B} if sources is None else sources, **extra}


@pytest.mark.parametrize("declared,sources,match", [
    pytest.param(("src/pkg/a.py", "src/pkg/b.py"), {"src/pkg/a.py": A}, "does not bind src/pkg/b.py",
                 id="omitted-declared-input"),
    pytest.param(("src/pkg/a.py", "src/pkg/b.py"), {}, "binds no reviewed sources", id="empty-map"),
    pytest.param(None, None, "builder declares no readable inputs", id="builder-missing"),
    pytest.param((), None, "builder declares no readable inputs", id="builder-declares-nothing"),
    pytest.param((7,), None, "declared inputs must be paths", id="builder-declares-a-number"),
])
def test_gate_requires_the_builder_inputs(tmp_path, declared, sources, match):
    """An exact report must bind every input its builder declares (#9788)."""
    _gate_repo(tmp_path, "well_access", lambda revision: _exact(revision, sources), declared=declared)
    with pytest.raises(AssertionError, match=match):
        check_report_revisions(tmp_path)


def test_gate_accepts_declared_inputs_with_extra_bound_sources(tmp_path):
    _gate_repo(tmp_path, "well_access", _exact, declared=("src/pkg/a.py",))
    check_report_revisions(tmp_path)


@pytest.mark.parametrize("extra,match", [
    pytest.param({"reviewed_sources": {"src/pkg/a.py": A, "src/pkg/b.py": B},
                  "changed_since_review": ["src/pkg/b.py"]}, None, id="listed-change"),
    pytest.param({"reviewed_sources": {"src/pkg/a.py": A, "src/pkg/b.py": B},
                  "changed_since_review": []}, "changed_since_review must list", id="unlisted-change"),
    pytest.param({"reviewed_sources": {"src/pkg/a.py": A}, "changed_since_review": ["src/pkg/b.py"]},
                 "review must cover every bound source", id="omitted-review"),
    pytest.param({"reviewed_sources": {"src/pkg/a.py": A, "src/pkg/b.py": B2},
                  "changed_since_review": []}, "does not hold src/pkg/b.py", id="stale-baseline"),
    pytest.param({"changed_since_review": []}, "without reviewed_sources", id="list-without-baseline"),
    pytest.param({"reviewed_sources": None, "changed_since_review": []}, "review must cover",
                 id="baseline-not-a-map"),
])
def test_exact_report_with_reviewed_baseline(tmp_path, extra, match):
    """process_piping keeps its reviewed baseline and lists later changes (#9675)."""
    _gate_repo(tmp_path, "process_piping", lambda revision: _exact(
        revision, {"src/pkg/a.py": A, "src/pkg/b.py": B2}, **extra), declared=("src/pkg/a.py", "src/pkg/b.py"))
    (tmp_path / "src/pkg/b.py").write_bytes(b"b = 2\n")
    if match is None:
        check_report_revisions(tmp_path)
    else:
        with pytest.raises(AssertionError, match=match):
            check_report_revisions(tmp_path)


A2 = _digest(b"a = 2\n")


def _code_change(revision, reviewed=None, changed=("src/pkg/a.py",), sources=None):
    """Manifest after a PR changes src/pkg/a.py and rebuilds with the pin kept."""
    manifest = _exact(revision, {"src/pkg/a.py": A2, "src/pkg/b.py": B} if sources is None else sources)
    if reviewed is not False:
        manifest["reviewed_sources"] = {"src/pkg/a.py": A, "src/pkg/b.py": B} if reviewed is None else reviewed
        manifest["changed_since_review"] = list(changed)
    return manifest


def _commit(tmp_path, message):
    subprocess.check_call(["git", "add", "-A"], cwd=tmp_path)
    subprocess.check_call(["git", "-c", "user.name=Test", "-c", "user.email=test@example.invalid",
                           "-c", "commit.gpgsign=false", "commit", "-qm", message], cwd=tmp_path)
    head = subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=tmp_path, text=True).strip()
    subprocess.check_call(["git", "update-ref", MAIN, head], cwd=tmp_path)
    return head


@pytest.mark.parametrize("report", ["jacket_topside", "drilling", "subsea_pipeline", "well_access"])
def test_code_change_with_rebuild_passes_then_rebinds(tmp_path, report):
    """One PR changes a bound source and rebuilds; a later rebind clears the baseline (#9788)."""
    declared = ("src/pkg/a.py", "src/pkg/b.py")
    path = _gate_repo(tmp_path, report, _code_change, declared=declared)
    (tmp_path / "src/pkg/a.py").write_bytes(b"a = 2\n")
    check_report_revisions(tmp_path)

    # Squash onto main. A later PR that leaves the report alone still passes.
    squash = _commit(tmp_path, "squash")
    check_report_revisions(tmp_path)

    # Rebind to the squash commit: builder and manifest move together, baseline dropped.
    builder = tmp_path / f"scripts/reports/build_{report}_module_report.py"
    builder.write_text(f"REVIEWED_REVISION = {squash!r}\nSOURCES = {list(declared)!r}\n", encoding="utf-8")
    path.write_text(json.dumps(_code_change(squash, reviewed=False)), encoding="utf-8")
    check_report_revisions(tmp_path)


@pytest.mark.parametrize("manifest,match", [
    pytest.param(lambda r: _code_change(r, reviewed=False), "does not hold src/pkg/a.py", id="keep-pin-only"),
    pytest.param(lambda r: {"sources": {"src/pkg/a.py": A2, "src/pkg/b.py": B}},
                 "has no reviewed_source_revision", id="digest-only"),
    pytest.param(lambda r: _code_change(r, changed=()), "changed_since_review must list", id="unlisted"),
    pytest.param(lambda r: _code_change(r, reviewed={"src/pkg/a.py": A2, "src/pkg/b.py": B}),
                 "does not hold src/pkg/a.py", id="reviewed-is-new-bytes"),
    pytest.param(lambda r: _code_change(r, reviewed={"src/pkg/b.py": B}), "cover every bound source",
                 id="reviewed-omits-existing-file"),
    pytest.param(lambda r: _code_change(r, changed=[float("nan")]), "must list paths", id="nan-entry"),
    pytest.param(lambda r: _code_change(r, reviewed=float("nan")), "cover every bound source", id="nan-baseline"),
])
def test_code_change_route_refuses_incomplete_records(tmp_path, manifest, match):
    _gate_repo(tmp_path, "jacket_topside", manifest, declared=("src/pkg/a.py", "src/pkg/b.py"))
    (tmp_path / "src/pkg/a.py").write_bytes(b"a = 2\n")
    with pytest.raises(AssertionError, match=match):
        check_report_revisions(tmp_path)


def test_pr_cannot_list_drift_it_did_not_make(tmp_path):
    """Main changed a.py after the pin. A later PR may not relabel it as changed since review."""
    path = _gate_repo(tmp_path, "jacket_topside", _exact, declared=("src/pkg/a.py", "src/pkg/b.py"))
    revision = json.loads(path.read_text(encoding="utf-8"))["reviewed_source_revision"]
    _commit(tmp_path, "report")
    (tmp_path / "src/pkg/a.py").write_bytes(b"a = 2\n")
    _commit(tmp_path, "unreviewed code change on main")
    path.write_text(json.dumps(_code_change(revision)), encoding="utf-8")
    with pytest.raises(AssertionError, match=r"lists \['src/pkg/a.py'\], which this change does not modify"):
        check_report_revisions(tmp_path)


@pytest.mark.parametrize("tracked", [True, False])
def test_code_change_may_add_a_bound_source(tmp_path, tracked):
    """A path new since the review has no reviewed digest and is listed as changed."""
    C = _digest(b"c = 1\n")
    declared = ("src/pkg/a.py", "src/pkg/b.py", "src/pkg/c.py")
    _gate_repo(tmp_path, "jacket_topside", lambda r: _code_change(
        r, sources={"src/pkg/a.py": A, "src/pkg/b.py": B, "src/pkg/c.py": C},
        reviewed={"src/pkg/a.py": A, "src/pkg/b.py": B}, changed=["src/pkg/c.py"]), declared=declared)
    (tmp_path / "src/pkg/c.py").write_bytes(b"c = 1\n")
    if tracked:
        subprocess.check_call(["git", "add", "src/pkg/c.py"], cwd=tmp_path)
    check_report_revisions(tmp_path)


def _kit_repo(tmp_path, monkeypatch):
    """A fresh kit whose ROOT is a temporary Git repository with one commit."""
    module = kit()
    monkeypatch.setattr(module, "ROOT", tmp_path)
    (tmp_path / "src/pkg").mkdir(parents=True)
    (tmp_path / "src/pkg/a.py").write_bytes(b"a = 1\n")
    subprocess.check_call(["git", "init", "-q"], cwd=tmp_path)
    return module, _commit(tmp_path, "sources")


def test_kit_records_the_declared_review_baseline():
    """The builder declares each changed path and its reviewed digest; the build is deterministic."""
    module = kit()
    C = _digest(b"c = 1\n")

    def build(baseline):
        manifest = {"sources": {"src/pkg/a.py": A2, "src/pkg/b.py": B, "src/pkg/c.py": C}}
        module.apply_review_baseline(manifest, baseline)
        return manifest

    assert build({}) == {"sources": {"src/pkg/a.py": A2, "src/pkg/b.py": B, "src/pkg/c.py": C}}
    recorded = build({"src/pkg/c.py": None, "src/pkg/a.py": A})
    assert recorded["reviewed_sources"] == {"src/pkg/a.py": A, "src/pkg/b.py": B}
    assert recorded["changed_since_review"] == ["src/pkg/a.py", "src/pkg/c.py"]
    assert module.reviewed_digests(recorded) == (recorded["reviewed_sources"], recorded["changed_since_review"])
    for baseline, match in [
        ({"src/pkg/z.py": A}, "not bound"),
        ({"src/pkg/a.py": A2}, "has its reviewed bytes"),
        ({"src/pkg/a.py": A.upper()}, "64 lowercase hex"),
        ({"src/pkg/a.py": A[:63]}, "64 lowercase hex"),
        ({"src/pkg/a.py": float("nan")}, "64 lowercase hex"),
        ({"src/pkg/a.py": True}, "64 lowercase hex"),
        ({"src/pkg/a.py": ""}, "64 lowercase hex"),
        ({None: A}, "not bound"),
        (None, "must map"),
        (float("nan"), "must map"),
        ([("src/pkg/a.py", A)], "must map"),
    ]:
        with pytest.raises(ValueError, match=match):
            build(baseline)


def test_kit_checks_the_reviewed_baseline_at_the_revision(tmp_path, monkeypatch):
    from types import SimpleNamespace

    module, revision = _kit_repo(tmp_path, monkeypatch)
    spec = SimpleNamespace(reviewed_revision=revision, sources=["src/pkg/a.py", "src/pkg/c.py"])
    C = _digest(b"c = 1\n")
    manifest = {"reviewed_source_revision": revision, "sources": {"src/pkg/a.py": A2, "src/pkg/c.py": C},
                "reviewed_sources": {"src/pkg/a.py": A}, "changed_since_review": ["src/pkg/a.py", "src/pkg/c.py"]}
    module.check_reviewed_revision(spec, manifest)
    assert module.reviewed_digests(manifest) == ({"src/pkg/a.py": A}, ["src/pkg/a.py", "src/pkg/c.py"])
    for bad, match in [
        ({"reviewed_sources": {"src/pkg/a.py": A2}}, "has SHA-256"),
        ({"reviewed_sources": {"src/pkg/a.py": A2, "src/pkg/c.py": C}, "changed_since_review": []},
         "has SHA-256"),
        ({"changed_since_review": ["src/pkg/a.py"]}, "src/pkg/c.py does not exist"),
        ({"reviewed_sources": None}, "reviewed_sources must map"),
        ({"reviewed_sources": float("nan")}, "reviewed_sources must map"),
        ({"changed_since_review": "src/pkg/a.py"}, "must list paths"),
        ({"changed_since_review": [None, "src/pkg/c.py"]}, "must list paths"),
        ({"changed_since_review": [float("nan")]}, "must list paths"),
    ]:
        with pytest.raises(AssertionError, match=match):
            module.check_reviewed_revision(spec, {**manifest, **bad})
    # A path that exists at the revision needs a reviewed digest.
    spec.sources = ["src/pkg/a.py"]
    with pytest.raises(AssertionError, match="has no reviewed digest"):
        module.check_reviewed_revision(spec, {**manifest, "reviewed_sources": {}})
    for sources in (None, float("nan"), [], "text"):
        with pytest.raises(AssertionError, match="manifest sources must map"):
            module.reviewed_digests({"sources": sources})


def test_code_change_route_through_the_real_tug_spec(tmp_path, monkeypatch):
    """The real tug SPEC and kit build pass the gate for a src/ and a tests/ change (#9788).

    A package report binds style files and its reporting test besides src/.
    The kit records reviewed digests for all of them; the gate checks src/ only.
    """
    import dataclasses
    builder_path = "scripts/reports/build_tug_module_report.py"
    kit_path = "scripts/reports/module_report_kit.py"
    real = kit()
    tug = importlib.util.spec_from_file_location("revision_on_main_tug", ROOT / builder_path)
    # Load the real builder against a fresh kit so no cached module is reused.
    monkeypatch.setitem(sys.modules, "module_report_kit", real)
    module = importlib.util.module_from_spec(tug)
    tug.loader.exec_module(module)
    bound = real.all_sources(module.SPEC)
    for path in (*bound, builder_path, kit_path):
        target = tmp_path / path
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes((ROOT / path).read_bytes())
    subprocess.check_call(["git", "init", "-q", "-b", "main"], cwd=tmp_path)
    revision = _commit(tmp_path, "tug sources")

    builder = tmp_path / builder_path
    text = builder.read_text(encoding="utf-8")
    text, count = re.subn(r'^REVIEWED_REVISION = "[0-9a-f]{40}"$', f'REVIEWED_REVISION = "{revision}"',
                          text, flags=re.M)
    assert count == 1
    builder.write_text(text, encoding="utf-8")
    changed = ("src/digitalmodel/tug/towline.py", "tests/reporting/test_tug_module_report.py")
    baseline = {path: _digest((tmp_path / path).read_bytes()) for path in changed}
    for path in changed:
        with (tmp_path / path).open("ab") as handle:
            handle.write(b"\n# changed by the pull request\n")

    # Build the manifest with the temporary checkout's kit and the real spec.
    local = importlib.util.spec_from_file_location("revision_on_main_tmp_kit", tmp_path / kit_path)
    local_kit = importlib.util.module_from_spec(local)
    local.loader.exec_module(local_kit)
    monkeypatch.setattr(local_kit, "ROOT", tmp_path)
    monkeypatch.setattr(local_kit, "render", lambda *args: "")
    monkeypatch.setattr(local_kit, "readme", lambda *args: "")
    spec = dataclasses.replace(module.SPEC, reviewed_revision=revision, review_baseline=baseline)
    output = tmp_path / "docs/reports/modules/tug"
    local_kit.build(spec, {}, [], output)
    manifest = json.loads((output / "manifest.json").read_text(encoding="utf-8"))
    assert set(manifest["reviewed_sources"]) == set(bound)
    assert [p for p in manifest["reviewed_sources"] if not p.startswith("src/")], "expected non-src sources"
    assert manifest["changed_since_review"] == sorted(changed)
    subprocess.check_call(["git", "add", "docs"], cwd=tmp_path)
    check_report_revisions(tmp_path)

    # The gate still refuses the kept pin without the declaration.
    del manifest["reviewed_sources"], manifest["changed_since_review"]
    (output / "manifest.json").write_text(json.dumps(manifest), encoding="utf-8")
    with pytest.raises(AssertionError, match="does not hold src/digitalmodel/tug/towline.py"):
        check_report_revisions(tmp_path)
