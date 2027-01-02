"""Historical provenance uses retained bytes, never the live response code."""

from __future__ import annotations

import copy
import hashlib
import json
import os
import shutil
import subprocess
import sys
from contextlib import contextmanager
from pathlib import Path

import pytest

from digitalmodel.parametric import historical_provenance as history

ROOT = Path(__file__).resolve().parents[2]
INDEX = ROOT / "atlases" / "historical-provenance.json"
GIT_BINDINGS = (
    "GIT_DIR", "GIT_WORK_TREE", "GIT_COMMON_DIR", "GIT_INDEX_FILE",
    "GIT_OBJECT_DIRECTORY", "GIT_ALTERNATE_OBJECT_DIRECTORIES",
)


def _checkout_git_path(name, env):
    raw = subprocess.check_output(["git", "-C", str(ROOT), "rev-parse", "--git-path", name], env=env)
    return (ROOT / os.fsdecode(raw.strip())).resolve()


def _checkout_metadata(env):
    """Read only the caller metadata used by the disposable fixtures."""
    def git(*args):
        return subprocess.check_output(["git", "-C", str(ROOT), *args], env=env).strip()

    head_ref = git("rev-parse", "--symbolic-full-name", "HEAD").decode()
    metadata = {
        "revisions": git("rev-parse", "HEAD"),
        "refs": git("for-each-ref", "--format=%(refname) %(objectname)",
                    head_ref),
    }
    for name in ("HEAD", "config", "config.worktree"):
        path = _checkout_git_path(name, env)
        # An absent optional worktree config must remain absent as well.
        metadata[name] = hashlib.sha256(path.read_bytes()).hexdigest() if path.exists() else None
    # Compare the staged entries, not the index bytes: any `git status` or `git diff`
    # in this checkout (another test, another worker, an editor) may rewrite the
    # cached file times in the index without changing what is staged.
    index = _checkout_git_path("index", env)
    metadata["index"] = (
        hashlib.sha256(git("ls-files", "--stage", "-z")).hexdigest() if index.exists() else None
    )
    return metadata


def _run_fixture_child(tmp_path, inherited, *, expected_index=None):
    """Exercise real Git in children without changing caller state."""
    parent_env = dict(os.environ)
    child_env = parent_env.copy()
    for name in GIT_BINDINGS:
        child_env.pop(name, None)
    before = _checkout_metadata(child_env)
    child_env["GIT_CONFIG_PARAMETERS"] = f"'core.autocrlf={inherited}'"
    child_root = tmp_path / "child"
    child_root.mkdir()
    child_env["TMPDIR"] = str(child_root)
    child_env["TEMP"] = str(child_root)
    child_env["TMP"] = str(child_root)
    child_env["PYTHONDONTWRITEBYTECODE"] = "1"
    provenance = "tests/parametric/test_historical_provenance.py::"
    retention = "tests/parametric/test_historical_provenance_retention.py::"
    # Explicit node IDs cannot select this launcher recursively.
    selected = [
        provenance + "test_git_verifies_committed_artifacts_and_reports_checkout_drift[VERIFIED-crlf]",
        provenance + "test_git_verifies_committed_artifacts_and_reports_checkout_drift[NOT_EVALUATED-crlf]",
        provenance + "test_git_reports_no_drift_for_exact_checkout",
        provenance + "test_git_distinguishes_autocrlf_conversion_from_content_edits",
        retention + "test_workflow_local_merge_without_pull_ref",
    ]
    try:
        if expected_index is not None:
            assert _checkout_git_path("index", child_env) == expected_index
        result = subprocess.run(
            [sys.executable, "-m", "pytest", *selected, "-q", "-rA",
             "-p", "no:cacheprovider", "--basetemp=" + str(child_root / "pytest")],
            cwd=ROOT, env=child_env, capture_output=True, text=True, timeout=180,
        )
    finally:
        changed_variables = {
            name for name in parent_env.keys() | os.environ.keys()
            if parent_env.get(name) != os.environ.get(name)
        }
        assert not changed_variables, "Caller environment changed"
        snapshot_env = parent_env.copy()
        for name in GIT_BINDINGS:
            snapshot_env.pop(name, None)
        assert _checkout_metadata(snapshot_env) == before
    assert result.returncode == 0, result.stdout + result.stderr


@pytest.mark.parametrize("inherited", ["true", "input", "false"])
def test_fixture_git_settings_ignore_inherited_parameters(tmp_path, inherited):
    _run_fixture_child(tmp_path, inherited)


def test_fixture_child_ignores_parent_index(tmp_path, monkeypatch):
    clean_env = {key: value for key, value in os.environ.items() if key not in GIT_BINDINGS}
    expected_index = _checkout_git_path("index", clean_env)
    sentinel = tmp_path / "parent.index"
    sentinel.write_bytes(b"disposable parent index\n")
    original = sentinel.read_bytes()
    monkeypatch.setenv("GIT_INDEX_FILE", str(sentinel))
    assert _checkout_git_path("index", os.environ) == sentinel.resolve() != expected_index
    try:
        _run_fixture_child(tmp_path, "input", expected_index=expected_index)
    finally:
        assert sentinel.read_bytes() == original


@pytest.fixture(scope="module")
def fixture_clone(tmp_path_factory):
    """One clone of this repository for the module; each test copies it.

    A clone of a shallow checkout (the default in CI) cannot hard-link the
    source objects and writes a new pack: about 10 s for every clone (PRO-133).
    """
    env = dict(os.environ)
    for name in GIT_BINDINGS:
        env.pop(name, None)
    clone = tmp_path_factory.mktemp("provenance-clone") / "checkout"
    subprocess.run(
        ["git", "clone", "--shared", "--no-checkout", "--single-branch",
         "--origin", "fixture", str(ROOT), str(clone)],
        env=env, check=True, capture_output=True,
    )
    return clone


def _link_pack(source, target):
    """Hard-link the immutable pack files; copy everything else."""
    if Path(source).parent.name == "pack":
        try:
            os.link(source, target)
            return target
        except OSError:
            pass
    return shutil.copy2(source, target)


@pytest.mark.parametrize("detached", [False, True])
def test_checkout_metadata_ignores_remote_tracking_refs(tmp_path, monkeypatch, fixture_clone, detached):
    """Missing or moved remote refs cannot change a shallow caller snapshot."""
    env = dict(os.environ)
    for name in GIT_BINDINGS:
        env.pop(name, None)
    checkout = tmp_path / "checkout"
    shutil.copytree(fixture_clone, checkout, copy_function=_link_pack)
    monkeypatch.setattr(sys.modules[__name__], "ROOT", checkout)

    def git(*args, data=None):
        return subprocess.check_output(
            ["git", "-C", str(checkout), *args], env=env, input=data,
        ).strip()

    # The shallow boundary makes parent lookups fail; the snapshot must not need one.
    (checkout / ".git" / "shallow").write_bytes(git("rev-parse", "HEAD") + b"\n")
    assert git("rev-parse", "--is-shallow-repository") == b"true"
    assert subprocess.run(
        ["git", "-C", str(checkout), "rev-parse", "--verify", "-q", "HEAD^"],
        env=env, capture_output=True,
    ).returncode == 1
    if detached:
        git("update-ref", "--no-deref", "HEAD", git("rev-parse", "HEAD").decode())
    before = _checkout_metadata(env)
    assert before["revisions"] == git("rev-parse", "HEAD")
    head_ref = git("rev-parse", "--symbolic-full-name", "HEAD").decode()
    assert before["refs"] == git(
        "for-each-ref", "--format=%(refname) %(objectname)", head_ref,
    )
    # Reuse the retained identity without requiring contributor configuration.
    headers = git("cat-file", "commit", "HEAD").split(b"\n\n", 1)[0].splitlines()
    identity = [line for line in headers if line.startswith((b"author ", b"committer "))]
    commit = b"\n".join([
        b"tree " + git("rev-parse", "HEAD^{tree}"),
        b"parent " + git("rev-parse", "HEAD"),
        *identity, b"", b"Move remote ref\n",
    ])
    moved = git("hash-object", "-t", "commit", "-w", "--stdin", data=commit).decode()
    assert moved != before["revisions"].decode()
    assert git("rev-parse", moved + "^1") == before["revisions"]
    for revision in ("HEAD", moved):
        git("update-ref", "refs/remotes/origin/main", revision)
        assert _checkout_metadata(env) == before


@pytest.mark.parametrize("bytecode_setting", [None, ""])
def test_fixture_child_disables_bytecode(tmp_path, monkeypatch, bytecode_setting):
    """Check the real child launch when its caller permits bytecode writes."""
    if bytecode_setting is None:
        monkeypatch.delenv("PYTHONDONTWRITEBYTECODE", raising=False)
    else:
        monkeypatch.setenv("PYTHONDONTWRITEBYTECODE", bytecode_setting)
    run = subprocess.run

    def checked_run(args, **kwargs):
        if args[:3] == [sys.executable, "-m", "pytest"]:
            assert kwargs["env"].get("PYTHONDONTWRITEBYTECODE") == "1"
        return run(args, **kwargs)

    monkeypatch.setattr(subprocess, "run", checked_run)
    _run_fixture_child(tmp_path, "input")


def test_independent_raw_fingerprint_vector():
    """Hand construction of the legacy refresh.py hash, not a response solve.

    Source stream = UTF-8(path) || raw bytes in declared order. Input hash =
    SHA256(raw input). Final hash = SHA256(sorted-key JSON of the five fields).
    The toy bytes and empty standards are test inputs, not engineering values.
    """
    spec = {"physics": "linear", "response": "value", "axes": []}
    basis = {
        "spec": spec,
        "response_kwargs": {},
        "standards": [],
        "input_sha256": hashlib.sha256(b"input\r\n").hexdigest(),
        "source_sha256": hashlib.sha256(b"a.pyx\r\nb.pyy\n").hexdigest(),
    }
    expected = hashlib.sha256(json.dumps(basis, sort_keys=True).encode()).hexdigest()
    assert history.legacy_fingerprint(
        spec, {}, [], b"input\r\n", [("a.py", b"x\r\n"), ("b.py", b"y\n")]
    ) == expected


@pytest.fixture(scope="module")
def inventory():
    return history.load_index(ROOT)


def test_inventory_covers_every_computed_manifest(inventory):
    import yaml

    expected = set()
    for path in (ROOT / "atlases").glob("*/*/manifest.yaml"):
        provenance = yaml.safe_load(path.read_text(encoding="utf-8"))["provenance"]
        if provenance.get("code_version") and provenance.get("content_fingerprint"):
            expected.add(path.relative_to(ROOT).as_posix())
    assert {row["manifest"] for row in inventory["atlases"]} == expected


def test_atlas_reader_rejects_existence_only_legacy_evidence():
    revision = "3256bab95f84da3d9fadce8d5dcf8458d66d1eb4"
    with pytest.raises(history.EvidenceError):
        history.git_reader(ROOT, revision)("docs/registry/implementation-map.yaml")


def test_all_retained_bases_reconstruct(inventory):
    with history.repository_snapshot():
        for row in inventory["atlases"]:
            result = history.verify_git(row, ROOT, retained_ref="origin/main")
            assert result["status"] == row["status"], row["manifest"]
            if result["status"] == "VERIFIED":
                assert result["fingerprint"] == row["content_fingerprint"]
            else:
                assert result["reason"] == row["reason"]


def test_snapshot_asks_git_once_and_still_rejects_changed_evidence(inventory, monkeypatch):
    """Reuse covers Git answers only: each record is still checked on its own."""
    good = next(r for r in inventory["atlases"]
                if r["status"] == "VERIFIED" and "source_revision" in r)
    bad = copy.deepcopy(good)
    bad["sources"][next(iter(bad["sources"]))] = "0" * 64
    unknown = {**copy.deepcopy(good), "source_revision": "0" * 40}
    expected = history.verify_git(good, ROOT)
    asked, run = [], history._run_git

    def counted(root, *args, input_bytes=None):
        asked.append((args, input_bytes))
        return run(root, *args, input_bytes=input_bytes)

    monkeypatch.setattr(history, "_run_git", counted)
    with history.repository_snapshot():
        assert history.verify_git(good, ROOT) == expected
        for _ in range(2):  # a stored failure is raised again
            with pytest.raises(history.EvidenceError):
                history.verify_git(unknown, ROOT)
        with pytest.raises(history.EvidenceError, match="digest mismatch"):
            history.verify_git(bad, ROOT)
        assert history.verify_git(good, ROOT) == expected
        questions = [args for args, data in asked if data is None]
        assert len(questions) == len(set(questions))
        # The four artifacts of the working tree are hashed again for each good record.
        assert sum(args[0] == "hash-object" for args, _ in asked) == 2 * len(good["artifacts"])
    asked.clear()
    assert history.verify_git(good, ROOT) == expected
    assert asked, "nothing is kept after the block"


def test_snapshot_blob_reader_matches_git_and_rejects_other_objects():
    head = history._git(ROOT, "rev-parse", "HEAD").decode().strip()
    blob = history._tree_entry(ROOT, head, "AGENTS.md").split(None, 3)[2].decode()
    expected = history._git(ROOT, "cat-file", "blob", blob)
    with history.repository_snapshot():
        for unavailable in ("0" * 40, head):  # a missing object and a commit
            with pytest.raises(OSError):
                history._blob(ROOT, unavailable)
        assert history._blob(ROOT, blob) == expected
        reader = history._SNAPSHOT.get()[(str(ROOT), "blob reader")]
        assert reader._process.poll() is None
    assert reader._process.poll() == 0, "the Git process ends with the snapshot"


def test_historical_viv_standards_are_not_current_defaults(inventory):
    row = next(r for r in inventory["atlases"] if "/862a28080fc9/" in r["manifest"])
    assert row["basis"]["standards"] == [{"id": "DNV-RP-F105", "edition": "2017-06"}]
    assert history.verify_git(row, ROOT)["status"] == "VERIFIED"


@pytest.fixture
def retained_record(inventory):
    # The index is sorted by manifest; pick a retained row, not a regeneration row.
    return copy.deepcopy(next(r for r in inventory["atlases"]
                              if r["status"] == "VERIFIED" and "source_revision" in r))


def test_archive_reconstruction_without_git(retained_record, tmp_path):
    row = retained_record
    reader = history.git_reader(ROOT, row["source_revision"])
    for name in row["sources"]:
        path = tmp_path / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(reader(name))
    assert history.verify_sources(row, history.archive_reader(tmp_path)) == row["content_fingerprint"]


@pytest.mark.parametrize("damage", ["missing", "changed", "crlf", "symlink"])
def test_archive_rejects_unavailable_or_mismatched_bytes(retained_record, tmp_path, damage):
    row = retained_record
    reader = history.git_reader(ROOT, row["source_revision"])
    for name in row["sources"]:
        path = tmp_path / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(reader(name))
    name = next(iter(row["sources"]))
    path = tmp_path / name
    if damage == "missing":
        # Exercise an absent archive without deleting retained evidence.
        archive = tmp_path / "absent"
    elif damage == "symlink":
        archive = tmp_path / "redirected"
        archive.symlink_to(tmp_path, target_is_directory=True)
    else:
        archive = tmp_path
        path.write_bytes(path.read_bytes() + (b"\r\n" if damage == "crlf" else b"changed"))
    with pytest.raises(history.EvidenceError):
        history.verify_sources(row, history.archive_reader(archive))


@pytest.mark.parametrize("field", ["source_revision", "content_fingerprint", "basis", "sources"])
def test_git_rejects_mismatched_evidence(retained_record, field):
    row = retained_record
    if field == "source_revision":
        row[field] = "0" * 40  # Synthetic unavailable object ID, not an engineering limit.
    elif field == "content_fingerprint":
        row[field] = "0" * 64
    elif field == "basis":
        row[field]["standards"] = [{"id": "unavailable", "edition": "unknown"}]
    else:
        row[field].pop(next(iter(row[field])))
    with pytest.raises(history.EvidenceError):
        history.verify_git(row, ROOT)


def test_git_rejects_unretained_revision(retained_record):
    with pytest.raises(history.EvidenceError, match="retained"):
        history.verify_git(retained_record, ROOT, retained_ref="missing-retention-ref")


@pytest.fixture
def regeneration_record(inventory):
    manifest = "atlases/rao_tabulation/f3acf821a481/manifest.yaml"
    return copy.deepcopy(next(row for row in inventory["atlases"] if row["manifest"] == manifest))


def test_regeneration_resolves_matching_committed_publication(regeneration_record):
    row = regeneration_record
    revision = history._regeneration_revision(row, ROOT)
    assert revision == "2fa4537222d3fb374f5b36e9dd3165fe239d51bc"
    history.verify_artifacts(row, ROOT, revision=revision)
    assert history.verify_sources(row, history.git_reader(ROOT, revision)) == row["content_fingerprint"]


def test_new_publication_at_legacy_path_requires_its_own_search(regeneration_record):
    row = regeneration_record
    row["sources"][history.WRAPPER] = "0" * 64
    assert history.legacy_evidence.publication_revision(ROOT, row) is None


@pytest.mark.parametrize("field", ["sources", "artifacts", "content_fingerprint"])
def test_regeneration_rejects_unpublished_or_changed_evidence(regeneration_record, field):
    row = regeneration_record
    if field == "content_fingerprint":
        row[field] = "0" * 64
    else:
        row[field][next(iter(row[field]))] = "0" * 64
    with pytest.raises(history.EvidenceError, match="No committed publication matches"):
        history.verify_git(row, ROOT)


def test_regeneration_selection_cannot_replace_pinned_revision(retained_record):
    row = retained_record
    row["source_publication"] = "first-matching-artifact-publication"
    with pytest.raises(history.EvidenceError, match="Ambiguous source publication"):
        history.verify_git(row, ROOT)


@pytest.mark.parametrize("path", ["../escape", "/absolute", "a/../b", "a\\b"])
def test_archive_paths_are_relative_and_unredirected(path, tmp_path):
    with pytest.raises(history.EvidenceError):
        history.archive_reader(tmp_path)(path)


def test_archive_allows_symlink_above_root(tmp_path):
    parent = tmp_path / "parent"
    root = parent / "archive"
    root.mkdir(parents=True)
    (root / "evidence.txt").write_bytes(b"retained bytes\r\n")
    linked_parent = tmp_path / "linked-parent"
    linked_parent.symlink_to(parent, target_is_directory=True)
    assert history.archive_reader(linked_parent / "archive")("evidence.txt") == b"retained bytes\r\n"


@pytest.mark.parametrize("location", ["root", "directory", "file"])
def test_archive_rejects_links_at_or_below_root(tmp_path, location):
    original = tmp_path / "original"
    original.mkdir()
    (original / "evidence.txt").write_bytes(b"retained bytes\n")
    root = tmp_path / "archive"
    if location == "root":
        root.symlink_to(original, target_is_directory=True)
        name = "evidence.txt"
    else:
        root.mkdir()
        if location == "directory":
            (root / "nested").symlink_to(original, target_is_directory=True)
            name = "nested/evidence.txt"
        else:
            (root / "evidence.txt").symlink_to(original / "evidence.txt")
            name = "evidence.txt"
    with pytest.raises(history.EvidenceError, match="Redirected evidence"):
        history.archive_reader(root)(name)


@pytest.mark.parametrize("location", ["root", "directory"])
def test_archive_rejects_resolved_redirection(tmp_path, monkeypatch, location):
    """Model a directory junction on platforms without native junctions."""
    root = tmp_path / "archive"
    redirected = root if location == "root" else root / "nested"
    redirected.mkdir(parents=True)
    (redirected / "evidence.txt").write_bytes(b"external evidence\n")
    target = tmp_path / "external"
    target.mkdir()
    resolve = Path.resolve

    def resolve_redirected(path, *args, **kwargs):
        if path == redirected or redirected in path.parents:
            path = target / path.relative_to(redirected)
        return resolve(path, *args, **kwargs)

    monkeypatch.setattr(Path, "resolve", resolve_redirected)
    name = "evidence.txt" if location == "root" else "nested/evidence.txt"
    with pytest.raises(history.EvidenceError, match="Redirected evidence"):
        history.archive_reader(root)(name)


@pytest.mark.skipif(sys.platform != "win32", reason="Requires Windows directory junctions")
@pytest.mark.parametrize("location", ["root", "directory"])
def test_archive_rejects_windows_junctions(tmp_path, location):
    target = tmp_path / "external"
    target.mkdir()
    (target / "evidence.txt").write_bytes(b"external evidence\n")
    root = tmp_path / "archive"
    if location == "root":
        junction = root
        name = "evidence.txt"
    else:
        root.mkdir()
        junction = root / "nested"
        name = "nested/evidence.txt"
    subprocess.run(
        ["cmd", "/c", "mklink", "/J", str(junction), str(target)],
        check=True, capture_output=True,
        creationflags=getattr(subprocess, "CREATE_NO_WINDOW", 0),
    )
    assert not junction.is_symlink()
    with pytest.raises(history.EvidenceError, match="Redirected evidence"):
        history.archive_reader(root)(name)


def test_live_artifact_tampering_is_rejected(retained_record, tmp_path):
    row = retained_record
    for name in row["artifacts"]:
        path = tmp_path / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes((ROOT / name).read_bytes())
    manifest = tmp_path / row["manifest"]
    manifest.write_bytes(manifest.read_bytes() + b"# changed\n")
    with pytest.raises(history.EvidenceError, match="digest"):
        history.verify_artifacts(row, tmp_path)


@pytest.fixture(params=["VERIFIED", "NOT_EVALUATED"])
def artifact_checkout(inventory, tmp_path, tmp_path_factory, monkeypatch, request):
    """Share read-only Git objects while keeping artifact edits temporary."""
    for key in GIT_BINDINGS:
        monkeypatch.delenv(key, raising=False)
    assert tmp_path.resolve().is_relative_to(tmp_path_factory.getbasetemp().resolve())
    # Explicit defaults make raw-CRLF drift tests independent of global config.
    monkeypatch.delenv("GIT_CONFIG_PARAMETERS", raising=False)
    monkeypatch.setenv("GIT_CONFIG_COUNT", "1")
    monkeypatch.setenv("GIT_CONFIG_KEY_0", "core.autocrlf")
    monkeypatch.setenv("GIT_CONFIG_VALUE_0", "false")
    row = copy.deepcopy(next(r for r in inventory["atlases"]
                             if r["status"] == request.param and "source_revision" in r))
    git_dir = subprocess.check_output(
        ["git", "-C", str(ROOT), "rev-parse", "--absolute-git-dir"], text=True,
    ).strip()
    (tmp_path / ".git").write_text(f"gitdir: {git_dir}\n", encoding="utf-8", newline="\n")
    evidence = history.legacy_evidence.MANIFEST
    needed = {evidence.name, "blobs", *row["sources"].values(), *row["artifacts"].values()}
    shutil.copytree(ROOT / evidence.parent, tmp_path / evidence.parent,
                    ignore=lambda _directory, names: set(names) - needed)
    for name in row["artifacts"]:
        path = tmp_path / name
        assert path.resolve().is_relative_to(tmp_path.resolve())
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(subprocess.check_output(["git", "-C", str(ROOT), "show", f"HEAD:{name}"]))
    return row, tmp_path


@contextmanager
def _assert_checkout_preserved(root, *, damaged):
    """Compare raw fixture files and the shared caller metadata across one call."""
    def file_digests():
        return {
            path.relative_to(root).as_posix(): hashlib.sha256(path.read_bytes()).hexdigest()
            for path in root.rglob("*")
            if path.relative_to(root).as_posix() not in damaged and path.is_file()
        }

    env = {key: value for key, value in os.environ.items() if key not in GIT_BINDINGS}
    before_files = file_digests()
    before_metadata = _checkout_metadata(env)
    try:
        yield
    finally:
        assert _checkout_metadata(env) == before_metadata
        assert file_digests() == before_files


@pytest.mark.parametrize("damage", ["crlf", "changed", "missing", "symlink"])
def test_git_verifies_committed_artifacts_and_reports_checkout_drift(artifact_checkout, damage):
    row, root = artifact_checkout
    if damage == "crlf":
        changed = []
        for name in row["artifacts"]:
            if Path(name).suffix in {".yaml", ".json"}:
                path = root / name
                path.write_bytes(path.read_bytes().replace(b"\n", b"\r\n"))
                changed.append(name)
    else:
        name = row["manifest"]
        changed = [name]
        path = root / name
        if damage == "changed":
            path.write_bytes(path.read_bytes() + b"# changed\n")
        else:
            retained = path.with_name("retained-" + path.name)
            path.rename(retained)
            if damage == "symlink":
                path.symlink_to(retained)
    with _assert_checkout_preserved(root, damaged=changed):
        result = history.verify_git(row, root)
    assert result["status"] == row["status"]
    assert result["working_tree_drift"] == sorted(changed)
    assert subprocess.check_output(
        ["git", "-C", str(root), "config", "--get", "core.autocrlf"], text=True,
    ).strip() == "false"


def test_git_reports_no_drift_for_exact_checkout(artifact_checkout):
    row, root = artifact_checkout
    with _assert_checkout_preserved(root, damaged=()):
        result = history.verify_git(row, root)
    assert result["status"] == row["status"]
    assert result["working_tree_drift"] == []


@pytest.mark.parametrize("autocrlf", ["true", "input"])
@pytest.mark.parametrize("edited", [False, True])
def test_git_distinguishes_autocrlf_conversion_from_content_edits(
    artifact_checkout, monkeypatch, edited, autocrlf,
):
    row, root = artifact_checkout
    # Process-local configuration leaves the shared repository config untouched.
    monkeypatch.delenv("GIT_CONFIG_PARAMETERS", raising=False)
    monkeypatch.setenv("GIT_CONFIG_COUNT", "1")
    monkeypatch.setenv("GIT_CONFIG_KEY_0", "core.autocrlf")
    monkeypatch.setenv("GIT_CONFIG_VALUE_0", autocrlf)
    for name in row["artifacts"]:
        if Path(name).suffix in {".yaml", ".json"}:
            path = root / name
            path.write_bytes(path.read_bytes().replace(b"\n", b"\r\n"))
    if edited:
        path = root / row["manifest"]
        path.write_bytes(path.read_bytes() + b"# changed\r\n")
    # The converted checkout bytes are the baseline, including their CRLF endings.
    damaged = [row["manifest"]] if edited else []
    with _assert_checkout_preserved(root, damaged=damaged):
        result = history.verify_git(row, root)
    assert result["status"] == row["status"]
    assert result["working_tree_drift"] == ([row["manifest"]] if edited else [])
    assert subprocess.check_output(
        ["git", "-C", str(root), "config", "--get", "core.autocrlf"], text=True,
    ).strip() == autocrlf


def test_git_rejects_committed_artifact_digest_mismatch(artifact_checkout):
    row, root = artifact_checkout
    row["artifacts"][row["manifest"]] = "0" * 64
    with pytest.raises(history.EvidenceError, match="Artifact digest mismatch"):
        history.verify_git(row, root)


def test_wrapper_is_bound_even_when_legacy_hash_omits_it(retained_record):
    row = retained_record
    original = history.git_reader(ROOT, row["source_revision"])

    def changed(name):
        data = original(name)
        return data + b"# changed wrapper\n" if name == history.WRAPPER else data

    with pytest.raises(history.EvidenceError, match="Source digest mismatch"):
        history.verify_sources(row, changed)


def test_missing_wrapper_digest_is_rejected(retained_record):
    row = retained_record
    row["sources"].pop(history.WRAPPER)
    with pytest.raises(history.EvidenceError, match="inventory mismatch"):
        history.verify_sources(row, history.git_reader(ROOT, row["source_revision"]))


def test_unsupported_algorithm_is_rejected(retained_record):
    retained_record["algorithm"] = "unknown"
    with pytest.raises(history.EvidenceError, match="Unsupported"):
        history.verify_sources(retained_record, lambda name: b"")


def test_declared_gap_does_not_hide_source_corruption(inventory):
    row = next(r for r in inventory["atlases"] if r["status"] == "NOT_EVALUATED")
    row = copy.deepcopy(row)
    name = next(iter(row["sources"]))
    row["sources"][name] = "0" * 64
    with pytest.raises(history.EvidenceError, match="Source digest mismatch"):
        history.verify_git(row, ROOT)


@pytest.mark.parametrize("status", ["VERIFIED", "NOT_EVALUATED", "REJECTED"])
def test_cli_reports_status_and_refuses_incomplete_audit(
    retained_record, tmp_path, monkeypatch, capsys, status,
):
    index = tmp_path / "index.json"
    index.write_text(json.dumps({"atlases": [retained_record]}), encoding="utf-8", newline="\n")

    def verify(*args, **kwargs):
        if status == "REJECTED":
            raise history.EvidenceError("Unavailable evidence")
        return {"status": status}

    monkeypatch.setattr(history, "verify_git", verify)
    assert history.main(["--index", str(index)]) == int(status != "VERIFIED")
    assert json.loads(capsys.readouterr().out)["status"] == status


def test_cli_exits_nonzero_on_checkout_content_drift(
    artifact_checkout, monkeypatch, capsys,
):
    row, root = artifact_checkout
    path = root / row["manifest"]
    path.write_bytes(path.read_bytes() + b"# changed\n")
    index = root / "index.json"
    index.write_text(json.dumps({"atlases": [row]}), encoding="utf-8", newline="\n")
    verify = history.verify_git

    def verify_checkout(record, *, retained_ref):
        return verify(record, root, retained_ref=retained_ref)

    monkeypatch.setattr(history, "verify_git", verify_checkout)
    with _assert_checkout_preserved(root, damaged=[row["manifest"]]):
        assert history.main(["--index", str(index)]) == 1
    result = json.loads(capsys.readouterr().out)
    assert result["status"] == row["status"]
    assert result["working_tree_drift"] == [row["manifest"]]


def test_cli_reads_utf8_index_under_legacy_default(retained_record, tmp_path, monkeypatch, capsys):
    index = tmp_path / "index.json"
    index.write_text(
        json.dumps({"atlases": [retained_record], "description": "\u00e9vidence"}, ensure_ascii=False),
        encoding="utf-8", newline="\n",
    )
    read_text = Path.read_text

    def legacy_read_text(path, encoding=None, errors=None):
        return read_text(path, encoding=encoding or "ascii", errors=errors)

    monkeypatch.setattr(Path, "read_text", legacy_read_text)
    assert history.main(["--index", str(index)]) == 0
    assert json.loads(capsys.readouterr().out)["status"] == "VERIFIED"


def test_documented_worked_example(monkeypatch):
    document = ROOT / "docs/plans/parametric-refresh/historical-provenance.md"
    text = document.read_text(encoding="utf-8")
    example = text.split("```python\n", 1)[1].split("```", 1)[0]
    monkeypatch.chdir(ROOT)
    namespace = {}
    exec(compile(example, document.name, "exec"), namespace)
    assert namespace["answer"]["fingerprint"] in text
