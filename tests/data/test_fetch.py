# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Exercise retrieval against disposable stores and repository roots."""
import hashlib
import importlib.util
import os
import stat
from pathlib import Path
import subprocess
import sys

import pytest


SCRIPT = Path(__file__).resolve().parents[2] / "scripts/data/fetch.py"


@pytest.fixture
def fetch_module():
    spec = importlib.util.spec_from_file_location("store_fetch", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.fixture
def store_case(tmp_path, monkeypatch):
    root = tmp_path / "repo"
    root.mkdir()
    (root / "data").mkdir()
    payload = b"stored payload\n"
    digest = hashlib.sha256(payload).hexdigest()
    store_id = f"blobs/sha256/{digest[:2]}/{digest}.dat"
    (root / "data/MANIFEST.tsv").write_text(
        "path\tbytes\tsha256\tstore_id\n"
        f"data/sample.dat\t{len(payload)}\t{digest}\t{store_id}\n"
    )
    store = tmp_path / "store"
    blob = store / "data/digitalmodel" / store_id
    blob.parent.mkdir(parents=True)
    blob.write_bytes(payload)
    monkeypatch.setenv("ACE_DATA_ROOT", str(store))
    monkeypatch.delenv("ACE_DATA_REMOTE", raising=False)
    return root, blob, store_id, payload


@pytest.mark.parametrize("selector", ["data/sample.dat", "data/*.dat", "id"])
def test_fetch_by_path_glob_or_id(fetch_module, store_case, selector):
    root, _, store_id, payload = store_case
    selector = store_id if selector == "id" else selector
    assert fetch_module.main([selector], repo_root=root) == 0
    assert (root / "data/sample.dat").read_bytes() == payload


def test_corrupt_blob_preserves_destination(fetch_module, store_case):
    root, blob, store_id, _ = store_case
    blob.write_bytes(b"damaged payload")
    target = root / "data/sample.dat"
    target.write_bytes(b"keep existing bytes")
    assert fetch_module.main([store_id], repo_root=root) != 0
    assert target.read_bytes() == b"keep existing bytes"


def test_no_store_prints_instruction(fetch_module, store_case, monkeypatch, capsys):
    root, _, store_id, _ = store_case
    monkeypatch.delenv("ACE_DATA_ROOT")
    assert fetch_module.main([store_id], repo_root=root) != 0
    assert "ACE_DATA_ROOT" in capsys.readouterr().err
    assert not (root / "data/sample.dat").exists()


def test_reachable_store_missing_blob_fails(fetch_module, store_case):
    root, blob, _, _ = store_case
    row = fetch_module.read_manifest(root)[0]
    blob.unlink()
    with pytest.raises(FileNotFoundError) as error:
        fetch_module.fetch_row(root, row)
    assert not isinstance(error.value, fetch_module.StoreUnavailable)


def test_missing_mounted_blob_is_not_masked_by_remote(fetch_module, store_case, monkeypatch):
    root, blob, _, _ = store_case
    blob.unlink()
    monkeypatch.setenv("ACE_DATA_REMOTE", "store-role:archive")

    def unreachable(*args, **kwargs):
        raise subprocess.TimeoutExpired("scp", 120)

    monkeypatch.setattr(fetch_module.subprocess, "run", unreachable)
    with pytest.raises(FileNotFoundError) as error:
        fetch_module.fetch_row(root, fetch_module.read_manifest(root)[0])
    assert not isinstance(error.value, fetch_module.StoreUnavailable)


def test_malformed_manifest_is_reported(fetch_module, store_case, capsys):
    root, _, store_id, _ = store_case
    (root / "data/MANIFEST.tsv").write_text("path\tbytes\tsha256\tstore_id\ndata/sample.dat\n")
    assert fetch_module.main([store_id], repo_root=root) != 0
    assert "Invalid manifest" in capsys.readouterr().err


def test_unreachable_mount_is_unavailable(fetch_module, store_case, monkeypatch, tmp_path):
    root, _, _, _ = store_case
    monkeypatch.setenv("ACE_DATA_ROOT", str(tmp_path / "unmounted"))
    with pytest.raises(fetch_module.StoreUnavailable):
        fetch_module.fetch_row(root, fetch_module.read_manifest(root)[0])


def test_unset_cli_is_nonzero(monkeypatch):
    monkeypatch.delenv("ACE_DATA_ROOT", raising=False)
    monkeypatch.delenv("ACE_DATA_REMOTE", raising=False)
    result = subprocess.run(
        [sys.executable, str(SCRIPT), "missing"],
        capture_output=True, text=True, env=os.environ.copy(),
    )
    assert result.returncode != 0
    assert "ACE_DATA_ROOT" in result.stderr


def test_path_traversal_rejected(fetch_module, store_case):
    root, _, store_id, payload = store_case
    manifest = root / "data/MANIFEST.tsv"
    manifest.write_text(manifest.read_text().replace("data/sample.dat", "../escape.dat"))
    assert fetch_module.main([store_id], repo_root=root) != 0
    assert not (root.parent / "escape.dat").exists()


def test_symlink_destination_rejected(fetch_module, store_case, tmp_path):
    root, _, store_id, _ = store_case
    outside = tmp_path / "outside"
    outside.mkdir()
    (root / "data/sample.dat").symlink_to(outside / "sample.dat")
    assert fetch_module.main([store_id], repo_root=root) != 0
    assert not (outside / "sample.dat").exists()


def test_hardlinked_destination_preserves_other_link(fetch_module, store_case, tmp_path):
    root, _, store_id, payload = store_case
    outside = tmp_path / "shared.dat"
    outside.write_bytes(b"preserve other link")
    (root / "data/sample.dat").hardlink_to(outside)
    assert fetch_module.main([store_id], repo_root=root) == 0
    assert outside.read_bytes() == b"preserve other link"
    assert (root / "data/sample.dat").read_bytes() == payload


def test_restored_file_is_readable(fetch_module, store_case):
    root, _, store_id, _ = store_case
    assert fetch_module.main([store_id], repo_root=root) == 0
    assert (root / "data/sample.dat").stat().st_mode & 0o444 == 0o444


def test_remote_fetch_verifies_bytes(fetch_module, store_case, monkeypatch):
    root, blob, store_id, payload = store_case
    monkeypatch.delenv("ACE_DATA_ROOT")
    monkeypatch.setenv("ACE_DATA_REMOTE", "store-role:archive")
    commands = []

    def transfer(command, **kwargs):
        commands.append(command)
        Path(command[-1]).write_bytes(payload)
        return subprocess.CompletedProcess(command, 0)

    monkeypatch.setattr(fetch_module.subprocess, "run", transfer)
    assert fetch_module.main([store_id], repo_root=root) == 0
    assert commands[0][0] == "scp"
    assert commands[0][-2].endswith("/data/digitalmodel/" + store_id)
    assert (root / "data/sample.dat").read_bytes() == payload


@pytest.mark.parametrize("diagnostic,exception", [
    (b"Connection refused", "StoreUnavailable"),
    (b"Could not resolve hostname", "StoreUnavailable"),
    (b"Permission denied", "ValueError"),
    (b"No such file or directory", "ValueError"),
])
def test_remote_failure_layer(fetch_module, store_case, monkeypatch, diagnostic, exception):
    root, _, store_id, _ = store_case
    monkeypatch.delenv("ACE_DATA_ROOT")
    monkeypatch.setenv("ACE_DATA_REMOTE", "store-role:archive")

    def transfer(command, **kwargs):
        stderr = b"" if "-q" in command else diagnostic
        raise subprocess.CalledProcessError(255, command, stderr=stderr)

    monkeypatch.setattr(fetch_module.subprocess, "run", transfer)
    error_type = ValueError if exception == "ValueError" else fetch_module.StoreUnavailable
    with pytest.raises(error_type):
        fetch_module.fetch_row(root, fetch_module.select_rows(fetch_module.read_manifest(root), store_id)[0])


def test_store_marker_skip_reason(tmp_path, monkeypatch):
    monkeypatch.delenv("ACE_DATA_ROOT", raising=False)
    monkeypatch.delenv("ACE_DATA_REMOTE", raising=False)
    probe = tmp_path / "probe.py"
    probe.write_text(
        "import pytest\n"
        "from importlib.util import spec_from_file_location, module_from_spec\n"
        f"s = spec_from_file_location('store_fixtures', {str(SCRIPT.parents[2] / 'tests/conftest.py')!r})\n"
        "m = module_from_spec(s)\ns.loader.exec_module(m)\n"
        "store_file = m.store_file\n"
        "store_data_marker = m.store_data_marker\n"
        "@pytest.mark.store_data('missing-id')\n"
        "def test_missing():\n    raise AssertionError('must skip')\n"
    )
    result = subprocess.run(
        [sys.executable, "-m", "pytest", "-c", str(SCRIPT.parents[2] / "pytest.ini"), str(probe), "-rs", "-o",
         f"cache_dir={tmp_path / 'pytest-cache'}"],
        cwd=SCRIPT.parents[2], capture_output=True, text=True,
    )
    assert result.returncode == 0, result.stdout + result.stderr
    assert "store_data: missing-id not available (store not reachable); run scripts/data/fetch.py missing-id" in result.stdout


def test_bare_store_marker_skip_reason(tmp_path, monkeypatch):
    monkeypatch.delenv("ACE_DATA_ROOT", raising=False)
    monkeypatch.delenv("ACE_DATA_REMOTE", raising=False)
    probe = tmp_path / "probe.py"
    probe.write_text(
        "import pytest\n"
        "from importlib.util import spec_from_file_location, module_from_spec\n"
        f"s = spec_from_file_location('store_fixtures', {str(SCRIPT.parents[2] / 'tests/conftest.py')!r})\n"
        "m = module_from_spec(s)\ns.loader.exec_module(m)\n"
        "store_file = m.store_file\n"
        "store_data_marker = m.store_data_marker\n"
        "@pytest.mark.store_data\n"
        "def test_missing():\n    raise AssertionError('must skip')\n"
    )
    env = os.environ.copy()
    for key in ("GIT_DIR", "GIT_WORK_TREE", "GIT_COMMON_DIR", "GIT_INDEX_FILE"):
        env.pop(key, None)
    result = subprocess.run(
        [sys.executable, "-m", "pytest", "-c", str(SCRIPT.parents[2] / "pytest.ini"), str(probe), "-rs", "-o",
         f"cache_dir={tmp_path / 'pytest-cache'}"],
        cwd=SCRIPT.parents[2], capture_output=True, text=True, env=env,
    )
    assert result.returncode == 0, result.stdout + result.stderr
    assert "store_data: <id> not available (store not reachable); run scripts/data/fetch.py <id>" in result.stdout


@pytest.mark.parametrize("path", [
    ".git", ".git/config", ".git/hooks/pre-commit", "nested/.git/objects/blob",
    ".GIT/HEAD", "nested/.Git/config", ".git./config", ".git /config",
])
def test_git_metadata_destinations_rejected(fetch_module, store_case, path):
    """Git repository-layout: .git is metadata, including a worktree gitfile.

    Each literal path contains a metadata component; rejection is expected
    before retrieval, with sentinel bytes preserved and no added paths.
    Source: https://git-scm.com/docs/gitrepository-layout (Git 2.51.1).
    Case and trailing-dot/space variants are rejected for portable manifests.
    """
    root, _, _, _ = store_case
    (root / ".git").write_bytes(b"gitdir: preserved metadata")
    manifest = root / "data/MANIFEST.tsv"
    manifest.write_text(manifest.read_text().replace("data/sample.dat", path))
    before = {p.relative_to(root): p.read_bytes() for p in root.rglob("*") if p.is_file()}
    with pytest.raises(ValueError, match="Git metadata"):
        fetch_module.read_manifest(root)
    row = dict(path=path)
    with pytest.raises(ValueError, match="Git metadata"):
        fetch_module.fetch_row(root, row)
    after = {p.relative_to(root): p.read_bytes() for p in root.rglob("*") if p.is_file()}
    assert after == before


@pytest.mark.parametrize("path", ["../escape.dat", "/escape.dat", "data/../escape.dat"])
def test_direct_fetch_rejects_invalid_paths(fetch_module, store_case, path):
    """Relative path containment is required even when bypassing the TSV reader."""
    root, _, _, _ = store_case
    with pytest.raises(ValueError, match="manifest path"):
        fetch_module.destination(root, {"path": path})


@pytest.mark.skipif(os.name != "posix", reason="POSIX umask and permission semantics")
@pytest.mark.parametrize("mask", [
    stat.S_IRWXG | stat.S_IRWXO,
    stat.S_IRUSR | stat.S_IRWXG | stat.S_IRWXO,
])
def test_restrictive_creation_mask(fetch_module, store_case, mask):
    """Python 3.11 stat/os docs define permission flags and umask bit removal.

    Hand calculation: the first mask removes all group/other access; the
    second also removes creator read access. Restoration must ensure creator
    read/write, while preserving the group/other restrictions and no execution.
    Source: https://docs.python.org/3.11/library/stat.html#stat.S_IRUSR
    Source: https://docs.python.org/3.11/library/os.html#os.umask
    """
    root, _, store_id, payload = store_case
    old_mask = os.umask(mask)
    try:
        assert fetch_module.main([store_id], repo_root=root) == 0
    finally:
        os.umask(old_mask)
    target = root / "data/sample.dat"
    assert target.read_bytes() == payload
    assert stat.S_IMODE(target.stat().st_mode) == stat.S_IRUSR | stat.S_IWUSR


@pytest.mark.parametrize("path", [".gitignore", ".github/workflows/job.yml", "data/git.dat"])
def test_ordinary_payload_names_remain_allowed(fetch_module, store_case, path):
    """Only metadata components are reserved; unrelated Git-like names restore."""
    root, _, store_id, payload = store_case
    manifest = root / "data/MANIFEST.tsv"
    manifest.write_text(manifest.read_text().replace("data/sample.dat", path))
    assert fetch_module.main([store_id], repo_root=root) == 0
    assert (root / path).read_bytes() == payload

@pytest.mark.parametrize("path", [
    "GIT~1/config", "git~1./hooks/pre-commit", "nested/Git~1 /HEAD",
] + [
    f"nested/.g{chr(codepoint)}it/config"
    for codepoint in (*range(0x200C, 0x2010), *range(0x202A, 0x202F),
                      *range(0x206A, 0x2070), 0xFEFF)
])
def test_git_metadata_aliases_rejected_before_io(fetch_module, monkeypatch, path):
    """Portable aliases must fail at both entry points before any filesystem IO."""
    def unexpected_io(*args, **kwargs):
        pytest.fail("Metadata alias reached filesystem or blob retrieval")

    monkeypatch.setattr(fetch_module, "stage_blob", unexpected_io)
    monkeypatch.setattr(Path, "is_symlink", unexpected_io)
    with pytest.raises(ValueError, match="Git metadata"):
        fetch_module.manifest_path(path)
    with pytest.raises(ValueError, match="Git metadata"):
        fetch_module.fetch_row(Path("repo"), {"path": path})


@pytest.mark.parametrize("path", [
    ".gitignore", ".github/workflows/job.yml", "data/git.dat",
    "data/git~10.dat", "data/.git-backup/config", "data/caf\u00e9.dat",
])
def test_nonmetadata_names_remain_unchanged(fetch_module, path):
    """Alias comparison must not rewrite or broadly reject payload names."""
    assert str(fetch_module.manifest_path(path)) == path


def test_transfer_timeout_is_distinct_from_unreachable(fetch_module, store_case, monkeypatch):
    """#2554: outlasting the 120 s transfer budget is not a connection failure."""
    root, _, store_id, _ = store_case
    monkeypatch.delenv("ACE_DATA_ROOT")
    monkeypatch.setenv("ACE_DATA_REMOTE", "store-role:archive")

    def slow(command, **kwargs):
        raise subprocess.TimeoutExpired(command, kwargs["timeout"])

    monkeypatch.setattr(fetch_module.subprocess, "run", slow)
    with pytest.raises(fetch_module.StoreTransferTimeout, match="did not finish within 120 s"):
        fetch_module.fetch_row(root, fetch_module.select_rows(fetch_module.read_manifest(root), store_id)[0])
    # Still a StoreUnavailable, so store_data tests keep skipping rather than failing.
    assert issubclass(fetch_module.StoreTransferTimeout, fetch_module.StoreUnavailable)


def test_scp_runs_in_c_locale(fetch_module, store_case, monkeypatch):
    """#2554: a translated scp message would escape the English network-error list."""
    root, _, store_id, payload = store_case
    monkeypatch.delenv("ACE_DATA_ROOT")
    monkeypatch.setenv("ACE_DATA_REMOTE", "store-role:archive")
    monkeypatch.setenv("LANG", "de_DE.UTF-8")
    monkeypatch.setenv("LC_ALL", "de_DE.UTF-8")
    monkeypatch.setenv("LANGUAGE", "de")
    monkeypatch.setenv("LC_MESSAGES", "de_DE.UTF-8")
    seen = {}

    def transfer(command, **kwargs):
        seen.update(kwargs["env"])
        Path(command[-1]).write_bytes(payload)
        return subprocess.CompletedProcess(command, 0)

    monkeypatch.setattr(fetch_module.subprocess, "run", transfer)
    assert fetch_module.main([store_id], repo_root=root) == 0
    assert seen["LC_ALL"] == "C" and seen["LANG"] == "C"
    assert "LANGUAGE" not in seen and "LC_MESSAGES" not in seen
    assert seen["ACE_DATA_REMOTE"] == "store-role:archive"


def test_verified_existing_file_is_reused(fetch_module, store_case, monkeypatch, capsys):
    """A destination whose size and SHA-256 match is kept without a transfer (#2554)."""
    root, _, store_id, payload = store_case
    target = root / "data/sample.dat"
    target.write_bytes(payload)
    before = target.stat()

    def no_transfer(row, staged):
        raise AssertionError("store must not be contacted for a verified file")

    monkeypatch.setattr(fetch_module, "stage_blob", no_transfer)
    assert fetch_module.main([store_id], repo_root=root) == 0
    after = target.stat()
    assert (after.st_ino, after.st_mtime_ns) == (before.st_ino, before.st_mtime_ns)
    assert "Kept, already present" in capsys.readouterr().out


@pytest.mark.parametrize("existing", [b"stored payloaD\n", b"stored payload\n\n", b""])
def test_mismatched_existing_file_is_replaced(fetch_module, store_case, existing):
    """Same-size different bytes, a longer file and an empty file are all refetched."""
    root, _, store_id, payload = store_case
    target = root / "data/sample.dat"
    target.write_bytes(existing)
    assert fetch_module.main([store_id], repo_root=root) == 0
    assert target.read_bytes() == payload


def test_existing_directory_is_not_reused(fetch_module, store_case):
    root, _, store_id, _ = store_case
    (root / "data/sample.dat").mkdir()
    assert fetch_module.main([store_id], repo_root=root) != 0
    assert (root / "data/sample.dat").is_dir()
