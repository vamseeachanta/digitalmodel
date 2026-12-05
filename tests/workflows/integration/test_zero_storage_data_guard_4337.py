"""Regression tests for digitalmodel #4337.

test_zero_storage_verification removed ``./data``, ``./mooring_data`` and
``./output`` relative to the working directory, so a run from the repository
root deleted the tracked ``data/`` tree (115 files at fb198a30).

Every test here works only inside ``tmp_path``. The guard tests point the
loaded module's ``REPO_DATA`` at a stand-in, so the real repository is never
a deletion target, even if the guard is broken.
"""

import os
import subprocess
import sys
from pathlib import Path

import pytest

REPO_ROOT = Path(__file__).resolve().parents[3]
TEST_FILE = Path(__file__).resolve().parent / "test_complete_workflow.py"
NODE = f"{TEST_FILE}::TestCompleteWorkflow::test_zero_storage_verification"


def _run_zero_storage_test(cwd):
    env = {
        **os.environ,
        "PYTHONPATH": os.pathsep.join(
            p for p in (str(REPO_ROOT / "src"), os.environ.get("PYTHONPATH", "")) if p
        ),
    }
    return subprocess.run(
        [sys.executable, "-m", "pytest", "-q", "-p", "no:cacheprovider",
         "-o", "addopts=", f"--rootdir={REPO_ROOT}", NODE],
        cwd=cwd, env=env, capture_output=True, text=True, timeout=300,
    )


def _tree(path):
    return sorted(p.relative_to(path).as_posix() for p in path.rglob("*"))


def _symlink(link, target):
    try:
        link.symlink_to(target, target_is_directory=True)
    except OSError as exc:  # unprivileged Windows without Developer Mode
        pytest.skip(f"cannot create a symlink here: {exc}")


def _junction(link, target):
    if sys.platform != "win32":
        pytest.skip("junctions are Windows-only")
    import _winapi

    _winapi.CreateJunction(str(target), str(link))


@pytest.mark.parametrize("via_symlink", [False, True], ids=["direct-cwd", "symlinked-cwd"])
def test_working_directory_data_survives_zero_storage_test(tmp_path, via_symlink):
    # A stand-in for the repository root: its own data/, mooring_data/ and
    # output/ must be untouched. The real root is not used for this check,
    # because the defective test would delete its tracked files.
    root = tmp_path / "root"
    for name in ("data", "mooring_data", "output"):
        (root / name / "sub").mkdir(parents=True)
        (root / name / "sub" / "sentinel.txt").write_text(name)
    before = _tree(root)
    cwd = root
    if via_symlink:
        cwd = tmp_path / "link"
        _symlink(cwd, root)

    result = _run_zero_storage_test(cwd)

    assert _tree(root) == before, result.stdout + result.stderr
    assert "1 passed" in result.stdout, result.stdout + result.stderr


@pytest.fixture
def guard(tmp_path, monkeypatch):
    """remove_scratch_dir with REPO_DATA pointed at tmp_path/root/data."""
    import importlib.util

    spec = importlib.util.spec_from_file_location("_complete_workflow_4337", TEST_FILE)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    data = tmp_path / "root" / "data"
    (data / "vessels").mkdir(parents=True)
    (data / "vessels" / "sentinel.txt").write_text("keep")
    monkeypatch.setattr(module, "REPO_DATA", data)
    return module


def _sentinel(tmp_path):
    return tmp_path / "root" / "data" / "vessels" / "sentinel.txt"


@pytest.mark.parametrize("target", ["data", "data/vessels"])
def test_guard_refuses_repository_data(guard, tmp_path, monkeypatch, target):
    monkeypatch.chdir(tmp_path / "root")
    with pytest.raises(RuntimeError, match="Refusing to remove"):
        guard.remove_scratch_dir(Path(target))
    assert _sentinel(tmp_path).read_text() == "keep"


@pytest.mark.parametrize("target", [".", "root-dir", "tmp-dir"])
def test_guard_refuses_ancestor_of_repository_data(guard, tmp_path, monkeypatch, target):
    # root/ is data/'s parent and tmp_path its grandparent: removing either
    # would remove data/ with it.
    monkeypatch.chdir(tmp_path / "root")
    path = {".": Path("."), "root-dir": tmp_path / "root", "tmp-dir": tmp_path}[target]
    with pytest.raises(RuntimeError, match="Refusing to remove"):
        guard.remove_scratch_dir(path)
    assert _sentinel(tmp_path).read_text() == "keep"


def test_guard_refuses_repository_data_from_symlinked_cwd(guard, tmp_path, monkeypatch):
    link = tmp_path / "root-link"
    _symlink(link, tmp_path / "root")
    monkeypatch.chdir(link)
    with pytest.raises(RuntimeError, match="Refusing to remove"):
        guard.remove_scratch_dir(Path("./data"))
    assert _sentinel(tmp_path).read_text() == "keep"


@pytest.mark.parametrize("make_link", [_symlink, _junction], ids=["symlink", "junction"])
@pytest.mark.parametrize("points_at", ["data", "root"])
def test_guard_refuses_link_to_repository_data_or_ancestor(
        guard, tmp_path, monkeypatch, make_link, points_at):
    work = tmp_path / "work"
    work.mkdir()
    make_link(work / "output", tmp_path / "root" / ("data" if points_at == "data" else ""))
    monkeypatch.chdir(work)
    with pytest.raises(RuntimeError, match="Refusing to remove"):
        guard.remove_scratch_dir(Path("./output"))
    assert _sentinel(tmp_path).read_text() == "keep"


@pytest.mark.parametrize("make_link", [_symlink, _junction], ids=["symlink", "junction"])
def test_guard_unlinks_link_to_other_directory_and_keeps_target(
        guard, tmp_path, monkeypatch, make_link):
    elsewhere = tmp_path / "elsewhere"
    (elsewhere / "sub").mkdir(parents=True)
    (elsewhere / "sub" / "f.txt").write_text("target")
    work = tmp_path / "work"
    work.mkdir()
    make_link(work / "output", elsewhere)
    monkeypatch.chdir(work)
    guard.remove_scratch_dir(Path("./output"))
    assert not os.path.lexists(work / "output")
    assert (elsewhere / "sub" / "f.txt").read_text() == "target"


def test_guard_fails_closed_when_repo_data_is_missing(guard, tmp_path, monkeypatch):
    monkeypatch.setattr(guard, "REPO_DATA", tmp_path / "moved" / "data")
    (tmp_path / "output").mkdir()
    monkeypatch.chdir(tmp_path)
    with pytest.raises(RuntimeError, match="is not a directory"):
        guard.remove_scratch_dir(Path("./output"))
    assert (tmp_path / "output").is_dir()


def test_guard_ignores_missing_directory(guard, tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    guard.remove_scratch_dir(Path("./output"))  # nothing to remove, no error
    assert not (tmp_path / "output").exists()


def test_guard_removes_scratch_directory(guard, tmp_path, monkeypatch):
    (tmp_path / "output" / "sub").mkdir(parents=True)
    (tmp_path / "output" / "sub" / "f.txt").write_text("x")
    monkeypatch.chdir(tmp_path)
    guard.remove_scratch_dir(Path("./output"))
    assert not (tmp_path / "output").exists()
    assert _sentinel(tmp_path).read_text() == "keep"
