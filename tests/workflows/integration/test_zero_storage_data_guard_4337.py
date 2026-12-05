"""Regression tests for digitalmodel #4337.

test_zero_storage_verification removed ``./data``, ``./mooring_data`` and
``./output`` relative to the working directory, so a run from the repository
root deleted the tracked ``data/`` tree (115 files at fb198a30).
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
        cwd.symlink_to(root, target_is_directory=True)

    result = _run_zero_storage_test(cwd)

    assert _tree(root) == before, result.stdout + result.stderr
    assert "1 passed" in result.stdout, result.stdout + result.stderr


def test_repository_data_survives_zero_storage_test_from_repo_root():
    tracked = subprocess.run(
        ["git", "ls-files", "-z", "--", "data"], cwd=REPO_ROOT,
        capture_output=True, text=True, check=False,
    )
    if tracked.returncode != 0 or not tracked.stdout:
        pytest.skip("git metadata or tracked data/ files are not available")
    files = [REPO_ROOT / f for f in tracked.stdout.split("\0") if f]
    assert all(f.exists() for f in files)

    result = _run_zero_storage_test(REPO_ROOT)

    missing = [str(f.relative_to(REPO_ROOT)) for f in files if not f.exists()]
    assert missing == [], f"{len(missing)} tracked data/ files removed: {missing[:5]}"
    assert "1 passed" in result.stdout, result.stdout + result.stderr


def _guard():
    import importlib.util

    spec = importlib.util.spec_from_file_location("_complete_workflow_4337", TEST_FILE)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module.remove_scratch_dir


@pytest.mark.parametrize("target", ["data", "data/vessels"])
def test_guard_refuses_repository_data(monkeypatch, target):
    remove = _guard()
    monkeypatch.chdir(REPO_ROOT)
    with pytest.raises(RuntimeError, match="Refusing to remove"):
        remove(Path(target))
    assert (REPO_ROOT / target).is_dir()


def test_guard_refuses_repository_data_from_symlinked_cwd(tmp_path, monkeypatch):
    remove = _guard()
    link = tmp_path / "repo-link"
    link.symlink_to(REPO_ROOT, target_is_directory=True)
    monkeypatch.chdir(link)
    with pytest.raises(RuntimeError, match="Refusing to remove"):
        remove(Path("./data"))
    assert (REPO_ROOT / "data").is_dir()


def test_guard_refuses_link_into_repository_data(tmp_path, monkeypatch):
    remove = _guard()
    (tmp_path / "data").symlink_to(REPO_ROOT / "data", target_is_directory=True)
    monkeypatch.chdir(tmp_path)
    with pytest.raises(RuntimeError, match="Refusing to remove"):
        remove(Path("./data"))
    assert (REPO_ROOT / "data").is_dir()


def test_guard_ignores_missing_directory(tmp_path, monkeypatch):
    remove = _guard()
    monkeypatch.chdir(tmp_path)
    remove(Path("./data"))  # nothing to remove, no error
    assert not (tmp_path / "data").exists()


def test_guard_removes_scratch_directory(tmp_path, monkeypatch):
    remove = _guard()
    (tmp_path / "output" / "sub").mkdir(parents=True)
    (tmp_path / "output" / "sub" / "f.txt").write_text("x")
    monkeypatch.chdir(tmp_path)
    remove(Path("./output"))
    assert not (tmp_path / "output").exists()
