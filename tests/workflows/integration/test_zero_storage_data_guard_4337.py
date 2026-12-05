"""Regression tests for digitalmodel #4337.

test_zero_storage_verification removed ``./data``, ``./mooring_data`` and
``./output`` relative to the working directory, so a run from the repository
root deleted the tracked ``data/`` tree (115 files at fb198a30).
"""

import os
import subprocess
import sys
import tempfile
from pathlib import Path

import pytest

REPO_ROOT = Path(__file__).resolve().parents[3]
TEST_FILE = Path(__file__).resolve().parent / "test_complete_workflow.py"
NODE = f"{TEST_FILE}::TestCompleteWorkflow::test_zero_storage_verification"


def _run_zero_storage_test(cwd):
    basetemp = Path(tempfile.mkdtemp(prefix="child-pytest-", dir=cwd.parent)) / "basetemp"
    env = {
        **os.environ,
        "PYTEST_ADDOPTS": "",
        "PYTHONDONTWRITEBYTECODE": "1",
        "PYTHONPATH": os.pathsep.join(
            p for p in (str(REPO_ROOT / "src"), os.environ.get("PYTHONPATH", "")) if p
        ),
    }
    return subprocess.run(
        [sys.executable, "-B", "-m", "pytest", "-q", "-p", "no:cacheprovider",
         "-o", "addopts=", f"--rootdir={REPO_ROOT}",
         f"--basetemp={basetemp}", NODE],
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
    assert result.returncode == 0, result.stdout + result.stderr
    assert "1 passed" in result.stdout, result.stdout + result.stderr


def _guard(tmp_path, monkeypatch):
    import importlib.util

    spec = importlib.util.spec_from_file_location("_complete_workflow_4337", TEST_FILE)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    repo_data = tmp_path / "repo" / "data"
    (repo_data / "vessels").mkdir(parents=True)
    monkeypatch.setattr(module, "REPO_DATA", repo_data)

    def refuse_deletion(*args, **kwargs):
        raise AssertionError("Unexpected deletion in a guard test")

    monkeypatch.setattr(module.shutil, "rmtree", refuse_deletion)
    monkeypatch.setattr(Path, "unlink", refuse_deletion)
    return module.remove_scratch_dir


@pytest.mark.parametrize("target", ["data", "data/vessels"])
def test_guard_refuses_repository_data(tmp_path, monkeypatch, target):
    remove = _guard(tmp_path, monkeypatch)
    monkeypatch.chdir(tmp_path / "repo")
    with pytest.raises(RuntimeError, match="Refusing to remove"):
        remove(Path(target))
    assert (tmp_path / "repo" / target).is_dir()


def test_guard_refuses_repository_data_from_symlinked_cwd(tmp_path, monkeypatch):
    remove = _guard(tmp_path, monkeypatch)
    link = tmp_path / "repo-link"
    link.symlink_to(tmp_path / "repo", target_is_directory=True)
    monkeypatch.chdir(link)
    with pytest.raises(RuntimeError, match="Refusing to remove"):
        remove(Path("./data"))
    assert (tmp_path / "repo" / "data").is_dir()


def test_guard_refuses_link_into_repository_data(tmp_path, monkeypatch):
    remove = _guard(tmp_path, monkeypatch)
    (tmp_path / "data").symlink_to(tmp_path / "repo" / "data", target_is_directory=True)
    monkeypatch.chdir(tmp_path)
    with pytest.raises(RuntimeError, match="Refusing to remove"):
        remove(Path("./data"))
    assert (tmp_path / "repo" / "data").is_dir()


def test_guard_ignores_missing_directory(tmp_path, monkeypatch):
    remove = _guard(tmp_path, monkeypatch)
    monkeypatch.chdir(tmp_path)
    remove(Path("./data"))  # nothing to remove, no error
    assert not (tmp_path / "data").exists()


def test_guard_targets_scratch_directory(tmp_path, monkeypatch):
    remove = _guard(tmp_path, monkeypatch)
    (tmp_path / "output" / "sub").mkdir(parents=True)
    (tmp_path / "output" / "sub" / "f.txt").write_text("x")
    monkeypatch.chdir(tmp_path)
    targets = []

    class DeletionIntercepted(Exception):
        pass

    def record_deletion(path):
        targets.append(path)
        raise DeletionIntercepted

    monkeypatch.setattr(remove.__globals__["shutil"], "rmtree", record_deletion)
    with pytest.raises(DeletionIntercepted):
        remove(Path("./output"))
    assert targets == [tmp_path / "output"]
    assert (tmp_path / "output" / "sub" / "f.txt").read_text() == "x"


def test_child_pytest_uses_owned_basetemp(tmp_path, monkeypatch):
    """Record the effective deletion target without starting child pytest."""
    import shlex

    root = tmp_path / "root"
    root.mkdir()
    monkeypatch.setenv("PYTEST_ADDOPTS", "--basetemp=data")
    recorded = {}

    class ChildIntercepted(Exception):
        pass

    def record_child(command, **kwargs):
        options = shlex.split(kwargs["env"].get("PYTEST_ADDOPTS", "")) + command
        for index, option in enumerate(options):
            if option.startswith("--basetemp="):
                recorded["target"] = (Path(kwargs["cwd"]) / option.split("=", 1)[1]).resolve()
            elif option == "--basetemp":
                recorded["target"] = (Path(kwargs["cwd"]) / options[index + 1]).resolve()
        recorded["env"] = kwargs["env"]
        raise ChildIntercepted

    monkeypatch.setattr(subprocess, "run", record_child)
    with pytest.raises(ChildIntercepted):
        _run_zero_storage_test(root)

    assert recorded["target"] != root / "data", recorded["target"]
    assert recorded["target"].is_relative_to(tmp_path)
    assert not recorded["target"].exists()
    assert not recorded["env"].get("PYTEST_ADDOPTS")


def test_zero_storage_rejects_large_working_directory_file(tmp_path, monkeypatch):
    """An unexpected large file outside the named directories must be detected."""
    remove = _guard(tmp_path, monkeypatch)
    namespace = remove.__globals__
    targets = []

    def record_cleanup(path):
        targets.append(Path(path).resolve())
        assert not Path(path).exists()

    class FileWritingClient:
        def design_mooring_line(self, **kwargs):
            return {}

        def to_orcaflex_mooring(self, mooring_line):
            Path("unexpected.bin").write_bytes(b"x" * (1024 * 1024))
            return "yaml"

    monkeypatch.setitem(namespace, "remove_scratch_dir", record_cleanup)
    workflow = namespace["TestCompleteWorkflow"]()
    with pytest.raises(AssertionError, match="No data files > 1MB"):
        workflow.test_zero_storage_verification(FileWritingClient(), tmp_path, monkeypatch)
    assert targets == [tmp_path / name for name in ("data", "mooring_data", "output")]
