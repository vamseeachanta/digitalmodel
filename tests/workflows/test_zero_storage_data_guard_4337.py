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
from _pytest.pathlib import fnmatch_ex

REPO_ROOT = Path(__file__).resolve().parents[2]
TEST_FILE = REPO_ROOT / "tests" / "workflows" / "integration" / "test_complete_workflow.py"
NODE = f"{TEST_FILE}::TestCompleteWorkflow::test_zero_storage_verification"


def _run_zero_storage_test(cwd, tmp_path):
    basetemp = Path(tempfile.mkdtemp(prefix="child-pytest-", dir=tmp_path)) / "basetemp"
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
         "-p", "no:benchmark", "-o", "addopts=", f"--rootdir={REPO_ROOT}",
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
        try:
            cwd.symlink_to(root, target_is_directory=True)
        except OSError:
            pytest.skip("symlinks unavailable")

    result = _run_zero_storage_test(cwd, tmp_path)

    assert _tree(root) == before, result.stdout + result.stderr
    assert result.returncode == 0, result.stdout + result.stderr
    assert "1 passed" in result.stdout, result.stdout + result.stderr


def _guard(tmp_path, monkeypatch):
    import importlib.util

    spec = importlib.util.spec_from_file_location("_complete_workflow_4337", TEST_FILE)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    # Read-only check before patching: the guarded path is this repository's data/,
    # so the stand-in below replaces the real target rather than an unrelated name.
    assert module.REPO_DATA.resolve() == (REPO_ROOT / "data").resolve()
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
    try:
        link.symlink_to(tmp_path / "repo", target_is_directory=True)
    except OSError:
        pytest.skip("symlinks unavailable")
    monkeypatch.chdir(link)
    with pytest.raises(RuntimeError, match="Refusing to remove"):
        remove(Path("./data"))
    assert (tmp_path / "repo" / "data").is_dir()


def test_guard_refuses_link_into_repository_data(tmp_path, monkeypatch):
    remove = _guard(tmp_path, monkeypatch)
    try:
        (tmp_path / "data").symlink_to(tmp_path / "repo" / "data", target_is_directory=True)
    except OSError:
        pytest.skip("symlinks unavailable")
    monkeypatch.chdir(tmp_path)
    with pytest.raises(RuntimeError, match="Refusing to remove"):
        remove(Path("./data"))
    assert (tmp_path / "repo" / "data").is_dir()


def test_symlink_cases_skip_when_symlinks_unavailable(tmp_path):
    plugin = tmp_path / "symlinks_unavailable.py"
    plugin.write_text(
        "from pathlib import Path\n"
        "import pytest\n\n"
        "@pytest.fixture(autouse=True)\n"
        "def unavailable_symlinks(monkeypatch):\n"
        "    def refuse_symlink(*args, **kwargs):\n"
        "        raise OSError('symlink privilege unavailable')\n"
        "    monkeypatch.setattr(Path, 'symlink_to', refuse_symlink)\n"
    )
    cases = [
        "test_working_directory_data_survives_zero_storage_test[symlinked-cwd]",
        "test_guard_refuses_repository_data_from_symlinked_cwd",
        "test_guard_refuses_link_into_repository_data",
    ]
    env = {
        **os.environ,
        "PYTEST_ADDOPTS": "",
        "PYTHONDONTWRITEBYTECODE": "1",
        "PYTHONPATH": os.pathsep.join(
            p for p in (str(tmp_path), str(REPO_ROOT / "src"),
                        os.environ.get("PYTHONPATH", "")) if p
        ),
    }
    result = subprocess.run(
        [sys.executable, "-B", "-m", "pytest", "-q",
         "-p", "no:cacheprovider", "-p", "no:benchmark",
         "-p", "symlinks_unavailable", "-o", "addopts=",
         "-c", str(REPO_ROOT / "pytest.ini"),
         f"--basetemp={tmp_path / 'symlink-basetemp'}",
         *(f"{Path(__file__).resolve()}::{case}" for case in cases)],
        cwd=tmp_path, env=env, capture_output=True, text=True, timeout=60,
    )
    output = result.stdout + result.stderr
    assert result.returncode == 0, output
    assert "3 skipped" in result.stdout, output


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

    root = tmp_path.parent / f"{tmp_path.name}-cwd"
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
        _run_zero_storage_test(root, tmp_path)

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


def test_child_pytest_disables_benchmark_plugin(tmp_path, monkeypatch):
    recorded = {}

    def record_child(command, **kwargs):
        recorded["command"] = command
        return subprocess.CompletedProcess(command, 0)

    monkeypatch.setattr(subprocess, "run", record_child)
    _run_zero_storage_test(tmp_path, tmp_path)

    command = recorded["command"]
    assert any(command[index:index + 2] == ["-p", "no:benchmark"]
               for index in range(len(command) - 1))


def test_guard_module_is_collected_by_standard_configuration(pytestconfig):
    assert pytestconfig.rootpath == REPO_ROOT
    assert pytestconfig.inipath == REPO_ROOT / "pytest.ini"
    norecursedirs = pytestconfig.getini("norecursedirs")
    # Use the same matcher as tests/contracts/test_collection_visibility.py.
    # Check each ancestor that recursive collection must visit, below rootdir.
    ancestors = [
        REPO_ROOT / directory
        for directory in Path(__file__).resolve().relative_to(REPO_ROOT).parents
        if directory != Path(".")
    ]
    offenders = [
        (pattern, directory.relative_to(REPO_ROOT).as_posix())
        for directory in ancestors
        for pattern in norecursedirs
        if fnmatch_ex(pattern, directory)
    ]
    assert not offenders, f"norecursedirs hides the guard module: {offenders}"
    # Positive control: integration is excluded, which prompted this module's move.
    integration = REPO_ROOT / "tests" / "workflows" / "integration"
    assert any(fnmatch_ex(pattern, integration) for pattern in norecursedirs)
