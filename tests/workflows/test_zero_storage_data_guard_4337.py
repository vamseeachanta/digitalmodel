"""Storage preservation regressions using disposable repositories only."""

import importlib.util
import os
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

import pytest
from _pytest.pathlib import fnmatch_ex

REPO_ROOT = Path(__file__).resolve().parents[2]
TEST_FILE = Path(__file__).resolve().parent / "integration" / "test_complete_workflow.py"
PROTECTED = ("data", "mooring_data", "output")


def _isolated_env():
    # Repository bindings can override cwd, including a caller's index file.
    return {key: value for key, value in os.environ.items() if not key.startswith("GIT_")}


def _git(root, *args):
    return subprocess.run(
        ["git", "--no-optional-locks", *args], cwd=root, env=_isolated_env(),
        capture_output=True, check=True,
    ).stdout


def _data_status(root):
    return _git(root, "status", "--porcelain=v1", "-z", "--untracked-files=all", "--", "data/")


def _run_zero_storage_test(cwd, temp_root, test_file, names=("test_zero_storage_verification",)):
    basetemp = Path(tempfile.mkdtemp(prefix="child-pytest-", dir=temp_root)) / "basetemp"
    env = {
        **_isolated_env(),
        "PYTEST_ADDOPTS": "",
        "PYTHONDONTWRITEBYTECODE": "1",
        "PYTHONPATH": os.pathsep.join(
            p for p in (str(REPO_ROOT / "src"), os.environ.get("PYTHONPATH", "")) if p
        ),
    }
    return subprocess.run(
        [sys.executable, "-B", "-m", "pytest", "-q", "-p", "no:cacheprovider",
         "-c", str(REPO_ROOT / "pytest.ini"), "-o", "addopts=",
         f"--rootdir={test_file.parents[3]}", f"--basetemp={basetemp}",
         *(f"{test_file}::TestCompleteWorkflow::{name}" for name in names)],
        cwd=cwd, env=env, capture_output=True, text=True,
        timeout=300,  # tests/workflows/integration/pytest.ini: timeout = 300
    )


def _tree(root):
    # Plugins may create unrelated directories such as .benchmarks.
    paths = [root / name for name in PROTECTED]
    return {
        p.relative_to(root).as_posix(): p.read_bytes() if p.is_file() else None
        for base in paths for p in (base, *sorted(base.rglob("*"))) if p.exists()
    }


def _symlink(link, target):
    try:
        link.symlink_to(target, target_is_directory=True)
    except (OSError, NotImplementedError) as exc:
        pytest.skip(f"Directory symlinks unavailable: {type(exc).__name__}")


@pytest.fixture
def disposable_repo(tmp_path):
    if shutil.which("git") is None:
        pytest.skip("git executable not found on PATH")
    root = tmp_path / "repo"
    root.mkdir()
    _git(root, "init", "--quiet")
    for name in PROTECTED:
        sentinel = root / name / "sub" / "sentinel.txt"
        sentinel.parent.mkdir(parents=True)
        sentinel.write_bytes(name.encode())
        # Index-only tracking needs no commit, identity, hooks or remote.
        blob = _git(root, "hash-object", "-w", str(sentinel)).decode().strip()
        _git(root, "update-index", "--add", "--cacheinfo",
             f"100644,{blob},{sentinel.relative_to(root).as_posix()}")
    test_file = root / "tests" / "workflows" / "integration" / TEST_FILE.name
    test_file.parent.mkdir(parents=True)
    shutil.copyfile(TEST_FILE, test_file)
    return root, test_file


@pytest.mark.parametrize("via_symlink", [False, True], ids=["direct-cwd", "symlinked-cwd"])
def test_working_directory_data_survives_zero_storage_test(tmp_path, disposable_repo, via_symlink):
    root, test_file = disposable_repo
    before = _tree(root)
    status = _data_status(root)
    cwd = root
    if via_symlink:
        cwd = tmp_path / "link"
        _symlink(cwd, root)

    result = _run_zero_storage_test(cwd, tmp_path, test_file)

    assert _tree(root) == before, result.stdout + result.stderr
    assert _data_status(root) == status
    assert result.returncode == 0, result.stdout + result.stderr
    assert "1 passed" in result.stdout, result.stdout + result.stderr


def test_workflow_group_preserves_tracked_data(tmp_path, disposable_repo, monkeypatch):
    root, test_file = disposable_repo
    before, status = _tree(root), _data_status(root)
    caller = tmp_path / "caller-git"
    shutil.copytree(root / ".git", caller)
    caller_before = {p.relative_to(caller): p.read_bytes() for p in caller.rglob("*") if p.is_file()}
    # A bound caller must not redirect fixture Git commands or child tests.
    for key, path in {
        "GIT_DIR": caller, "GIT_COMMON_DIR": caller,
        "GIT_WORK_TREE": tmp_path / "caller-work", "GIT_INDEX_FILE": caller / "index",
    }.items():
        monkeypatch.setenv(key, str(path))
    names = (
        "test_taut_leg_mooring_integration", "test_zero_storage_verification",
        "test_component_database_integration", "test_standards_validation",
        "test_performance_metrics",
    )
    result = _run_zero_storage_test(root, tmp_path, test_file, names)

    assert _tree(root) == before, result.stdout + result.stderr
    assert _data_status(root) == status
    assert {p.relative_to(caller): p.read_bytes() for p in caller.rglob("*") if p.is_file()} == caller_before
    assert not (tmp_path / "caller-work").exists()
    assert result.returncode == 0, result.stdout + result.stderr
    assert "5 passed" in result.stdout, result.stdout + result.stderr


@pytest.mark.parametrize("change", ["overwrite", "addition", "deletion"])
def test_preservation_checks_detect_data_changes(disposable_repo, change):
    root, _ = disposable_repo
    before, status = _tree(root), _data_status(root)
    sentinel = root / "data" / "sub" / "sentinel.txt"
    if change == "overwrite":
        sentinel.write_bytes(b"changed")
    elif change == "addition":
        (sentinel.parent / "new.txt").write_bytes(b"added")
    else:
        # Rename preserves the bytes while exercising a missing tracked path.
        sentinel.rename(root / "removed-sentinel.txt")
    assert _tree(root) != before
    assert _data_status(root) != status


def test_disposable_repo_skips_without_git(request, monkeypatch, tmp_path):
    bare = tmp_path / "no-git-bin"
    bare.mkdir()
    monkeypatch.setenv("PATH", str(bare))
    with pytest.raises(pytest.skip.Exception, match="git executable not found on PATH"):
        request.getfixturevalue("disposable_repo")


def test_preservation_ignores_unrelated_plugin_files(disposable_repo):
    root, _ = disposable_repo
    before, status = _tree(root), _data_status(root)
    (root / ".benchmarks").mkdir()
    assert _tree(root) == before
    assert _data_status(root) == status


def test_child_pytest_uses_explicit_temp_root(tmp_path, monkeypatch):
    cwd = tmp_path / "working" / "root"
    cwd.mkdir(parents=True)
    owned_temp = tmp_path / "owned-temp"
    owned_temp.mkdir()
    monkeypatch.setenv("PYTEST_ADDOPTS", "--basetemp=data")
    for key in ("GIT_DIR", "GIT_WORK_TREE", "GIT_COMMON_DIR", "GIT_INDEX_FILE"):
        monkeypatch.setenv(key, "unrelated")
    recorded = {}

    def record_child(command, **kwargs):
        recorded.update(command=command, **kwargs)
        return subprocess.CompletedProcess(command, 0, "1 passed", "")

    monkeypatch.setattr(subprocess, "run", record_child)
    _run_zero_storage_test(cwd, owned_temp, TEST_FILE)
    target = Path(next(opt.split("=", 1)[1] for opt in recorded["command"]
                       if opt.startswith("--basetemp=")))
    assert target.is_relative_to(owned_temp)
    assert not target.exists()
    assert recorded["env"]["PYTEST_ADDOPTS"] == ""
    assert not any(key.startswith("GIT_") for key in recorded["env"])
    assert recorded["timeout"] == 300


def _workflow():
    spec = importlib.util.spec_from_file_location("_complete_workflow_4337", TEST_FILE)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_fresh_workflow_never_requests_cleanup(tmp_path, monkeypatch):
    module = _workflow()

    def refuse_cleanup(*args, **kwargs):
        raise AssertionError("Fresh fixtures require no cleanup")

    # These tripwires fail before a recursive deletion or unlink can occur.
    monkeypatch.setattr(shutil, "rmtree", refuse_cleanup)
    monkeypatch.setattr(Path, "unlink", refuse_cleanup)
    monkeypatch.setattr(module, "remove_scratch_dir", refuse_cleanup, raising=False)
    module.TestCompleteWorkflow().test_zero_storage_verification(
        module.MooringClient(), tmp_path, monkeypatch,
    )


@pytest.mark.parametrize("outward_link", [False, True], ids=["directory", "outward-link"])
def test_existing_data_is_reported_without_deletion(tmp_path, monkeypatch, outward_link):
    module = _workflow()
    sentinel_root = tmp_path / "external" if outward_link else tmp_path / "work" / "data"
    sentinel_root.mkdir(parents=True)
    sentinel = sentinel_root / "sentinel.txt"
    sentinel.write_bytes(b"preserved")
    work = tmp_path / "work"
    work.mkdir(exist_ok=True)
    if outward_link:
        _symlink(work / "data", sentinel_root)

    def refuse_cleanup(*args, **kwargs):
        raise AssertionError("Existing paths must not be removed")

    monkeypatch.setattr(shutil, "rmtree", refuse_cleanup)
    monkeypatch.setattr(Path, "unlink", refuse_cleanup)
    with pytest.raises(AssertionError, match="Should not create"):
        module.TestCompleteWorkflow().test_zero_storage_verification(
            module.MooringClient(), work, monkeypatch,
        )
    assert sentinel.read_bytes() == b"preserved"
    assert (work / "data").is_dir()


def test_zero_storage_rejects_large_working_directory_file(tmp_path, monkeypatch):
    module = _workflow()

    class FileWritingClient:
        def design_mooring_line(self, **kwargs):
            return {}

        def to_orcaflex_mooring(self, mooring_line):
            Path("unexpected.bin").write_bytes(b"x" * (1024 * 1024))
            return "yaml"

    with pytest.raises(AssertionError, match="must be smaller than 1 MiB"):
        module.TestCompleteWorkflow().test_zero_storage_verification(
            FileWritingClient(), tmp_path, monkeypatch,
        )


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
        "test_existing_data_is_reported_without_deletion[outward-link]",
    ]
    env = {
        **_isolated_env(),
        "PYTEST_ADDOPTS": "",
        "PYTHONDONTWRITEBYTECODE": "1",
        "PYTHONPATH": os.pathsep.join(
            p for p in (str(tmp_path), str(REPO_ROOT / "src"),
                        os.environ.get("PYTHONPATH", "")) if p
        ),
    }
    result = subprocess.run(
        [sys.executable, "-B", "-m", "pytest", "-q", "-p", "no:cacheprovider",
         "-p", "symlinks_unavailable", "-o", "addopts=",
         "-c", str(REPO_ROOT / "pytest.ini"),
         f"--basetemp={tmp_path / 'symlink-basetemp'}",
         *(f"{Path(__file__).resolve()}::{case}" for case in cases)],
        cwd=tmp_path, env=env, capture_output=True, text=True, timeout=60,
    )
    output = result.stdout + result.stderr
    assert result.returncode == 0, output
    assert "2 skipped" in result.stdout, output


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
    # Positive control for the matcher: a path-form entry that is still pruned.
    # (tests/workflows/integration, which prompted this module's move, is
    # recursed again since #4982.)
    benchmark = REPO_ROOT / "tests/marine_ops/artificial_lift/dynacard/benchmark"
    assert any(fnmatch_ex(pattern, benchmark) for pattern in norecursedirs)


def test_recursive_metocean_run_preserves_caller_directories(tmp_path):
    # Collect a disposable copy recursively, with a local stream in place of the provider.
    workflows = tmp_path / "tests/workflows"
    integration = workflows / "integration"
    integration.mkdir(parents=True)
    shutil.copyfile(TEST_FILE.with_name("test_metocean_streaming.py"),
                    integration / "test_metocean_streaming.py")
    config = Path("tests/fixtures/data_procurement/metocean_example_config.yml")
    (tmp_path / config).parent.mkdir(parents=True)
    shutil.copyfile(REPO_ROOT / config, tmp_path / config)
    (workflows / "conftest.py").write_text(
        "import pytest\n"
        "@pytest.fixture(autouse=True)\n"
        "def local_stream(monkeypatch):\n"
        "    from digitalmodel.data_systems.data_procurement.metocean import MetoceanClient\n"
        "    monkeypatch.setattr(MetoceanClient, 'query_metocean', lambda *args: iter([{}]))\n"
    )
    sentinels = [tmp_path / name / "sentinel" for name in ("cache", "data", "metocean_data")]
    for path in sentinels:
        path.parent.mkdir()
        path.write_bytes(b"preserve")
    result = subprocess.run(
        [sys.executable, "-m", "pytest", "-q", "-c", str(REPO_ROOT / "pytest.ini"),
         "-o", "addopts=", "--rootdir", str(tmp_path), "--basetemp", str(tmp_path / "scratch"),
         str(workflows), "-k", "zero_storage_architecture"],
        cwd=tmp_path, capture_output=True, text=True, timeout=120,
        env={**_isolated_env(), "PYTEST_ADDOPTS": "", "PYTHONPATH": str(REPO_ROOT / "src"),
             "RUN_LIVE_METOCEAN": "1", "DIGITALMODEL_NETWORK_TESTS": "1"},
    )
    assert result.returncode == 0 and "1 passed" in result.stdout, result.stdout + result.stderr
    for path in sentinels:
        assert path.is_file() and path.read_bytes() == b"preserve"
