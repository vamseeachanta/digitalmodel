"""Recursive runs collect the green tests/workflows/integration modules (#4982).

pytest.ini used to prune the whole directory, so 13 passing tests in three
modules never ran in a recursive run. The exclusion is now per module in
tests/conftest.py collect_ignore.
"""

import os
from pathlib import Path
import subprocess
import sys

import pytest

REPO_ROOT = Path(__file__).resolve().parents[2]
INTEGRATION = REPO_ROOT / "tests" / "workflows" / "integration"

GREEN = ("test_all_components.py", "test_complete_workflow.py", "test_metocean_streaming.py")

# Positive control: still excluded, each red for a reason in tests/conftest.py.
RED = (
    "test_cross_module_integration.py",
    "test_full_pipeline_workflow.py",
    "test_integration_performance.py",
    "test_legacy_compatibility.py",
    "test_multi_module_interaction.py",
    "test_template_validation.py",
)


@pytest.fixture(scope="module")
def collected_modules(tmp_path_factory):
    """Module names a root-config collection of the directory keeps."""
    env = {k: v for k, v in os.environ.items() if not k.startswith(("GIT_", "PYTEST_"))}
    env["PYTHONDONTWRITEBYTECODE"] = "1"
    completed = subprocess.run(
        [sys.executable, "-m", "pytest", "-c", str(REPO_ROOT / "pytest.ini"),
         "--rootdir", str(REPO_ROOT), str(INTEGRATION), "--collect-only", "-qq",
         "-o", "addopts=", "-p", "no:cacheprovider", "-p", "no:randomly",
         "--basetemp", str(tmp_path_factory.mktemp("collect"))],
        cwd=REPO_ROOT, env=env, capture_output=True, text=True, timeout=300,
    )
    assert completed.returncode == 0, completed.stdout + completed.stderr
    return {
        Path(line.split(":", 1)[0]).name
        for line in completed.stdout.splitlines()
        if line.startswith("tests/workflows/integration/")
    }


def test_every_module_is_classified():
    assert sorted(GREEN + RED) == sorted(p.name for p in INTEGRATION.glob("test_*.py"))


def _directory_pruned(pytestconfig):
    # The hook applies norecursedirs to a directory without needing conftests.
    # A directory named on the command line skips norecursedirs, so the
    # subprocess collection alone would not show it.
    return pytestconfig.hook.pytest_ignore_collect(
        collection_path=INTEGRATION, config=pytestconfig
    ) is True


def test_directory_is_recursed(pytestconfig):
    assert not _directory_pruned(pytestconfig)


@pytest.mark.parametrize("name", GREEN)
def test_green_module_is_collected(pytestconfig, collected_modules, name):
    assert not _directory_pruned(pytestconfig)
    assert name in collected_modules


@pytest.mark.parametrize("name", RED)
def test_red_module_stays_excluded(collected_modules, name):
    assert name not in collected_modules
