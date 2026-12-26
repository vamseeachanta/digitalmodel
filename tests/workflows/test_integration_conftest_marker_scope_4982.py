"""The integration conftest marks only its own directory's items (#4982).

pytest calls a conftest's ``pytest_collection_modifyitems`` with every item in
the session, not only the items under that conftest's directory. The hook in
tests/workflows/integration/conftest.py added ``integration``, ``slow`` and
``performance`` by name and path alone, so naming that directory in a run also
marked tests elsewhere, and the pull request gate's ``-m "not slow"`` then
dropped them. The directory cannot be collected again until the hook is scoped.
"""

import importlib.util
import sys
from pathlib import Path
from types import SimpleNamespace

import pytest

REPO_ROOT = Path(__file__).resolve().parents[2]
INTEGRATION_DIR = REPO_ROOT / "tests" / "workflows" / "integration"
CONFTEST = INTEGRATION_DIR / "conftest.py"


@pytest.fixture(scope="module")
def hook():
    spec = importlib.util.spec_from_file_location("integration_conftest_scope_4982", CONFTEST)
    module = importlib.util.module_from_spec(spec)
    saved_path = list(sys.path)  # the conftest puts the repository src first
    try:
        spec.loader.exec_module(module)
    finally:
        sys.path[:] = saved_path
    return module.pytest_collection_modifyitems


def _item(path, name):
    markers = []
    item = SimpleNamespace(path=Path(path), fspath=str(path), name=name, markers=markers)
    item.add_marker = lambda mark: markers.append(mark.name)
    return item


@pytest.mark.parametrize(
    "path, name",
    [
        # Real neighbour whose path contains "integration".
        (REPO_ROOT / "tests/workflows/test_installation_replay_integration.py", "test_replay"),
        # Names that matched the slow and performance keywords.
        (REPO_ROOT / "tests/workflows/test_lifting_lug_design.py", "test_stress_check"),
        (REPO_ROOT / "tests/workflows/test_lifting_lug_design.py", "test_benchmark_speed"),
        # A sibling whose name starts with the directory name is still outside it.
        (REPO_ROOT / "tests/workflows/integration_extra/test_x.py", "test_large_performance"),
    ],
    ids=["path-integration", "name-stress", "name-benchmark-speed", "sibling-prefix"],
)
def test_items_outside_the_directory_are_left_unmarked(hook, path, name):
    item = _item(path, name)
    hook(config=None, items=[item])
    assert item.markers == []


def test_items_inside_the_directory_keep_their_markers(hook):
    plain = _item(INTEGRATION_DIR / "test_complete_workflow.py", "test_basic")
    heavy = _item(INTEGRATION_DIR / "test_integration_performance.py", "test_large_benchmark")
    outside = _item(REPO_ROOT / "tests/workflows/test_lifting_lug_design.py", "test_stress")
    hook(config=None, items=[outside, plain, heavy])
    assert plain.markers == ["integration"]
    assert heavy.markers == ["integration", "slow", "performance"]
    assert outside.markers == []
