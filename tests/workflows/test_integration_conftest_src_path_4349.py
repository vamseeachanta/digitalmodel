"""The integration conftest puts the repository's src first on sys.path (#4349).

It used Path(__file__).parent.parent.parent / "src", which from
tests/workflows/integration/conftest.py resolves to tests/src, a path that does not exist.
When a file there is named without -c, the nested pytest.ini becomes rootdir and
tests/conftest.py is not loaded, so this insert is the only route to the package.
"""

import importlib.util
import sys
from importlib.machinery import PathFinder
from pathlib import Path

import pytest

REPO_ROOT = Path(__file__).resolve().parents[2]
CONFTEST = REPO_ROOT / "tests" / "workflows" / "integration" / "conftest.py"


@pytest.mark.parametrize("existing_copies", [0, 2], ids=["missing", "duplicated"])
def test_integration_conftest_inserts_the_repository_src(monkeypatch, existing_copies):
    src = REPO_ROOT / "src"
    other_paths = [entry for entry in sys.path if Path(entry).resolve() != src]
    monkeypatch.setattr(sys, "path", other_paths + [str(src)] * existing_copies)
    spec = importlib.util.spec_from_file_location("integration_conftest_src_4349", CONFTEST)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)

    assert sys.path == [str(src), *other_paths]
    package = PathFinder.find_spec("digitalmodel", sys.path)
    assert package is not None
    assert Path(package.origin) == src / "digitalmodel" / "__init__.py"
