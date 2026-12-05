"""The integration conftest puts the repository's src first on sys.path (#4349).

It used Path(__file__).parent.parent.parent / "src", which from
tests/workflows/integration/conftest.py resolves to tests/src, a path that does not exist.
When a file there is named without -c, the nested pytest.ini becomes rootdir and
tests/conftest.py is not loaded, so this insert is the only route to the package.
"""

import importlib.util
import sys
from pathlib import Path


REPO_ROOT = Path(__file__).resolve().parents[2]
CONFTEST = REPO_ROOT / "tests" / "workflows" / "integration" / "conftest.py"


def test_integration_conftest_inserts_the_repository_src(monkeypatch):
    monkeypatch.setattr(sys, "path", list(sys.path))
    spec = importlib.util.spec_from_file_location("integration_conftest_src_4349", CONFTEST)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)

    inserted = Path(sys.path[0])
    assert inserted == REPO_ROOT / "src"
    assert inserted.is_dir()
    assert (inserted / "digitalmodel" / "__init__.py").is_file()
