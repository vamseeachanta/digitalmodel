"""tests/workflows/integration/conftest.py puts the repository src first on sys.path (#4349).

Path(__file__).parent.parent.parent / "src" from that conftest is tests/src, which does
not exist. When the nested tests/workflows/integration/pytest.ini is the rootdir,
tests/conftest.py is not loaded, so this insert is the only route to the checkout's src.
"""

import importlib.util
import sys
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
CONFTEST = REPO_ROOT / "tests" / "workflows" / "integration" / "conftest.py"


def test_integration_conftest_inserts_repository_src(monkeypatch):
    monkeypatch.setattr(sys, "path", list(sys.path))
    spec = importlib.util.spec_from_file_location("_integration_conftest_src_path", CONFTEST)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)

    inserted = Path(sys.path[0])
    assert inserted == REPO_ROOT / "src"
    assert (inserted / "digitalmodel" / "__init__.py").is_file()
