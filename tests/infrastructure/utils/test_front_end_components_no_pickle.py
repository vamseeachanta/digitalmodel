"""FEComponents report data is written as JSON, never pickle (#2453).

Bandit B403 (import pickle) and the pickle.dump call are removed; the old
``save_report_data_as_pkl`` name stays as a deprecated alias that writes the
same JSON file, so no caller breaks.
"""

import ast
import json
import warnings
from pathlib import Path

import pytest

# data.py (imported by FEComponents.__init__) carries unrelated invalid escape
# sequences (#4489); under ``filterwarnings = error`` they block the import.
with warnings.catch_warnings():
    warnings.simplefilter("ignore", SyntaxWarning)
    import digitalmodel.infrastructure.utils.data  # noqa: F401
    from digitalmodel.infrastructure.utils import front_end_components
    from digitalmodel.infrastructure.utils.front_end_components import FEComponents


class _Cfg(dict):
    """Minimal cfg: item access for 'Analysis', attribute for custom_parameters."""

    def __init__(self, folder):
        super().__init__(Analysis={"result_folder": str(folder) + "/"})
        self.custom_parameters = {"field_nickname": "field_a"}


def _components(tmp_path):
    fe = FEComponents(_Cfg(tmp_path))
    fe.vars["title"] = "Report"
    fe.vars["values"] = [1, 2.5]
    return fe


def test_module_does_not_use_pickle():
    tree = ast.parse(Path(front_end_components.__file__).read_text(encoding="utf-8"))
    names = set()
    for node in ast.walk(tree):
        if isinstance(node, ast.Import):
            names.update(alias.name for alias in node.names)
        elif isinstance(node, ast.ImportFrom) and node.module:
            names.add(node.module)
    assert "pickle" not in names


def test_pkl_alias_writes_json_and_no_pickle_file(tmp_path):
    fe = _components(tmp_path)
    with pytest.warns(DeprecationWarning, match="save_report_data_as_json"):
        fe.save_report_data_as_pkl()
    assert not (tmp_path / "field_a.pkl").exists()
    data = json.loads((tmp_path / "field_a.json").read_text())
    assert data == {"title": "Report", "values": [1, 2.5]}


def test_json_save_matches_alias(tmp_path):
    fe = _components(tmp_path)
    fe.save_report_data_as_json()
    data = json.loads((tmp_path / "field_a.json").read_text())
    assert data == {"title": "Report", "values": [1, 2.5]}


def test_value_json_cannot_hold_is_refused(tmp_path):
    fe = _components(tmp_path)
    fe.vars["bad"] = object()
    with pytest.raises(TypeError):
        fe.save_report_data_as_json()
