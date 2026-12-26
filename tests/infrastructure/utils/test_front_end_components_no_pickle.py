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


def test_json_save_writes_vars(tmp_path):
    fe = _components(tmp_path)
    fe.save_report_data_as_json()
    data = json.loads((tmp_path / "field_a.json").read_text())
    assert data == {"title": "Report", "values": [1, 2.5]}


def test_value_json_cannot_hold_is_refused(tmp_path):
    fe = _components(tmp_path)
    fe.vars["bad"] = object()
    with pytest.raises(TypeError):
        fe.save_report_data_as_json()


# --- follow-up to #6895: values YAML, numpy and pandas put in vars ---------


def test_alias_output_equals_json_output(tmp_path):
    fe = _components(tmp_path)
    fe.save_report_data_as_json()
    from_json = (tmp_path / "field_a.json").read_bytes()
    (tmp_path / "field_a.json").unlink()
    with pytest.warns(DeprecationWarning):
        fe.save_report_data_as_pkl()
    assert (tmp_path / "field_a.json").read_bytes() == from_json


def test_date_and_numpy_scalars_round_trip_through_alias(tmp_path):
    import datetime

    import numpy as np

    fe = _components(tmp_path)
    fe.vars["d"] = datetime.date(2026, 12, 24)  # YAML loads 2026-12-24 so
    fe.vars["t"] = datetime.time(12, 30)
    fe.vars["dt"] = datetime.datetime(2026, 12, 24, 6, 15)
    fe.vars["i"] = np.int64(3)
    fe.vars["i8"] = np.int8(-2)
    fe.vars["f"] = np.float32(1.5)
    fe.vars["b"] = np.bool_(True)
    fe.vars["arr"] = np.array([1, 2, 3], dtype=np.int32)
    with pytest.warns(DeprecationWarning):
        fe.save_report_data_as_pkl()
    data = json.loads((tmp_path / "field_a.json").read_text(encoding="utf-8"))
    assert data["d"] == "2026-12-24"
    assert data["t"] == "12:30:00"
    assert data["dt"] == "2026-12-24T06:15:00"
    assert data["i"] == 3 and type(data["i"]) is int
    assert data["i8"] == -2
    assert data["f"] == 1.5
    assert data["b"] is True
    assert data["arr"] == [1, 2, 3]


def test_pandas_values_are_written(tmp_path):
    import numpy as np
    import pandas as pd

    fe = _components(tmp_path)
    fe.vars["ts"] = pd.Timestamp("2026-12-24 06:15")
    fe.vars["nat"] = pd.NaT
    fe.vars["na"] = pd.NA
    fe.vars["dt64"] = np.datetime64("2026-12-24T06:15:00.000000000")
    fe.vars["dt64_nat"] = np.datetime64("NaT")
    fe.vars["df"] = pd.DataFrame({"a": [1, 2], "b": [0.5, np.nan]})
    fe.vars["empty_df"] = pd.DataFrame({"a": []})
    fe.vars["s"] = pd.Series([1.0, None])
    fe.vars["df_dates"] = pd.DataFrame({"when": pd.to_datetime(["2026-12-24 06:15"])})
    fe.save_report_data_as_json()
    data = json.loads((tmp_path / "field_a.json").read_text(encoding="utf-8"))
    assert data["ts"] == "2026-12-24T06:15:00"
    assert data["nat"] is None
    assert data["na"] is None
    assert data["dt64"] == "2026-12-24T06:15:00"
    assert data["dt64_nat"] is None
    # A column with a missing value: the missing cell becomes null.
    assert data["df"] == [{"a": 1, "b": 0.5}, {"a": 2, "b": None}]
    assert data["empty_df"] == []
    assert data["s"] == [1.0, None]
    # Dates inside a DataFrame are ISO text, not epoch milliseconds.
    assert data["df_dates"] == [{"when": "2026-12-24T06:15:00.000"}]


def test_nan_float_keeps_python_json_token(tmp_path):
    import math

    fe = _components(tmp_path)
    fe.vars["x"] = float("nan")
    fe.save_report_data_as_json()
    data = json.loads((tmp_path / "field_a.json").read_text(encoding="utf-8"))
    assert math.isnan(data["x"])


@pytest.mark.parametrize("bad", [object(), {(1, 2): 3}])
def test_failing_value_leaves_existing_json_untouched(tmp_path, bad):
    target = tmp_path / "field_a.json"
    target.write_bytes(b'{"title": "Old good"}')
    fe = _components(tmp_path)
    fe.vars["bad"] = bad
    with pytest.raises(TypeError):
        fe.save_report_data_as_json()
    with pytest.raises(TypeError), pytest.warns(DeprecationWarning):
        fe.save_report_data_as_pkl()
    assert target.read_bytes() == b'{"title": "Old good"}'
