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
    # Dates inside a DataFrame are ISO text, as for a scalar Timestamp.
    assert data["df_dates"] == [{"when": "2026-12-24T06:15:00"}]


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


# --- follow-up to #7270 (after-merge read) ---------------------------------


def _saved(tmp_path, **values):
    fe = _components(tmp_path)
    fe.vars.update(values)
    fe.save_report_data_as_json()
    return json.loads((tmp_path / "field_a.json").read_text(encoding="utf-8"))


def test_datetime64_ns_array_is_iso_text_not_epoch_integers(tmp_path):
    import pandas as pd

    df = pd.DataFrame({"when": pd.to_datetime(["2026-12-24 06:15", None])})
    data = _saved(tmp_path, when=df["when"].values)
    # main wrote [1798092900000000000, None]: 20811 days * 86400 s + 22500 s
    # = 1798092900 s after 1970-01-01T00:00, times 1e9 ns.
    assert data["when"] == ["2026-12-24T06:15:00", None]


def test_datetime64_arrays_agree_with_scalars_for_every_unit(tmp_path):
    import numpy as np

    data = _saved(
        tmp_path,
        day=np.array(["2026-12-24"], dtype="datetime64[D]"),
        day_scalar=np.datetime64("2026-12-24"),
        us=np.array(["2026-12-24T06:15:00.000123"], dtype="datetime64[us]"),
        ns=np.array(["2026-12-24T06:15:00.000000001"], dtype="datetime64[ns]"),
        zero_d=np.array(np.datetime64("2026-12-24T06:15", "ns")),
        grid=np.array([["2026-12-24", "NaT"]], dtype="datetime64[ns]"),
    )
    assert data["day"] == [data["day_scalar"]] == ["2026-12-24T00:00:00"]
    assert data["us"] == ["2026-12-24T06:15:00.000123"]
    assert data["ns"] == ["2026-12-24T06:15:00.000000001"]
    assert data["zero_d"] == "2026-12-24T06:15:00"
    assert data["grid"] == [["2026-12-24T00:00:00", None]]


@pytest.mark.parametrize("bad_kind", ["array", "scalar", "pandas", "column", "python"])
def test_every_timedelta_is_refused_and_old_file_kept(tmp_path, bad_kind):
    import datetime

    import numpy as np
    import pandas as pd

    bad = {
        "array": pd.to_timedelta([1, 2], unit="s").values,
        "scalar": np.timedelta64(5, "s"),
        "pandas": pd.Timedelta(seconds=5),
        "column": pd.DataFrame({"dt": pd.to_timedelta([1], unit="s")}),
        "python": datetime.timedelta(seconds=5),
    }[bad_kind]
    target = tmp_path / "field_a.json"
    target.write_bytes(b'{"old": 1}')
    fe = _components(tmp_path)
    fe.vars["bad"] = bad
    with pytest.raises(TypeError):
        fe.save_report_data_as_json()
    assert target.read_bytes() == b'{"old": 1}'


def test_timedelta_nat_array_is_null(tmp_path):
    import numpy as np

    assert _saved(tmp_path, v=np.array(["NaT"], dtype="timedelta64[ns]"))["v"] == [None]


def test_labelled_series_keeps_its_labels(tmp_path):
    import pandas as pd

    data = _saved(tmp_path, s=pd.Series({"mean": 1.5, "max": 3.0}, name="stats"))
    # main wrote [1.5, 3.0]: the reader could not tell mean from max.
    assert data["s"] == {"name": "stats", "index": ["mean", "max"], "data": [1.5, 3.0]}


def test_date_indexed_frame_keeps_its_dates(tmp_path):
    import pandas as pd

    df = pd.DataFrame({"a": [1, 2]}, index=pd.to_datetime(["2026-12-24", "2026-12-25"]))
    data = _saved(tmp_path, df=df)
    # main wrote [{"a": 1}, {"a": 2}]: the dates were lost.
    assert data["df"] == {
        "index": ["2026-12-24T00:00:00", "2026-12-25T00:00:00"],
        "columns": ["a"],
        "data": [[1], [2]],
    }


def test_frame_index_edge_cases(tmp_path):
    import numpy as np
    import pandas as pd

    filtered = pd.DataFrame({"a": [1, 2, 3]})
    filtered = filtered[filtered["a"] > 1]
    data = _saved(
        tmp_path,
        no_columns=pd.DataFrame(index=[0, 1]),
        filtered=filtered,
        int_index=pd.Series([0.5], index=np.array([7], dtype=np.int64)),
        dup=pd.DataFrame([[1, 2]], columns=["a", "a"]),
        int_columns=pd.DataFrame([[1, 2]]),
        named=pd.DataFrame({"a": [1]}).rename_axis("row"),
        nan_label=pd.Series([1.0], index=[np.nan]),
    )
    # Two rows and no columns: the row count is kept.
    assert data["no_columns"] == {"index": [0, 1], "columns": [], "data": [[], []]}
    assert data["filtered"] == {"index": [1, 2], "columns": ["a"], "data": [[2], [3]]}
    assert data["int_index"] == {"name": None, "index": [7], "data": [0.5]}
    # Duplicate column names: both cells kept, no ValueError.
    assert data["dup"] == {"index": [0], "columns": ["a", "a"], "data": [[1, 2]]}
    assert data["int_columns"] == {"index": [0], "columns": [0, 1], "data": [[1, 2]]}
    assert data["named"] == {"index": [0], "columns": ["a"], "data": [[1]]}
    assert data["nan_label"] == {"name": None, "index": [None], "data": [1.0]}


def test_frame_timestamps_keep_sub_millisecond_time_and_dates_stay_dates(tmp_path):
    import datetime

    import pandas as pd

    data = _saved(
        tmp_path,
        t=pd.DataFrame({"t": [pd.Timestamp("2026-12-24T06:15:00.000123")]}),
        d=pd.DataFrame({"d": [datetime.date(2026, 12, 24)]}),
        tz=pd.DataFrame({"z": pd.to_datetime(["2026-12-24 06:15"]).tz_localize("UTC")}),
    )
    # main wrote "2026-12-24T06:15:00.000" and "2026-12-24T00:00:00.000".
    assert data["t"] == [{"t": "2026-12-24T06:15:00.000123"}]
    assert data["d"] == [{"d": "2026-12-24"}]
    assert data["tz"] == [{"z": "2026-12-24T06:15:00+00:00"}]


def test_frame_cells_follow_scalar_rules(tmp_path):
    import numpy as np
    import pandas as pd

    df = pd.DataFrame({
        "missing": [np.nan, np.nan],  # a fully missing column
        "tiny": [1e-12, 2.5],
        "inf": [np.inf, 1.0],
        "u": np.array([2**64 - 1, 1], dtype=np.uint64),
        "i8": np.array([-2, 3], dtype=np.int8),
        "b": np.array([True, False]),
        "nat": pd.to_datetime([None, "2026-12-24"]),
    })
    data = _saved(tmp_path, df=df)
    # main rounded to 10 decimals (1e-12 -> 0.0) and wrote inf as null.
    assert data["df"] == [
        {"missing": None, "tiny": 1e-12, "inf": float("inf"), "u": 2**64 - 1,
         "i8": -2, "b": True, "nat": None},
        {"missing": None, "tiny": 2.5, "inf": 1.0, "u": 1,
         "i8": 3, "b": False, "nat": "2026-12-24T00:00:00"},
    ]


@pytest.mark.parametrize("bad_kind", [
    "masked", "complex", "complex_array", "complex_cell",
    "complex_nan_imag_cell", "complex_nan_real_cell", "complex_all_nan_column",
    "complex64_nan_cell", "complex_nan_series", "complex_nan_index_label",
])
def test_masked_and_complex_values_are_refused(tmp_path, bad_kind):
    import numpy as np
    import pandas as pd

    nan = float("nan")
    bad = {
        "masked": np.ma.array([1.0, 2.0], mask=[False, True]),
        "complex": np.complex128(1 + 2j),
        "complex_array": np.array([1 + 2j]),
        "complex_cell": pd.DataFrame({"c": [1 + 2j]}),
        # pd.isna is True for a complex value with a NaN part: these were
        # written as null (the value lost) instead of refused.
        "complex_nan_imag_cell": pd.DataFrame({"c": [complex(0.5, nan)]}),
        "complex_nan_real_cell": pd.DataFrame({"c": [complex(nan, 0.5)]}),
        "complex_all_nan_column": pd.DataFrame({"c": np.array([nan, nan], dtype=complex)}),
        "complex64_nan_cell": pd.DataFrame({"c": pd.Series([np.complex64(complex(0.5, nan))], dtype=object)}),
        "complex_nan_series": pd.Series([complex(0.5, nan)]),
        "complex_nan_index_label": pd.Series([1.0], index=[complex(0.5, nan)]),
    }[bad_kind]
    target = tmp_path / "field_a.json"
    target.write_bytes(b'{"old": 1}')
    fe = _components(tmp_path)
    fe.vars["bad"] = bad
    with pytest.raises(TypeError):
        fe.save_report_data_as_json()
    assert target.read_bytes() == b'{"old": 1}'


def test_unmasked_masked_array_writes_its_data(tmp_path):
    import numpy as np

    assert _saved(tmp_path, m=np.ma.array([1.0, 2.0]))["m"] == [1.0, 2.0]


def test_datetime64_finer_than_ns_keeps_its_exact_time(tmp_path):
    import numpy as np

    ps = np.datetime64("1970-01-01T00:00:01.000000000001", "ps")
    fs = np.datetime64("1970-01-01T00:00:01.000000000000001", "fs")
    at = np.datetime64("1970-01-01T00:00:01.000000000000000001", "as")
    data = _saved(tmp_path, ps=ps, fs=fs, at=at, ps_arr=np.array([ps, "NaT"], dtype="datetime64[ps]"))
    # main read the 10**12 + 1 picoseconds as nanoseconds: 1000 s later, at
    # 00:16:40.000000001; fs and as were cut to whole nanoseconds.
    assert data["ps"] == "1970-01-01T00:00:01.000000000001"
    assert data["fs"] == "1970-01-01T00:00:01.000000000000001"
    assert data["at"] == "1970-01-01T00:00:01.000000000000000001"
    assert data["ps_arr"] == ["1970-01-01T00:00:01.000000000001", None]


def test_datetime64_with_unit_multiplier_keeps_its_time(tmp_path):
    import numpy as np

    # A count of 5 in units of 10 s is 50 s; 1 in units of 2 days is 2 days.
    # pd.Timestamp drops the multiplier and read these as 5 s and 1 day.
    data = _saved(
        tmp_path,
        s10=np.datetime64(5, "10s"),
        s10_arr=np.array([5, "NaT"], dtype="M8[10s]"),
        d2=np.datetime64(1, "2D"),
        d2_arr=np.array([1], dtype="M8[2D]"),
        ps3=np.datetime64(7, "3ps"),
    )
    assert data["s10"] == "1970-01-01T00:00:50"
    assert data["s10_arr"] == ["1970-01-01T00:00:50", None]
    assert data["d2"] == "1970-01-03T00:00:00"
    assert data["d2_arr"] == ["1970-01-03T00:00:00"]
    assert data["ps3"] == "1970-01-01T00:00:00.000000000021"


@pytest.mark.parametrize(
    "count, unit",
    [
        # 10 * 2**62 = 2 * 2**64 + 2**63: numpy's int64 cast wraps this to NaT.
        (2**62, "10s"),
        # 10 * (2**62 + 1) = 2 * 2**64 + 2**63 + 10: wraps to -2**63 + 10 s, a wrong date.
        (2**62 + 1, "10s"),
        # 10 * 1844674407370955164 = 2**64 + 24: wraps to 24 s after the epoch.
        (1844674407370955164, "10s"),
        # 3 * 2**62 = 2**63 + 2**62: wraps to -2**62 ps.
        (2**62, "3ps"),
        # -(2**62 + 1) * 2 = -2**63 - 2: below the int64 range.
        (-(2**62 + 1), "2D"),
    ],
)
def test_datetime64_multiplier_overflow_is_refused_and_old_file_kept(tmp_path, count, unit):
    import numpy as np

    target = tmp_path / "field_a.json"
    target.write_bytes(b'{"old": 1}')
    fe = _components(tmp_path)
    fe.vars["bad"] = np.datetime64(count, unit)
    with pytest.raises(TypeError):
        fe.save_report_data_as_json()
    assert target.read_bytes() == b'{"old": 1}'


def test_datetime64_multiplier_overflow_in_array_is_refused():
    import json

    import numpy as np

    from digitalmodel.infrastructure.utils.front_end_components import _json_default

    with pytest.raises(TypeError):
        json.dumps(np.array([2**62 + 1, 1], "M8[10s]"), default=_json_default)


def test_datetime64_multiplier_int64_edge_is_kept():
    import json

    import numpy as np

    from digitalmodel.infrastructure.utils.front_end_components import _json_default

    # 10 * 922337203685477580 = 9223372036854775800 s < 2**63 - 1: in range.
    out = json.dumps(np.datetime64(922337203685477580, "10s"), default=_json_default)
    assert out == '"292277026596-12-04T15:30:00"'
    # One step more, 9223372036854775810 s, is past 2**63 - 1 and is refused.
    with pytest.raises(TypeError):
        json.dumps(np.datetime64(922337203685477581, "10s"), default=_json_default)
