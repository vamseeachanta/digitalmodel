# ABOUTME: Cache identity regressions for pandas data in the validation pipeline (#2313)
"""str() of a pandas object rounds floats to 6 places after the decimal point
(pandas' display.precision) and elides rows past the display limit, so distinct frames shared one cache key and one
data_hash. Hand check: 1.0 and 1.0 + 1e-12 both print as "1.0", yet only the
second exceeds max_value = 1.0."""

import copy

import numpy as np
import pandas as pd
import pytest

from digitalmodel.infrastructure.validation.pipeline import (
    RangeValidator,
    ValidationCache,
    ValidationPipeline,
)

KEY = ValidationCache().generate_key


def _multiindex_series_dict():
    """Series.to_dict() on a MultiIndex Series gives tuple keys."""
    idx = pd.MultiIndex.from_tuples([(0, "x"), (1, "y")])
    return pd.Series([1.0, 2.0], index=idx).to_dict()


# Object cells holding dicts that json cannot encode as they are: tuple keys,
# NumPy integer keys and mixed int/str keys (sort_keys cannot order them).
DICT_CELLS = {
    "tuple_keys": _multiindex_series_dict(),
    "numpy_int_keys": {np.int64(1): 2.0},
    "mixed_keys": {1: "a", "b": 2},
    "nested_tuple_keys": {"outer": {(0, "x"): [{np.int32(2): np.nan}]}},
}
HASH = RangeValidator("v")._generate_data_hash

DISTINCT = {
    "series_precision": (pd.Series([1.0]), pd.Series([1.0 + 1e-12])),
    "frame_precision": (pd.DataFrame({"v": [1.0]}), pd.DataFrame({"v": [1.0 + 1e-12]})),
    "elided_rows": (pd.Series(np.zeros(200)), pd.Series(np.where(np.arange(200) == 100, 1.0, 0.0))),
    "series_dtype": (pd.Series([1], dtype=np.int32), pd.Series([1], dtype=np.int64)),
    "nullable_dtype": (pd.Series([1], dtype="Int64"), pd.Series([1], dtype=np.int64)),
    "index_values": (pd.Series([1.0], index=[0.0]), pd.Series([1.0], index=[1e-12])),
    "column_name": (pd.DataFrame({"a": [1.0]}), pd.DataFrame({"b": [1.0]})),
    "series_name": (pd.Series([1.0], name="a"), pd.Series([1.0], name="b")),
    "missing_column": (pd.DataFrame({"a": [1.0], "b": [2.0]}), pd.DataFrame({"a": [1.0]})),
    "nan_vs_value": (pd.Series([np.nan]), pd.Series([0.0])),
    "frame_vs_text": ({"v": pd.Series([5])}, {"v": str(pd.Series([5]))}),
    "dict_cell_key_type": (pd.Series([{1: "a"}]), pd.Series([{"1": "a"}])),
    "dict_cell_numpy_key": (pd.Series([{np.int64(1): 2.0}]), pd.Series([{1: 2.0}])),
    "dict_cell_value": (pd.Series([{(0, "x"): 1.0}]), pd.Series([{(0, "x"): 1.0 + 1e-12}])),
    "dict_cell_nested": (pd.Series([{"a": {(0,): 1.0}}]), pd.Series([{"a": {(1,): 1.0}}])),
    "frame_index": (pd.DataFrame({"v": [1.0]}, index=[0]), pd.DataFrame({"v": [1.0]}, index=[1])),
    "frame_column_dtype": (pd.DataFrame({"v": [1]}, dtype="Int64"), pd.DataFrame({"v": [1]}, dtype=np.int64)),
    "all_nan_column": (pd.DataFrame({"a": [1.0], "b": [np.nan]}), pd.DataFrame({"a": [1.0]})),
    "nan_vs_none_column": (pd.DataFrame({"b": [np.nan]}), pd.DataFrame({"b": [None]})),
    "dict_cell_numpy_int_width": (pd.Series([{np.int32(1): 2.0}]), pd.Series([{np.int64(1): 2.0}])),
    "dict_cell_nan_value": (pd.Series([{(0,): np.nan}]), pd.Series([{(0,): 0.0}])),
    "nested_frame": ({"v": [pd.DataFrame({"x": [1.0]})]}, {"v": [pd.DataFrame({"x": [1.0 + 1e-12]})]}),
}


@pytest.mark.parametrize("fn", [KEY, HASH], ids=["cache_key", "data_hash"])
@pytest.mark.parametrize("pair", DISTINCT.values(), ids=DISTINCT.keys())
def test_distinct_pandas_data_has_distinct_identity(fn, pair):
    assert fn(pair[0]) != fn(pair[1])


@pytest.mark.parametrize("data", [
    pd.Series([np.nan, 1.0]),
    pd.Series([1, 2], dtype=np.int32, name="n"),
    pd.Series([1, None], dtype="Int64"),
    pd.DataFrame({"t": pd.date_range("2026-01-01", periods=3, tz="UTC"), "v": [np.inf, -np.inf, np.nan]}),
    pd.DataFrame({"s": ["a", None]}, index=pd.MultiIndex.from_tuples([(0, "x"), (1, "y")])),
    pd.DataFrame(),
    *[pd.DataFrame({"m": [cell]}) for cell in DICT_CELLS.values()],
    *[pd.Series([cell, None]) for cell in DICT_CELLS.values()],
    np.array([DICT_CELLS["tuple_keys"]], dtype=object),
])
def test_equal_pandas_data_has_equal_identity(data):
    """Guard: the encoding is deterministic for equal copies."""
    assert KEY(data) == KEY(copy.deepcopy(data))
    assert HASH(data) == HASH(copy.deepcopy(data))


def test_cached_pass_is_not_reused_for_an_out_of_range_series():
    pipe = ValidationPipeline([RangeValidator("v", min_value=0.0, max_value=1.0, cacheable=True)],
                              parallel=False)
    assert pipe.execute({"v": pd.Series([1.0])})[0].passed
    assert not pipe.execute({"v": pd.Series([1.0 + 1e-12])})[0].passed


@pytest.mark.parametrize("cell", DICT_CELLS.values(), ids=DICT_CELLS.keys())
def test_dict_cells_with_non_json_keys_validate(cell):
    """Each validate() stamps data_hash, so an unencodable cell must not raise."""
    data = {"v": 1.0, "meta": pd.DataFrame({"m": [cell]})}
    assert RangeValidator("v", 0, 2).validate(data).passed
    pipe = ValidationPipeline([RangeValidator("v", 0, 2, cacheable=True)], parallel=False)
    assert pipe.execute(data)[0].passed
    assert pipe.execute(copy.deepcopy(data))[0].passed


def test_dict_cell_key_order_is_not_part_of_identity():
    a = pd.Series([{1: "a", "b": 2, (0, "x"): 3}])
    b = pd.Series([{(0, "x"): 3, "b": 2, 1: "a"}])
    assert KEY(a) == KEY(b)
    assert HASH(a) == HASH(b)


def test_plain_dict_with_tuple_keys_validates():
    """The same fault on a plain dict (before #6831): it now validates too."""
    data = {"v": 1.0, "meta": {(0, "x"): 1.0, np.int64(1): np.nan, "b": [{1: "a", "c": 2}]}}
    assert RangeValidator("v", 0, 2).validate(data).passed
    assert KEY(data) == KEY(copy.deepcopy(data))
    assert HASH(data) != HASH({"v": 1.0, "meta": {(0, "x"): 1.0, np.int64(1): 0.0, "b": [{1: "a", "c": 2}]}})
