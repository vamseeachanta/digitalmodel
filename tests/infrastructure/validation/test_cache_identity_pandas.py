# ABOUTME: Cache identity regressions for pandas data in the validation pipeline (#2313)
"""str() of a pandas object rounds floats to 6 significant digits and elides
rows past the display limit, so distinct frames shared one cache key and one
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
