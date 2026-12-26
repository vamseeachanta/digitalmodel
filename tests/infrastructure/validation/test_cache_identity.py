# ABOUTME: Cache identity and alias regressions for NumPy data in the validation pipeline (#2313)
"""str() of an ndarray rounds to 8 digits and elides arrays over 1000 items, so
distinct arrays shared one cache key and one data_hash. Hand check: 1.0 and
1.0 + 1e-12 both print as "[1.]", yet only the second exceeds max_value = 1.0."""

import hashlib
import json

import numpy as np
import pytest

from digitalmodel.infrastructure.validation.pipeline import (
    RangeValidator,
    ValidationCache,
    ValidationPipeline,
)

KEY = ValidationCache().generate_key
HASH = RangeValidator("v")._generate_data_hash

DISTINCT = {
    "precision": (np.array([1.0]), np.array([1.0 + 1e-12])),
    "elided_middle": (np.zeros(2000), np.where(np.arange(2000) == 1000, 1.0, 0.0)),
    "dtype": (np.array([1], np.int32), np.array([1], np.int64)),
    "empty_shape": (np.zeros(0), np.zeros((0, 3))),
    "numpy_int_vs_text": ({"v": np.int32(5)}, {"v": "5"}),
    "nested_precision": ({"v": [np.array([1.0])]}, {"v": [np.array([1.0 + 1e-12])]}),
}


@pytest.mark.parametrize("fn", [KEY, HASH], ids=["cache_key", "data_hash"])
@pytest.mark.parametrize("pair", DISTINCT.values(), ids=DISTINCT.keys())
def test_distinct_numpy_data_has_distinct_identity(fn, pair):
    assert fn(pair[0]) != fn(pair[1])


@pytest.mark.parametrize("data", [
    np.array([np.nan, 1.0]),
    np.array([1, 2], dtype=np.int32),
    np.array(["a", None], dtype=object),
    {"t": np.arange(3), "v": np.array([np.inf, -np.inf, np.nan])},
    np.ma.array([1.0, 2.0], mask=[False, True]),
])
def test_equal_numpy_data_has_equal_identity(data):
    """Guard: the new encoding is deterministic (passes before and after the fix)."""
    import copy
    assert KEY(data) == KEY(copy.deepcopy(data))
    assert HASH(data) == HASH(copy.deepcopy(data))


def test_masked_entries_are_part_of_identity():
    """Guard: a mask hides values from the validators, so it belongs in the key."""
    plain = np.array([1.0, 2.0])
    masked = np.ma.array([1.0, 2.0], mask=[False, True])
    assert KEY(plain) != KEY(masked) and HASH(plain) != HASH(masked)


def test_plain_json_identity_is_unchanged():
    """Guard: data without NumPy values keeps its earlier key and data_hash."""
    data = {"value": 123, "name": "test", "x": [1.5, None, True]}
    expected = hashlib.sha256(json.dumps(data, sort_keys=True).encode()).hexdigest()
    assert KEY(data) == expected
    assert HASH(data) == expected


def test_cached_pass_is_not_reused_for_an_out_of_range_array():
    pipe = ValidationPipeline([RangeValidator("v", min_value=0.0, max_value=1.0, cacheable=True)],
                              parallel=False)
    assert pipe.execute(np.array([1.0]))[0].passed
    assert not pipe.execute(np.array([1.0 + 1e-12]))[0].passed


def test_same_class_validators_do_not_share_cache_entries():
    a = RangeValidator("a", min_value=0.0, max_value=1.0, cacheable=True)
    b = RangeValidator("b", min_value=0.0, max_value=1.0, cacheable=True)
    results = ValidationPipeline([a, b], parallel=False).execute({"a": 0.5, "b": 2.0})
    assert [r.summary["field"] for r in results] == ["a", "b"]
    assert [r.passed for r in results] == [True, False]


def test_mutating_a_returned_result_does_not_alter_the_cache():
    pipe = ValidationPipeline([RangeValidator("v", min_value=0.0, max_value=1.0, cacheable=True)],
                              parallel=False)
    first = pipe.execute(np.array([2.0]))[0]
    first.passed = True
    first.issues.clear()
    first.summary["max"] = 99.0
    again = pipe.execute(np.array([2.0]))[0]
    assert again.passed is False
    assert len(again.issues) == 1
    assert again.summary["max"] == 1.0


def test_changed_validator_limits_are_not_served_from_the_cache():
    v = RangeValidator("v", min_value=0.0, max_value=1.0, cacheable=True)
    pipe = ValidationPipeline([v], parallel=False)
    assert not pipe.execute({"v": 2.0})[0].passed
    v.max_value = 3.0
    assert pipe.execute({"v": 2.0})[0].passed
