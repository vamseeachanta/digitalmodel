# ABOUTME: Cache identity regressions for pandas categorical data in the validation pipeline (#2313)
"""A categorical dtype prints as "category" whatever its category set or order,
so two Series with equal values but different categories, or one ordered and
one unordered, shared one cache key and one data_hash. Hand check:
Series(["a"], dtype=CategoricalDtype(["a"])) and the same values with
categories ["a", "b"] differ (pd.Series.equals and the dtypes both say so),
yet str(dtype) is "category" for both."""

import copy
from decimal import Decimal
from fractions import Fraction

import numpy as np
import pandas as pd
import pytest
from pandas.api.types import CategoricalDtype

from digitalmodel.infrastructure.validation.pipeline import (
    RangeValidator,
    ValidationCache,
    ValidationPipeline,
)

KEY = ValidationCache().generate_key
HASH = RangeValidator("v")._generate_data_hash
PINNED_FRAME_KEY = "e99257ffba39b47cdc730bed7e27a6e114b6a202aab2ab4972ca43d1775f5c09"


def _cat(values, categories, ordered=False, dtype=None):
    cats = pd.Index(categories, dtype=dtype) if dtype is not None else categories
    return pd.Series(values, dtype=CategoricalDtype(cats, ordered=ordered))


DISTINCT = {
    "unused_category": (_cat(["a"], ["a"]), _cat(["a"], ["a", "b"])),
    "category_order": (_cat(["a"], ["a", "b"]), _cat(["a"], ["b", "a"])),
    "ordered_flag": (_cat(["a"], ["a", "b"], ordered=True), _cat(["a"], ["a", "b"])),
    "category_int_width": (_cat([1], [1], dtype=np.int32), _cat([1], [1], dtype=np.int64)),
    "category_precision": (_cat([1.0], [1.0, 2.0]), _cat([1.0], [1.0, 2.0 + 1e-12])),
    "all_missing": (_cat([np.nan], ["a"]), _cat([np.nan], ["b"])),
    "frame_column": (pd.DataFrame({"c": _cat(["a"], ["a"])}),
                     pd.DataFrame({"c": _cat(["a"], ["a", "b"])})),
    "categorical_index": (pd.Series([1.0], index=pd.CategoricalIndex(["a"], categories=["a"])),
                          pd.Series([1.0], index=pd.CategoricalIndex(["a"], categories=["a", "b"]))),
    "bare_categorical": (pd.Categorical(["a"], categories=["a"]),
                         pd.Categorical(["a"], categories=["a", "b"])),
    "bare_categorical_codes": (pd.Categorical(["a"], categories=["a", "b"]),
                               pd.Categorical(["b"], categories=["a", "b"])),
    "bare_categorical_ordered": (pd.Categorical(["a"], categories=["a", "b"], ordered=True),
                                 pd.Categorical(["a"], categories=["a", "b"])),
    "bare_categorical_precision": (pd.Categorical([1.0], categories=[1.0, 2.0]),
                                   pd.Categorical([1.0], categories=[1.0, 2.0 + 1e-12])),
    "categorical_vs_object": (_cat(["a"], ["a"]), pd.Series(["a"], dtype=object)),
}


@pytest.mark.parametrize("fn", [KEY, HASH], ids=["cache_key", "data_hash"])
@pytest.mark.parametrize("pair", DISTINCT.values(), ids=DISTINCT.keys())
def test_distinct_categorical_data_has_distinct_identity(fn, pair):
    assert fn(pair[0]) != fn(pair[1])


@pytest.mark.parametrize("data", [
    _cat(["a", None, "b"], ["a", "b", "c"], ordered=True),
    _cat([np.nan], ["a"]),
    _cat([], []),
    pd.DataFrame({"c": _cat([np.int32(1)], [1], dtype=np.int32), "v": [np.nan]}),
    pd.Series([1.0], index=pd.CategoricalIndex(["a"], categories=["a", "b"], ordered=True)),
    pd.Categorical(["a", None], categories=["a", "b"]),
    {"v": 1.0, "meta": [pd.Categorical(["a"])]},
])
def test_equal_categorical_data_has_equal_identity(data):
    """Guard: the encoding is deterministic for equal copies."""
    assert KEY(data) == KEY(copy.deepcopy(data))
    assert HASH(data) == HASH(copy.deepcopy(data))


def test_non_categorical_identity_is_unchanged():
    """Non-categorical pandas data keeps its earlier digest: the dtype is still str(dtype).

    Digest pinned from the code before this change (main at c020d891b).
    """
    data = pd.DataFrame({"v": [1.0, np.nan]}, index=pd.Index([0, 1], dtype=np.int32))
    assert KEY(data) == PINNED_FRAME_KEY


def test_categorical_data_still_validates():
    data = {"v": 1.0, "meta": pd.DataFrame({"c": _cat(["a"], ["a", "b"])})}
    assert RangeValidator("v", 0, 2).validate(data).passed


@pytest.mark.parametrize("number", [Decimal("1.0"), Fraction(1, 2)])
def test_cached_numeric_category_does_not_pass_text(number):
    validator = RangeValidator("v", 0, 2, cacheable=True)
    pipeline = ValidationPipeline([validator], parallel=False)
    numeric = pd.Categorical([number])
    text = pd.Categorical([str(number)])
    assert not validator.validate(text).passed
    assert pipeline.execute(numeric)[0].passed
    assert not pipeline.execute(text)[0].passed
    assert HASH(numeric) != HASH(text)
