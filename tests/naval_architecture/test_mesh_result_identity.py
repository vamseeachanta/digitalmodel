"""Quantity equality and HydrostaticsResult item ownership (issue #2313 audit).

Synthetic values only. The 20 m x 4 m x 3 m box at 1.5 m draft displaces
20 * 4 * 1.5 = 120 m^3 (hand calculation).
"""
import copy
import pickle
from datetime import date, datetime, time, timedelta

import numpy as np
import pytest

from digitalmodel.naval_architecture.mesh_hydrostatics import (
    HydrostaticsResult, Quantity, TriMesh, box_mesh, compute_hydrostatics)

ROUNDTRIPS = [copy.copy, copy.deepcopy, lambda obj: pickle.loads(pickle.dumps(obj))]


def _array_quantity(value=None, **kw):
    value = np.arange(6.0).reshape(2, 3) if value is None else value
    return Quantity(value, kw.pop("units", "m"), "computed", kw.pop("input_hash", "h"), **kw)


@pytest.mark.parametrize("roundtrip", ROUNDTRIPS)
def test_array_quantity_equals_its_copy(roundtrip):
    q = _array_quantity()
    assert roundtrip(q) == q
    assert not (roundtrip(q) != q)


@pytest.mark.parametrize("other", [
    np.arange(6.0).reshape(3, 2),          # same bytes, other shape
    np.arange(6, dtype=np.int32).reshape(2, 3),  # same values, other dtype
    np.arange(6.0).reshape(2, 3) + 1e-12,  # different values, same at 8 decimal places
    np.arange(6.0).reshape(2, 3).tolist(),  # a list is not an array
])
def test_array_quantity_differs_by_shape_dtype_and_value(other):
    assert _array_quantity() != _array_quantity(other)


def test_quantity_compares_every_field_and_nested_arrays():
    base = _array_quantity()
    assert base != _array_quantity(units="mm")
    assert base != _array_quantity(input_hash="other")
    assert base != _array_quantity(reason="why")
    assert base != Quantity(base.value, "m", "declared", "h")
    nested = Quantity({"a": [np.zeros(2)]}, "m", "computed", "h")
    assert nested == copy.deepcopy(nested)
    assert nested != Quantity({"a": [np.ones(2)]}, "m", "computed", "h")
    assert Quantity(1.0, "m", "computed", "h") == Quantity(1.0, "m", "computed", "h")
    assert Quantity(1.0, "m", "computed", "h").__eq__("1.0") is NotImplemented
    # NaN is unequal to itself, as for a float
    assert Quantity(np.array([np.nan]), "m", "computed", "h") != Quantity(
        np.array([np.nan]), "m", "computed", "h")


def test_missing_measurement_differs_from_recorded_value():
    missing = _array_quantity({"y": np.ma.array([2.0], mask=[True])})
    recorded = _array_quantity({"y": np.array([2.0])})
    assert missing != recorded
    assert recorded != missing
    assert missing == copy.deepcopy(missing)
    assert missing != _array_quantity({"y": np.ma.array([3.0], mask=[True])})
    assert recorded == _array_quantity({"y": np.ma.array([2.0], mask=[False])})


def test_result_distinguishes_fully_masked_columns():
    values = np.array([[1, 2], [3, 4]], dtype=np.int32)
    left = np.ma.array(values, mask=[[True, False], [True, False]])
    right = np.ma.array(values, mask=[[False, True], [False, True]])
    first = HydrostaticsResult({"y": _array_quantity({"y": left})}, "h")
    second = HydrostaticsResult({"y": _array_quantity({"y": right})}, "h")
    assert first != second
    assert first == copy.deepcopy(first)
    assert first != HydrostaticsResult({"y": _array_quantity({"y": values})}, "h")
    nan_column = values.astype(float)
    nan_column[:, 0] = np.nan
    incomplete = HydrostaticsResult({"y": _array_quantity({"y": nan_column})}, "h")
    assert incomplete != copy.deepcopy(incomplete)


def test_result_conventions_distinguish_missing_entries():
    missing = HydrostaticsResult({}, "h", {"axis": np.ma.array([2.0], mask=True)})
    recorded = HydrostaticsResult({}, "h", {"axis": np.array([2.0])})
    assert missing != recorded


@pytest.mark.parametrize("left, right, equal", [
    (np.ma.array([2.0], mask=True), np.ma.array([3.0], mask=True), False),
    (np.ma.array([2.0], mask=True), np.array([2.0]), False),
    (2.0, np.array([2.0]), False),
    (np.array([2], dtype=np.int32), np.array([2.0]), False),
    (np.array([1.0, 2.0]), np.array([1.0, 2.0]), True),
    (np.array([2.0]), np.array([2.0, 2.0]), False),
    (np.array([2.0]), np.array([[2.0]]), False),
], ids=["hidden-value", "mask", "scalar", "dtype", "equal-vectors", "length", "rank"])
def test_object_array_conventions_compare_inner_arrays_exactly(left, right, equal):
    # Assign each cell directly so NumPy cannot expand a nested array into an axis.
    a_axis = np.empty(2, dtype=object)
    b_axis = np.empty(2, dtype=object)
    a_axis[0], b_axis[0] = left, right
    a = HydrostaticsResult({}, "h", {"axis": a_axis})
    b = HydrostaticsResult({}, "h", {"axis": b_axis})
    assert (a == b) is equal
    assert (b == a) is equal


def test_object_array_conventions_compare_columns_with_missing_values():
    column = np.ma.array([[1], [2]], dtype=np.int32, mask=True)
    axis = np.array([column, None], dtype=object)
    result = HydrostaticsResult({}, "h", {"axis": axis})
    assert result == copy.deepcopy(result)
    axis[0] = np.full(column.shape, np.nan)
    incomplete = HydrostaticsResult({}, "h", {"axis": axis})
    assert incomplete != copy.deepcopy(incomplete)


@pytest.mark.parametrize("left, right, equal", [
    (np.ma.array([2.0], mask=True), np.ma.array([3.0], mask=True), False),
    (np.ma.array([2.0], mask=True), np.array([2.0]), False),
    (np.array([1.0, 2.0]), np.array([1.0, 2.0]), True),
    (np.array([2.0]), np.array([[2.0]]), False),
    (np.array([2.0]), np.array([2], dtype=np.int32), False),
    (np.ma.array([[1], [2]], dtype=np.int32, mask=True),
     np.ma.array([[1], [2]], dtype=np.int32, mask=True), True),
    (np.full((2, 1), np.nan), np.full((2, 1), np.nan), False),
], ids=["hidden-value", "mask", "equal-vectors", "shape", "dtype", "masked-column", "nan-column"])
def test_structured_conventions_compare_arrays_in_object_fields(left, right, equal):
    dtype = [("x", float), ("y", object)]
    a = np.array([(0.0, np.array([1.0])), (1.0, left)], dtype=dtype)
    b = np.array([(0.0, np.array([1.0])), (1.0, right)], dtype=dtype)
    first = HydrostaticsResult({}, "h", {"stations": a})
    second = HydrostaticsResult({}, "h", {"stations": b})
    assert (first == second) is equal
    assert (second == first) is equal


@pytest.mark.parametrize("invalid", [
    True, np.bool_(True), np.timedelta64(2, "s"), np.datetime64("2026-12-31"),
    timedelta(seconds=2), datetime(2026, 12, 31), 2 + 0j, "2bad", np.inf,
])
@pytest.mark.parametrize("as_array", [False, True])
def test_invalid_measurements_do_not_compare_equal(invalid, as_array):
    value = np.array([invalid]) if as_array else invalid
    quantity = _array_quantity({"y": value})
    assert quantity != copy.deepcopy(quantity)


def test_masked_record_is_not_a_real_measurement():
    record = np.ma.array([(2.0, 3)], dtype=[("y", float), ("id", int)], mask=[(True, False)])
    quantity = _array_quantity({"y": record})
    assert quantity != copy.deepcopy(quantity)


def test_matching_metadata_and_integer_measurements_survive_validation():
    fields = [None, date(2026, 12, 31), time(12), np.int32(2)]
    quantity = _array_quantity((fields, np.array([2**53], dtype=np.int64)))
    assert quantity == copy.deepcopy(quantity)
    assert quantity != _array_quantity((fields, np.array([2**53 + 1], dtype=np.int64)))


def _result():
    mesh = TriMesh(*box_mesh(20, 4, 3), units="m", axes=("forward", "port", "up"))
    return compute_hydrostatics(mesh, 1.5)


@pytest.mark.parametrize("roundtrip", ROUNDTRIPS)
def test_result_equals_its_copy(roundtrip):
    result = _result()
    assert result["V"].value == pytest.approx(120.0)
    assert roundtrip(result) == result


@pytest.mark.parametrize("item", [
    np.zeros(3), 120.0, np.float64(120.0), np.int32(120), True, np.bool_(True), None,
    float("nan"), complex(1, 0), "120", [120.0], {"value": 120.0}])
def test_result_refuses_a_quantity_that_is_not_a_quantity(item):
    with pytest.raises(TypeError, match="Quantity"):
        HydrostaticsResult({"V": item}, "h")


def test_raw_array_cannot_alias_result():
    arr = np.zeros(3)
    with pytest.raises(TypeError):
        HydrostaticsResult({"V": arr}, "h")


@pytest.mark.parametrize("quantities", [None, [("V", 1.0)], np.zeros(1)])
def test_result_refuses_quantities_that_are_not_a_mapping(quantities):
    with pytest.raises(TypeError, match="mapping"):
        HydrostaticsResult(quantities, "h")


@pytest.mark.parametrize("key", [1, np.int32(1), None, True, ("V",)])
def test_result_refuses_non_text_keys(key):
    with pytest.raises(TypeError, match="key"):
        HydrostaticsResult({key: Quantity(1.0, "m", "computed", "h")}, "h")


@pytest.mark.parametrize("input_hash", [None, 1, np.int32(1), True, b"h", float("nan")])
def test_result_refuses_non_text_input_hash(input_hash):
    with pytest.raises(TypeError, match="input_hash"):
        HydrostaticsResult({}, input_hash)


@pytest.mark.parametrize("conventions", [None, [("frame", "x")], "frame"])
def test_result_refuses_conventions_that_are_not_a_mapping(conventions):
    with pytest.raises(TypeError, match="conventions"):
        HydrostaticsResult({}, "h", conventions)


@pytest.mark.parametrize("axis", [np.array([2.0]), np.ma.array([2.0], mask=True)])
def test_result_refuses_another_result_as_the_conventions_mapping(axis):
    quantities = {"y": _array_quantity()}
    reference = HydrostaticsResult(quantities, "run-a", {"axis": axis})
    with pytest.raises(TypeError, match="conventions"):
        HydrostaticsResult(quantities, "outer", conventions=reference)


def test_result_with_array_convention_compares_and_copies():
    r = HydrostaticsResult({"V": Quantity(1.0, "m^3", "computed", "h")}, "h",
                           {"axis": np.array([1.0, 0.0, 0.0])})
    assert copy.deepcopy(r) == r
    assert r != HydrostaticsResult({"V": Quantity(1.0, "m^3", "computed", "h")}, "h",
                                   {"axis": np.array([0.0, 1.0, 0.0])})
    assert r != HydrostaticsResult({"V": Quantity(2.0, "m^3", "computed", "h")}, "h",
                                   {"axis": np.array([1.0, 0.0, 0.0])})


def _nested(axis=None, inner_hash="h", inner_key="axis", reference_as_dict=False):
    """A result whose conventions hold another result (review round 3)."""
    q = {"V": Quantity(120.0, "m^3", "computed", "h")}  # 20 * 4 * 1.5 = 120 m^3
    axis = np.array([2.0]) if axis is None else axis
    ref = HydrostaticsResult(q, inner_hash, {inner_key: axis})
    return HydrostaticsResult(q, "h", {"reference": dict(ref) if reference_as_dict else ref})


@pytest.mark.parametrize("other", [
    _nested(np.ma.array([2.0], mask=True)),     # nested measurement mask
    _nested(inner_hash="other"),                # nested input hash
    _nested(np.array([3.0])),                   # nested convention value
    _nested(inner_key="origin"),                # nested convention key
    _nested(reference_as_dict=True),            # a plain mapping is not a result
])
def test_nested_result_compares_its_own_hash_and_conventions(other):
    a = _nested()
    assert a != other and other != a
    assert not (a == other) and not (other == a)


@pytest.mark.parametrize("roundtrip", ROUNDTRIPS)
def test_nested_result_equals_its_copy(roundtrip):
    masked = _nested(np.ma.array([2.0], mask=True))
    assert roundtrip(_nested()) == _nested()
    assert roundtrip(masked) == masked
