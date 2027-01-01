"""Quantity equality and HydrostaticsResult item ownership (issue #2313 audit).

Synthetic values only. The 20 m x 4 m x 3 m box at 1.5 m draft displaces
20 * 4 * 1.5 = 120 m^3 (hand calculation).
"""
import copy
import pickle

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
    np.arange(6.0).reshape(2, 3) + 1e-12,  # differs after rounding to 8 digits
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


def test_result_with_array_convention_compares_and_copies():
    r = HydrostaticsResult({"V": Quantity(1.0, "m^3", "computed", "h")}, "h",
                           {"axis": np.array([1.0, 0.0, 0.0])})
    assert copy.deepcopy(r) == r
    assert r != HydrostaticsResult({"V": Quantity(1.0, "m^3", "computed", "h")}, "h",
                                   {"axis": np.array([0.0, 1.0, 0.0])})
    assert r != HydrostaticsResult({"V": Quantity(2.0, "m^3", "computed", "h")}, "h",
                                   {"axis": np.array([1.0, 0.0, 0.0])})
