"""Mesh results for the mesh hydrostatics adapter."""
from __future__ import annotations

import math
from collections.abc import Mapping
from copy import deepcopy
from dataclasses import dataclass, field
from datetime import date, time
from typing import Iterator, Optional

import numpy as np

from digitalmodel.common.validate import finite, finite_values

from .mesh_geometry import MeshContractError, SCHEMA_VERSION, _read_only


def _same(a, b, *, measurement: bool = False) -> bool:
    """Compare stored fields exactly, including nested containers and results.

    Recorded measurements must be finite real scalars or arrays. Metadata
    can include None, text, dates, times and structured arrays with object fields.
    """
    if isinstance(a, np.ndarray) or isinstance(b, np.ndarray):
        if not isinstance(a, np.ndarray) or not isinstance(b, np.ndarray):
            return False
        if a.dtype != b.dtype or a.shape != b.shape:
            return False
        if np.ma.isMaskedArray(a) or np.ma.isMaskedArray(b):
            if not np.array_equal(np.ma.getmaskarray(a), np.ma.getmaskarray(b)):
                return False
        if measurement:
            try:
                for name, values in (("a", a), ("b", b)):
                    if np.ma.isMaskedArray(values):
                        values = values.compressed()
                    finite_values(name, values)
            except (TypeError, ValueError):
                return False
        # Keep the original precision and include data under matching masks.
        left, right = np.ma.getdata(a), np.ma.getdata(b)
        if not a.dtype.hasobject:
            return bool(np.array_equal(left, right))
        # Whole-record equality can hide differences in arrays stored in object fields.
        if a.dtype.names:
            return all(_same(left[name], right[name], measurement=measurement)
                       for name in a.dtype.names)
        return all(_same(x, y, measurement=measurement) for x, y in zip(left.flat, right.flat))
    if isinstance(a, (list, tuple)) or isinstance(b, (list, tuple)):
        return (type(a) is type(b) and len(a) == len(b)
                and all(_same(x, y, measurement=measurement) for x, y in zip(a, b)))
    if isinstance(a, HydrostaticsResult) or isinstance(b, HydrostaticsResult):
        # Its mapping view lists quantities only; use its own full comparison.
        return a.__class__ is b.__class__ and a == b
    if isinstance(a, Mapping) or isinstance(b, Mapping):
        return (isinstance(a, Mapping) and isinstance(b, Mapping) and a.keys() == b.keys()
                and all(_same(a[k], b[k], measurement=measurement) for k in a))
    if a is None or b is None:
        return a is b
    if measurement and not (type(a) is type(b) and type(a) in (date, time)):
        try:
            finite("a", a)
            finite("b", b)
        except (TypeError, ValueError):
            return False
    return bool(a == b)


@dataclass(frozen=True, slots=True)
class Quantity:
    value: object
    units: str
    provenance: str  # "computed" | "declared" | "not_computed"
    input_hash: str
    reason: Optional[str] = None

    def __post_init__(self) -> None:
        value = object.__getattribute__(self, "value")
        snapshot = _read_only(value) if isinstance(value, np.ndarray) else deepcopy(value)
        object.__setattr__(self, "value", snapshot)

    def __getattribute__(self, name):
        value = object.__getattribute__(self, name)
        if name == "value":
            return value.view() if isinstance(value, np.ndarray) else deepcopy(value)
        return value

    def __eq__(self, other):
        """Compare Quantity measurements and metadata with another Quantity."""
        if other.__class__ is not self.__class__:
            return NotImplemented
        get = object.__getattribute__
        return all(_same(get(self, n), get(other, n), measurement=n == "value")
                   for n in ("value", "units", "provenance", "input_hash", "reason"))

    def __reduce__(self):
        return type(self), (self.value, self.units, self.provenance, self.input_hash, self.reason)

    def to_dict(self) -> dict:
        v = self.value
        if isinstance(v, np.ndarray):
            v = v.tolist()
        return {"value": v, "units": self.units, "provenance": self.provenance,
                "input_hash": self.input_hash, "reason": self.reason}



@dataclass(frozen=True, slots=True)
class HydrostaticsResult(Mapping):
    """Map text keys to Quantity objects with a text input hash.

    The conventions mapping may contain results as values. A result cannot
    serve as the mapping itself because dict(result) drops its provenance.
    """

    quantities: dict
    input_hash: str
    conventions: dict = field(default_factory=dict)

    def __post_init__(self) -> None:
        quantities = object.__getattribute__(self, "quantities")
        if not isinstance(quantities, Mapping):
            raise TypeError(f"quantities must be a mapping, got {type(quantities).__name__}")
        for key, item in quantities.items():
            if not isinstance(key, str):
                raise TypeError(f"quantity key must be text, got {key!r}")
            if not isinstance(item, Quantity):
                raise TypeError(f"quantity {key!r} must be a Quantity, got {type(item).__name__}")
        if not isinstance(self.input_hash, str):
            raise TypeError(f"input_hash must be text, got {type(self.input_hash).__name__}")
        conventions = object.__getattribute__(self, "conventions")
        if isinstance(conventions, HydrostaticsResult):
            raise TypeError("conventions cannot be a HydrostaticsResult directly")
        if not isinstance(conventions, Mapping):
            raise TypeError(f"conventions must be a mapping, got {type(conventions).__name__}")
        object.__setattr__(self, "quantities", dict(quantities))
        object.__setattr__(self, "conventions", deepcopy(dict(conventions)))

    def __eq__(self, other):
        if other.__class__ is not self.__class__:
            return NotImplemented
        get = object.__getattribute__
        return all(_same(get(self, n), get(other, n))
                   for n in ("quantities", "input_hash", "conventions"))

    def __getattribute__(self, name):
        value = object.__getattribute__(self, name)
        if name == "quantities":
            return dict(value)
        if name == "conventions":
            return deepcopy(value)
        return value

    def __reduce__(self):
        return type(self), (dict(self.quantities), self.input_hash, dict(self.conventions))

    def __getitem__(self, key: str) -> Quantity:
        return self.quantities[key]

    def __iter__(self) -> Iterator[str]:
        return iter(self.quantities)

    def __len__(self) -> int:
        return len(self.quantities)

    def to_dict(self) -> dict:
        return {
            "schema": SCHEMA_VERSION,
            "input_hash": self.input_hash,
            "conventions": dict(self.conventions),
            "quantities": {k: q.to_dict() for k, q in self.quantities.items()},
        }



_CONVENTIONS = {
    "frame": "right-handed; x forward, y port, z up; baseline z = 0",
    "trim": "T_fwd - T_aft over l_pp, negative by the stern, about the midship waterline point",
    "LCB": "percent of L_wl, positive forward of midship, along the waterplane",
    "S": "physical (non-cap) submerged faces only",
    "extents": "L_wl, B_wl and half-breadths from physical faces only",
    "sections": "transverse planes normal to hull-frame x; end stations give the end face",
    "half_breadth": "max |y| of the physical submerged section at (x_i, height z_j above baseline)",
}



def _check_station(name: str, x: float, lo: np.ndarray, hi: np.ndarray, tol: float) -> float:
    x = float(x)
    if not math.isfinite(x) or not (lo[0] - tol <= x <= hi[0] + tol):
        raise MeshContractError(
            f"{name} station x = {x!r} m lies outside the hull [{lo[0]!r}, {hi[0]!r}]"
        )
    return min(max(x, float(lo[0])), float(hi[0]))


Quantity.__module__ = "digitalmodel.naval_architecture.mesh_hydrostatics"

HydrostaticsResult.__module__ = "digitalmodel.naval_architecture.mesh_hydrostatics"
