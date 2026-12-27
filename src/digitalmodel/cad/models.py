# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Immutable, dependency-free geometry exchanged by the CAD readers."""

from dataclasses import dataclass
from numbers import Integral
from typing import Literal, cast

import numpy as np

from digitalmodel.common import validate

LengthUnit = Literal["m", "mm", "cm", "in", "ft"]
Point3D = tuple[float, float, float]
EntityKind = Literal["point", "line", "polyline", "triangle", "polygon"]
CadFormat = Literal["dxf", "stl", "obj", "dwg", "step", "iges"]
UnitBasis = Literal["file", "caller", "file_and_caller"]


class CadReadError(ValueError):
    """Input geometry cannot be read without losing required information."""


class UnitsError(CadReadError):
    """Length units are missing, unsupported or in conflict."""


@dataclass(frozen=True)
class UnitDecision:
    """Unit basis and exact scale applied to the source coordinates."""

    source_units: LengthUnit
    metres_per_unit: float
    basis: UnitBasis


@dataclass(frozen=True)
class GeometryEntity:
    """An indexed primitive; a closed polyline repeats its first index."""

    kind: EntityKind
    indices: tuple[int, ...]
    layer: str | None = None
    source_id: str | None = None


@dataclass(frozen=True)
class CadGeometry:
    """World-coordinate geometry in metres, without welding or mesh repair.

    Entity indices address points. Winding and source vertex order are retained;
    disconnected and coincident points are permitted. This record certifies
    neither watertightness nor suitability for an analysis.
    """

    points: tuple[Point3D, ...]
    entities: tuple[GeometryEntity, ...]
    unit_decision: UnitDecision
    format: CadFormat
    units: Literal["m"] = "m"


def normalized_geometry(
    points: list[Point3D],
    entities: list[GeometryEntity],
    decision: UnitDecision,
    format: CadFormat,
) -> CadGeometry:
    """Apply the resolved length scale and refuse coordinates outside the domain.

    Accepted domain: ``points`` is a non-empty list of 3-item sequences whose
    items are finite real scalars (Python or NumPy integers and floats,
    ``Decimal``, ``Fraction``), checked with ``validate.finite``; the scaled
    value must also be finite. Booleans, NumPy booleans, masked entries,
    NaN, infinities, None, complex, time values (``np.timedelta64`` is a NumPy
    integer) and text, numeric or not, are refused. ``decision.metres_per_unit``
    must be finite and positive (``validate.positive``). Entity indices are
    integers (NumPy integers included, booleans and ``np.timedelta64`` not) in
    ``0 <= i < len(points)``. Every refusal is a ``CadReadError``.
    """
    if not points or not entities:
        raise CadReadError("Geometry is empty")
    try:
        scale = validate.positive("metres_per_unit", decision.metres_per_unit)
    except (TypeError, ValueError) as exc:
        raise CadReadError(str(exc)) from exc
    scaled = []
    for n, point in enumerate(points):
        try:
            values = tuple(point)
        except TypeError as exc:
            raise CadReadError(
                "Coordinates must be finite world-coordinate triples"
            ) from exc
        if isinstance(point, (str, bytes)) or len(values) != 3:
            raise CadReadError("Coordinates must be finite world-coordinate triples")
        try:
            # Dimensional identity: x_m = x_source * metres_per_unit; unit factors
            # are sourced in units.py (NIST SP 811, 2008, Appendix B.8 and SI Prefixes).
            scaled.append(
                tuple(
                    validate.finite(
                        f"point {n} coordinate {axis}",
                        validate.finite(f"point {n} coordinate {axis}", value) * scale,
                    )
                    for axis, value in enumerate(values)
                )
            )
        except (TypeError, ValueError) as exc:
            raise CadReadError(
                f"Coordinates must be finite world-coordinate triples: {exc}"
            ) from exc
    for entity in entities:
        if not entity.indices or any(
            isinstance(index, (bool, np.bool_, np.timedelta64))
            or not isinstance(index, Integral)
            or index < 0
            or index >= len(scaled)
            for index in entity.indices
        ):
            raise CadReadError("Entity contains invalid vertex indices")
    return CadGeometry(
        cast(tuple[Point3D, ...], tuple(scaled)), tuple(entities), decision, format
    )
