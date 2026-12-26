# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Dependency-free STL and glTF exports of the surface faces in CadGeometry.

Only ``triangle`` and ``polygon`` entities are exported; points, lines and
polylines are not surfaces and are counted as skipped. Polygons are split into
a triangle fan from their first vertex, which is exact only for convex planar
polygons; a concave, self-intersecting or non-planar polygon refuses the export
(a fan would add or reverse area). Concavity is tested exactly: any vertex
whose turn opposes the polygon normal, in the input or as stored, is reflex
and refuses the export, however shallow; straight vertices are allowed. No welding, repair or re-orientation is
applied: winding is kept, and a triangle whose stored float32 vertices have
zero area, in the input or as stored, refuses the export instead of being
dropped, and so does a triangle whose stored winding is reversed. This holds
for each fan triangle of a polygon as well as for a standalone triangle. These
area and winding tests use exact rational arithmetic, so a collinear triangle
is refused however binary64 cancellation would round it; one exact Newell
normal serves the planarity, turn and fan tests, so translation cannot make a
flat face non-planar. Areas and STL normals
are computed from the float32 coordinates that are written, so a triangle
that collapses on rounding (e.g. two vertices 0.01 m apart near x = 1e6 m,
where the float32 spacing is 2**-4 = 0.0625 m) is refused.

Formats:

* Binary STL: 80-byte header, uint32 facet count, then per facet 12 float32
  (normal, three vertices) and a uint16 attribute, little-endian; 50 bytes per
  facet. STL carries no units; coordinates are written in metres and a reader
  shall be told so.
* glTF 2.0 (Khronos, glTF 2.0 specification, section 3.4 "Coordinate system
  and units"): metres, right-handed, +Y up. CAD +Z up is mapped to glTF +Y by
  a -90 degree rotation about X: (x, y, z) -> (x, z, -y). One mesh, one
  primitive, mode 4 (TRIANGLES), float32 POSITION with min/max and uint32
  indices, buffer embedded as a base64 data URI.
"""

from __future__ import annotations

import base64
import json
import math
import numbers
import struct
from decimal import Decimal
from fractions import Fraction
from pathlib import Path

from .models import CadGeometry, Point3D

_SURFACE = ("triangle", "polygon")
_FLOAT = 5126  # glTF componentType FLOAT
_UINT = 5125  # glTF componentType UNSIGNED_INT


class CadExportError(ValueError):
    """Geometry cannot be exported without changing it."""


def _exact(point) -> list[Fraction]:
    """The point's coordinates as exact rationals.

    Integers (including NumPy integer types) are taken whole, so no fixed-width
    product can overflow; Fraction and Decimal values are kept exact, so a
    collinear rational face stays collinear; any other real (float, NumPy
    float32) through its exact binary value. A missing or non-finite coordinate refuses the export.
    """
    if len(point) != 3:
        raise CadExportError(f"point {tuple(point)!r} does not have three coordinates")
    out = []
    for x in point:
        if isinstance(x, numbers.Integral):
            out.append(Fraction(int(x)))
            continue
        if isinstance(x, numbers.Rational):  # e.g. Fraction: kept exact
            out.append(Fraction(int(x.numerator), int(x.denominator)))
            continue
        if isinstance(x, Decimal):
            if not x.is_finite():
                raise CadExportError(f"coordinate {tuple(point)!r} is not finite")
            out.append(Fraction(x))
            continue
        try:
            f = float(x)
        except (TypeError, ValueError) as exc:
            raise CadExportError(f"coordinate {tuple(point)!r} is not a number") from exc
        if not math.isfinite(f):
            raise CadExportError(f"coordinate {tuple(point)!r} is not finite")
        out.append(Fraction(f))
    return out


def _cross(a: Point3D, b: Point3D, c: Point3D) -> tuple[Fraction, Fraction, Fraction]:
    """Twice the vector area of triangle abc, exactly.

    Every finite float is a rational, so the differences and products are
    computed without rounding: a collinear triangle gives exactly zero whatever
    the cancellation in binary64 would have left.
    """
    a, b, c = (_exact(p) for p in (a, b, c))
    u = [b[i] - a[i] for i in range(3)]
    v = [c[i] - a[i] for i in range(3)]
    return (u[1] * v[2] - u[2] * v[1], u[2] * v[0] - u[0] * v[2], u[0] * v[1] - u[1] * v[0])


def _dot(a, b) -> float:
    return sum(x * y for x, y in zip(a, b))


def stored_point(point: Point3D) -> tuple[float, float, float]:
    """The point as written: each coordinate rounded to IEEE binary32."""
    try:
        packed = struct.pack("<3f", *point)
    except OverflowError as exc:
        raise CadExportError(f"coordinate {point!r} does not fit a float32") from exc
    stored = struct.unpack("<3f", packed)
    if not all(math.isfinite(c) for c in stored):
        raise CadExportError(f"coordinate {point!r} is not finite")
    return stored


_PLANAR_TOL = 1e-9  # out-of-plane distance / polygon size


def _newell(pts) -> list[Fraction]:
    """Twice the polygon's vector area (Newell's method), exactly."""
    q = [_exact(p) for p in pts]
    m = len(q)
    n = [Fraction(0)] * 3
    for i in range(m):
        a, b = q[i], q[(i + 1) % m]
        n[0] += (a[1] - b[1]) * (a[2] + b[2])
        n[1] += (a[2] - b[2]) * (a[0] + b[0])
        n[2] += (a[0] - b[0]) * (a[1] + b[1])
    return n


def _check_turns(pts, n) -> None:
    """Refuse a reflex vertex, exactly.

    Each turn (prev, cur, next) is computed in exact rationals; a turn whose
    dot product with the exact normal ``n`` is negative is reflex. Zero (a
    straight vertex) is allowed. No tolerance, so a shallow notch is refused
    whichever vertex the fan starts from.
    """
    m = len(pts)
    for i in range(m):
        if _dot(_cross(pts[i - 1], pts[i], pts[(i + 1) % m]), n) < 0:
            raise CadExportError("concave polygon; a triangle fan would add or reverse area")


def _check_convex_planar(pts: list[Point3D]) -> list[Fraction]:
    """Refuse a polygon that a fan from its first vertex would not reproduce.

    One exact Newell normal ``n`` serves every test: every vertex within
    ``_PLANAR_TOL`` x size of the plane (the offset n . (p - p0) is exact and
    only then divided by |n|, so translating the polygon cannot create an
    offset); every turn the same way about ``n`` (no reflex vertex); turning
    angles summing to one full turn (2 pi), which excludes stars. Checked on
    the input coordinates; returns ``n`` (not normalized).
    """
    q = [_exact(p) for p in pts]  # refuses non-finite coordinates first
    n = _newell(pts)
    if not any(n):
        raise CadExportError("zero-area polygon; the exporter does not repair geometry")
    length = math.hypot(*(float(c) for c in n))
    size = max(math.hypot(*(float(a - b) for a, b in zip(p, r))) for p in q for r in q)
    for p in q:
        offset = float(abs(_dot(n, [p[k] - q[0][k] for k in range(3)])))
        if offset > _PLANAR_TOL * size * length:
            raise CadExportError("non-planar polygon; a triangle fan would not reproduce it")
    _check_turns(pts, n)
    unit = [float(c) / length for c in n]
    m = len(q)
    total = 0.0
    for i in range(m):
        prev, cur, nxt = q[i - 1], q[i], q[(i + 1) % m]
        e1 = [float(cur[k] - prev[k]) for k in range(3)]
        e2 = [float(nxt[k] - cur[k]) for k in range(3)]
        l1, l2 = math.hypot(*e1), math.hypot(*e2)
        if l1 == 0.0 or l2 == 0.0:
            raise CadExportError("polygon repeats a vertex; the exporter does not repair geometry")
        cross = (e1[1] * e2[2] - e1[2] * e2[1], e1[2] * e2[0] - e1[0] * e2[2], e1[0] * e2[1] - e1[1] * e2[0])
        # The exact test above has ruled out reflex turns; clamp float noise.
        sin = max(_dot(unit, cross) / (l1 * l2), 0.0)
        total += math.atan2(sin, _dot(e1, e2) / (l1 * l2))
    if abs(total - 2.0 * math.pi) > 1e-6:
        raise CadExportError("self-intersecting polygon; a triangle fan would not reproduce it")
    return n


def surface_triangles(geometry: CadGeometry) -> tuple[list[tuple[int, int, int]], int]:
    """Return (triangles as point-index triples, count of skipped non-surface entities).

    Polygon shape is checked on the input coordinates. Every output triangle
    (standalone, or one fan triangle of a polygon) must have non-zero area both
    in the input and in the float32 coordinates that are written
    (``stored_point``), and the same winding in both. Each fan triangle of a
    polygon must also face the polygon's Newell normal, in the input and as
    stored, so that no two fan triangles overlap with opposite windings.
    """
    triangles: list[tuple[int, int, int]] = []
    skipped = 0
    stored: dict[int, tuple[float, float, float]] = {}

    def at(i: int) -> tuple[float, float, float]:
        if i not in stored:
            stored[i] = stored_point(geometry.points[i])
        return stored[i]

    for entity in geometry.entities:
        if entity.kind not in _SURFACE:
            skipped += 1
            continue
        indices = list(entity.indices)
        if len(indices) > 3 and indices[0] == indices[-1]:
            indices.pop()  # a closed loop repeats its first index
        if len(indices) < 3:
            raise CadExportError("a surface entity needs at least three vertices")
        unit = None
        if len(indices) > 3:
            unit = _check_convex_planar([geometry.points[i] for i in indices])
            stored_pts = [at(i) for i in indices]
            _check_turns(stored_pts, _newell(stored_pts))  # and no reflex vertex as stored
        for k in range(1, len(indices) - 1):
            tri = (indices[0], indices[k], indices[k + 1])
            # Each output triangle, fan or standalone: non-zero area in the input,
            # non-zero area as stored, and the stored winding that of the input.
            n = _cross(*(at(i) for i in tri))  # first: refuses non-finite points
            n_in = _cross(*(geometry.points[i] for i in tri))
            if not any(n_in) or not any(n):
                raise CadExportError("zero-area triangle; the exporter does not repair geometry")
            if not _dot(n, n_in) > 0.0:
                raise CadExportError("triangle reversed after float32 rounding")
            # A fan triangle facing against the polygon normal (input or stored)
            # means the fan folds over itself: the polygon crosses or is concave.
            if unit is not None and not (_dot(n_in, unit) > 0.0 and _dot(n, unit) > 0.0):
                raise CadExportError("fan triangle opposes the polygon normal; "
                                     "the polygon is self-intersecting or concave")
            triangles.append(tri)
    if not triangles:
        raise CadExportError("geometry has no triangle or polygon faces to export")
    return triangles, skipped


def write_stl(geometry: CadGeometry, destination: str | Path) -> dict:
    """Write binary STL in metres; return facet and byte counts."""
    triangles, skipped = surface_triangles(geometry)
    body = bytearray(b"digitalmodel cad export; units m".ljust(80, b" "))
    body += struct.pack("<I", len(triangles))
    for tri in triangles:
        pts = [stored_point(geometry.points[i]) for i in tri]  # normal from the stored values
        n = [float(c) for c in _cross(*pts)]
        length = math.hypot(*n)
        body += struct.pack("<3f", *(c / length for c in n))
        for p in pts:
            body += struct.pack("<3f", *p)
        body += struct.pack("<H", 0)
    path = Path(destination)
    path.write_bytes(bytes(body))
    return {"facets": len(triangles), "bytes": len(body), "skipped_entities": skipped, "units": "m"}


def to_gltf_axes(point: Point3D) -> tuple[float, float, float]:
    """CAD Z-up metres to glTF Y-up metres: (x, y, z) -> (x, z, -y).

    Negation is applied to Python floats, so a NumPy integer coordinate cannot
    wrap (uint8 1 -> 255, int32 -2**31 -> -2**31).
    """
    x, y, z = (float(c) for c in point)
    return (x, z, -y)


def write_gltf(geometry: CadGeometry, destination: str | Path) -> dict:
    """Write a single-mesh glTF 2.0 JSON file with an embedded buffer."""
    triangles, skipped = surface_triangles(geometry)
    used = sorted({i for tri in triangles for i in tri})
    remap = {old: new for new, old in enumerate(used)}
    positions = [to_gltf_axes(stored_point(geometry.points[i])) for i in used]
    pos_bytes = b"".join(struct.pack("<3f", *p) for p in positions)
    idx_bytes = b"".join(struct.pack("<3I", *(remap[i] for i in tri)) for tri in triangles)
    data = pos_bytes + idx_bytes
    # min/max of the float32 values actually stored, as the specification requires.
    stored = [struct.unpack("<3f", pos_bytes[k:k + 12]) for k in range(0, len(pos_bytes), 12)]
    document = {
        "asset": {"version": "2.0", "generator": "digitalmodel.cad.export"},
        "scene": 0,
        "scenes": [{"nodes": [0]}],
        "nodes": [{"mesh": 0}],
        "meshes": [{"primitives": [{"attributes": {"POSITION": 0}, "indices": 1, "mode": 4}]}],
        "buffers": [{
            "byteLength": len(data),
            "uri": "data:application/octet-stream;base64," + base64.b64encode(data).decode("ascii"),
        }],
        "bufferViews": [
            {"buffer": 0, "byteOffset": 0, "byteLength": len(pos_bytes), "target": 34962},
            {"buffer": 0, "byteOffset": len(pos_bytes), "byteLength": len(idx_bytes), "target": 34963},
        ],
        "accessors": [
            {"bufferView": 0, "componentType": _FLOAT, "count": len(positions), "type": "VEC3",
             "min": [min(p[a] for p in stored) for a in range(3)],
             "max": [max(p[a] for p in stored) for a in range(3)]},
            {"bufferView": 1, "componentType": _UINT, "count": 3 * len(triangles), "type": "SCALAR"},
        ],
    }
    Path(destination).write_text(json.dumps(document, indent=1, allow_nan=False) + "\n", encoding="utf-8")
    return {"triangles": len(triangles), "vertices": len(positions), "bytes": len(data),
            "skipped_entities": skipped, "units": "m", "up_axis": "+Y"}
