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
for each fan triangle of a polygon as well as for a standalone triangle, with
one exception: in a polygon that has passed the shape checks, a fan triangle
of exactly zero input area (a straight vertex next to the fan start) is a
segment and is not written, provided it is a segment as stored too. These
area and winding tests use exact rational arithmetic, so a collinear triangle
is refused however binary64 cancellation would round it; one exact Newell
normal serves the planarity, turn and fan tests, so translation cannot make a
flat face non-planar. Polygon shape is checked again on the float32 points
that are written, with a planarity limit for float32 noise, so rounding cannot
fold a flat polygon, and the normals of adjacent fan triangles shall lie
within 0.02 rad of each other, in the input and as stored. Each exact coordinate (int, NumPy integer, Fraction,
Decimal) is rounded once to binary32, not through binary64 first; any other
real is accepted only if binary64 holds it exactly (an mpmath mpf or NumPy
longdouble with more bits is refused, not rounded twice); boolean coordinates, text
points and text coordinates (also inside a zero-dimensional NumPy array) are
refused, not parsed; complex coordinates are refused, not truncated; a mapping
or set is not a point; a NumPy datetime64 or timedelta64 is a time, not a
length or an index, and is refused. Point
indices shall lie in 0 <= i < len(points). Areas and STL normals
are computed from the float32 coordinates that are written, so a triangle
that collapses on rounding (e.g. two vertices 0.01 m apart near x = 1e6 m,
where the float32 spacing is 2**-4 = 0.0625 m) is refused. Export also
refuses a change above 1% in any face boundary edge length or total area.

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
import operator
import struct
from collections.abc import Mapping, MappingView, Set
from decimal import Decimal
from fractions import Fraction
from pathlib import Path

from .models import CadGeometry, Point3D

_SURFACE = ("triangle", "polygon")
_FLOAT = 5126  # glTF componentType FLOAT
_UINT = 5125  # glTF componentType UNSIGNED_INT


class CadExportError(ValueError):
    """Geometry cannot be exported without changing it."""


_TEXT = (str, bytes, bytearray, memoryview)
_UNORDERED = (Mapping, Set, MappingView)


def _scalar(x):
    """A zero-dimensional array's contents (NumPy ``np.array(1.0)``), else ``x``.

    The contents are then checked like any coordinate, so ``np.array("1")``
    is text and ``np.array(1 + 0j)`` is complex. An array with one or more
    dimensions is not a scalar and stays as it is, to be refused.

    A masked value (``np.ma.masked``, or a 0-d masked array with mask True) is
    missing: ``.item()`` would return the hidden value or 0, so it is refused.
    """
    _refuse_temporal(x)
    if (not isinstance(x, (numbers.Number, str, bytes)) and getattr(x, "ndim", None) == 0
            and callable(getattr(x, "item", None))):
        if bool(getattr(x, "mask", False)):
            raise CadExportError(f"coordinate {x!r} is missing (masked)")
        x = x.item()
        _refuse_temporal(x)  # a 0-d object array may hold a datetime64
    return x


def _refuse_temporal(x) -> None:
    """Refuse a NumPy datetime64 or timedelta64 value, scalar or array.

    timedelta64 is registered as ``numbers.Integral``; for units finer than
    microseconds ``int()`` gives its count (2 ns gives 2; 2 days and 2 us
    raise TypeError), and ``datetime64.item()`` gives an integer count for units finer
    than microseconds, so a time would otherwise be read as a length in m.
    """
    kind = getattr(getattr(x, "dtype", None), "kind", None)
    if kind in ("M", "m"):
        raise CadExportError(f"coordinate {x!r} is a time or duration, not a length")


def _exact(point) -> list[Fraction]:
    """The point's coordinates as exact rationals.

    Integers (including NumPy integer types) are taken whole, so no fixed-width
    product can overflow; Fraction and Decimal values are kept exact, so a
    collinear rational face stays collinear; any other real (float, NumPy
    float32) through its exact binary value, provided ``float()`` keeps it
    exactly (a wider real such as an mpmath mpf with more bits is refused); a
    zero-dimensional array is read as its contents. A missing, text, complex or non-finite coordinate refuses
    the export, and so does a point that is text, a mapping, a set or not a
    sequence.
    """
    # Text is iterable: "010" would read as the coordinates 0, 1, 0, and
    # float("1") parses, so a str or bytes point or coordinate is refused here.
    # A mapping iterates its keys and a set has no order, so neither is a point.
    if point is None or isinstance(point, _TEXT + _UNORDERED):
        raise CadExportError(f"point {point!r} is not a sequence of three numbers")
    try:
        if len(point) != 3:
            raise CadExportError(f"point {tuple(point)!r} does not have three coordinates")
    except TypeError as exc:
        raise CadExportError("point is not a sequence of three numbers") from exc
    out = []
    for x in point:
        x = _scalar(x)
        if isinstance(x, bool) or isinstance(x, _TEXT):
            raise CadExportError("coordinate is not a number")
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
        # Only a real scalar reaches float(): float() would parse text held in
        # an array and NumPy would drop a complex value's imaginary part.
        if isinstance(x, numbers.Complex) and not isinstance(x, numbers.Real):
            raise CadExportError(f"coordinate {tuple(point)!r} is complex, not real")
        if not isinstance(x, numbers.Real):
            raise CadExportError(f"coordinate {tuple(point)!r} is not a number")
        f = float(x)
        if not math.isfinite(f):
            raise CadExportError(f"coordinate {tuple(point)!r} is not finite")
        # A wider real (mpmath mpf, NumPy longdouble) would lose bits in
        # float(): an mpf equal to a Fraction could then round to another
        # binary32 value and a zero-area face would get area. Refuse it.
        if not bool(x == f):
            raise CadExportError(
                f"coordinate {tuple(point)!r} is not exact in binary64; pass a Fraction")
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


_F32_MAX = Fraction(2**128 - 2**104)  # largest finite binary32
_F32_OVERFLOW = Fraction(2**128 - 2**103)  # ties-to-even rounds this and above to infinity


def _f32_bits(f: float) -> int:
    return struct.unpack("<I", struct.pack("<f", f))[0]


def _f32_from_bits(bits: int) -> float:
    return struct.unpack("<f", struct.pack("<I", bits))[0]


def _round32(q: Fraction) -> float:
    """``q`` rounded once to the nearest binary32, ties to even.

    ``struct.pack("<f", x)`` first converts ``x`` to binary64, so an exact
    input (int, Fraction, Decimal) would be rounded twice; a value just above a
    binary32 midpoint can land on it in binary64 and then tie the other way.
    Double rounding is off by at most one binary32 step, so the nearest of the
    binary64-route result and its two binary32 neighbours is the direct result.
    For binary64 and binary32 inputs this changes nothing.
    """
    if abs(q) >= _F32_OVERFLOW:
        raise OverflowError("value does not fit a float32")
    try:
        c = struct.unpack("<f", struct.pack("<f", float(q)))[0]
    except OverflowError:  # float(q) rounded up onto the overflow midpoint
        c = math.copysign(float(_F32_MAX), q)
    # Order binary32 values by an integer key (sign-magnitude to two's complement).
    bits = _f32_bits(c)
    key = -(bits & 0x7FFFFFFF) if bits >> 31 else bits
    best = c
    for k in (key - 1, key + 1):
        cand = _f32_from_bits(k if k >= 0 else 0x80000000 | -k)
        if not math.isfinite(cand):
            continue
        d_best, d_cand = abs(Fraction(best) - q), abs(Fraction(cand) - q)
        if d_cand < d_best or (d_cand == d_best and _f32_bits(cand) & 1 == 0):
            best = cand
    return best


def stored_point(point: Point3D) -> tuple[float, float, float]:
    """The point as written: each exact coordinate rounded once to IEEE binary32.

    A point without three finite, non-boolean real coordinates refuses the export (as in
    ``_exact``) instead of raising ``struct.error``.
    """
    try:
        return tuple(_round32(q) for q in _exact(point))
    except OverflowError as exc:
        raise CadExportError("coordinate does not fit a float32") from exc


_PLANAR_TOL = 1e-9  # out-of-plane distance / polygon size, input coordinates
# Normal-range binary32 rounding moves a coordinate by up to 2**-24 of its
# magnitude. At the origin, 49 of the 59 tilted hexagons in the sweep below
# exceed the input limit after rounding. The stored limit is an implementation
# choice. It bounds the plane offset, while _FOLD_TOL bounds the local angle.
_STORED_PLANAR_TOL = 1e-3
_TURN_TOL = 1e-6  # |sum of turning angles - 2 pi|, rad, input coordinates
# As stored, a polygon within _STORED_PLANAR_TOL can miss 2 pi by ~2e-5 rad
# (1 m hexagons at 1e5 m); a star misses it by at least 2 pi.
_STORED_TURN_TOL = 1e-2
# Largest angle between the normals of adjacent fan triangles, rad, input and
# stored. The plane and turn tests scale with the polygon's size, so a narrow
# polygon can pass them and still fold (a 2 m by 2**-11 m diamond at 8192 m
# folds by 126.87 deg as stored). 2e-2 rad (1.15 deg; area excess
# 1/cos(0.01) - 1 = 5.0e-5 for two equal triangles) is an implementation
# choice. For X tilts 1 to 59 deg in 1 deg steps and Y tilt 47 deg, regular
# 6-, 16- and 64-gons of radius 1 m that pass the stored plane
# test fold by at most 6.0e-3, 1.26e-2 and 1.48e-2 rad (at 1e5, 1e4 and 1e3 m),
# while 64-gons at 1e4 m fold by up to 0.24 rad as stored and are refused.
_FOLD_TOL = 2e-2
_FOLD_TAN2 = Fraction(math.tan(_FOLD_TOL)) ** 2


def _folds(a, b) -> bool:
    """True if normals ``a`` and ``b`` are more than ``_FOLD_TOL`` apart.

    Exact: the angle exceeds the limit when a . b <= 0 or when
    |a x b|**2 > tan(limit)**2 (a . b)**2, so tiny normals cannot underflow.
    """
    d = _dot(a, b)
    if d <= 0:
        return True
    c = (a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0])
    return _dot(c, c) > _FOLD_TAN2 * d * d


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


def _check_convex_planar(pts: list[Point3D], tol: float = _PLANAR_TOL,
                         turn_tol: float = _TURN_TOL) -> list[Fraction]:
    """Refuse a polygon that a fan from its first vertex would not reproduce.

    One exact Newell normal ``n`` serves every test: every vertex within
    ``tol`` x size of the plane (the offset n . (p - p0) is exact and
    only then divided by |n|, so translating the polygon cannot create an
    offset); every turn the same way about ``n`` (no reflex vertex); turning
    angles summing to one full turn (2 pi, within ``turn_tol``), which excludes stars. Checked on
    the input coordinates and on the stored float32 coordinates; returns ``n``
    (not normalized).
    """
    q = [_exact(p) for p in pts]  # refuses non-finite coordinates first
    # Bound coordinates before converting products to binary64.
    if any(abs(c) >= _F32_OVERFLOW for p in q for c in p):
        raise CadExportError("coordinate does not fit a float32")
    n = _newell(pts)
    if not any(n):
        raise CadExportError("zero-area polygon; the exporter does not repair geometry")
    length = math.hypot(*(float(c) for c in n))
    if length == 0.0:
        raise CadExportError("polygon normal underflows in binary64")
    size = max(math.hypot(*(float(a - b) for a, b in zip(p, r))) for p in q for r in q)
    for p in q:
        offset = float(abs(_dot(n, [p[k] - q[0][k] for k in range(3)])))
        if offset > tol * size * length:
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
        if l1 * l2 == 0.0:
            raise CadExportError("polygon edge product underflows in binary64")
        cross = (e1[1] * e2[2] - e1[2] * e2[1], e1[2] * e2[0] - e1[0] * e2[2], e1[0] * e2[1] - e1[1] * e2[0])
        # The exact test above has ruled out reflex turns; clamp float noise.
        sin = max(_dot(unit, cross) / (l1 * l2), 0.0)
        total += math.atan2(sin, _dot(e1, e2) / (l1 * l2))
    if abs(total - 2.0 * math.pi) > turn_tol:
        raise CadExportError("self-intersecting polygon; a triangle fan would not reproduce it")
    return n


def _checked_indices(indices, count: int) -> list[int]:
    """The entity's indices as ints, each in ``0 <= i < count``.

    Python would read a negative index from the end of the point list (and the
    glTF remap would then reorder vertices), so it refuses the export here as
    ``models.normalized_geometry`` refuses it for read geometry. NumPy integer
    indices are accepted; bool, float, a NumPy duration and other values
    without ``__index__`` are not.
    """
    out = []
    if isinstance(indices, _TEXT + _UNORDERED):
        raise CadExportError("point indices must be an ordered sequence")
    try:
        values = iter(indices)
    except TypeError as exc:
        raise CadExportError("point indices must be an ordered sequence") from exc
    for i in values:
        if isinstance(i, bool) or not isinstance(i, numbers.Integral):
            raise CadExportError(f"point index {i!r} is not an integer")
        # np.timedelta64 is registered as Integral but has no __index__.
        try:
            i = operator.index(i)
        except TypeError as exc:
            raise CadExportError(f"point index {i!r} is not an integer") from exc
        if not 0 <= i < count:
            raise CadExportError(f"point index at position {len(out)} is outside 0..{count - 1}")
        out.append(i)
    return out


def _distorted(before, after):
    """Compare squared lengths or squared double areas without taking roots."""
    return not 99**2 * before <= 100**2 * after <= 101**2 * before


def _edge_squared(a, b):
    return sum((x - y)**2 for x, y in zip(_exact(a), _exact(b)))


def surface_triangles(geometry: CadGeometry) -> tuple[list[tuple[int, int, int]], int]:
    """Return (triangles as point-index triples, count of skipped non-surface entities).

    Indices shall lie in ``0 <= i < len(geometry.points)``. Polygon shape
    (planar, convex, simple) is checked on the input coordinates and again on
    the float32 coordinates that are written. Every output triangle
    (standalone, or one fan triangle of a polygon) must have non-zero area both
    in the input and in the float32 coordinates that are written
    (``stored_point``), and the same winding in both. Each fan triangle of a
    polygon must also face the polygon's Newell normal, in the input and as
    stored, so that no two fan triangles overlap with opposite windings. A
    fan triangle of exactly zero input area in such a polygon (a straight
    vertex next to the fan start) adds no area and is not written; it is
    refused if float32 rounding gives it area.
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
        indices = _checked_indices(entity.indices, len(geometry.points))
        if len(indices) > 3 and indices[0] == indices[-1]:
            indices.pop()  # a closed loop repeats its first index
        if entity.kind == "triangle" and len(indices) != 3:
            raise CadExportError("a triangle needs three point indices")
        if len(indices) < 3:
            raise CadExportError("a surface entity needs at least three vertices")
        polygon_normal = None
        prev = None  # (stored, input) normals of the previous fan triangle
        if len(indices) > 3:
            polygon_normal = _check_convex_planar([geometry.points[i] for i in indices])
            # The same shape tests on the float32 points that are written: rounding
            # can bend a flat polygon (a fold between fan triangles) or make it reflex.
            stored_normal = _check_convex_planar(
                [at(i) for i in indices], _STORED_PLANAR_TOL, _STORED_TURN_TOL)
        for k in range(1, len(indices) - 1):
            tri = (indices[0], indices[k], indices[k + 1])
            # Each output triangle, fan or standalone: non-zero area in the input,
            # non-zero area as stored, and the stored winding that of the input.
            n = _cross(*(at(i) for i in tri))  # first: refuses non-finite points
            n_in = _cross(*(geometry.points[i] for i in tri))
            if polygon_normal is not None and not any(n_in):
                # A straight vertex next to the fan start: in a polygon that has
                # passed the convex and planar checks this fan triangle is a
                # segment and adds no area, so it is not written. It must stay a
                # segment as stored, or the written fan would leave a gap.
                if any(n):
                    raise CadExportError("straight vertex is not straight after float32 "
                                         "rounding; the exporter does not repair geometry")
                continue
            if not any(n_in) or not any(n):
                raise CadExportError("zero-area triangle; the exporter does not repair geometry")
            if not _dot(n, n_in) > 0.0:
                raise CadExportError("triangle reversed after float32 rounding")
            # A fan triangle facing against the polygon normal (input or stored)
            # means the fan folds over itself: the polygon crosses or is concave.
            if polygon_normal is not None and not (
                    _dot(n_in, polygon_normal) > 0.0 and _dot(n, polygon_normal) > 0.0):
                raise CadExportError("fan triangle opposes the polygon normal; "
                                     "the polygon is self-intersecting or concave")
            # Adjacent fan triangles shall lie flat against each other, input and
            # stored: the plane test alone admits a fold in a narrow polygon.
            if prev is not None and _folds(prev[1], n_in):
                raise CadExportError("adjacent fan triangles fold by more than "
                                     f"{_FOLD_TOL} rad; the input polygon is not flat")
            if prev is not None and _folds(prev[0], n):
                raise CadExportError("adjacent fan triangles fold by more than "
                                     f"{_FOLD_TOL} rad; the polygon is not flat as stored")
            prev = (n, n_in)
            triangles.append(tri)
        # Fan diagonals and sliver areas depend on the starting vertex.
        # Compare the face itself using its exact double-area vectors.
        if polygon_normal is None:
            polygon_normal, stored_normal = n_in, n
        if _distorted(_dot(polygon_normal, polygon_normal), _dot(stored_normal, stored_normal)) or any(
            _distorted(_edge_squared(geometry.points[i], geometry.points[j]),
                       _edge_squared(at(i), at(j)))
            for i, j in zip(indices, indices[1:] + indices[:1])
        ):
            raise CadExportError("float32 rounding distorts an edge or area by more than 1%")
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
