# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Dependency-free STL and glTF exports of the surface faces in CadGeometry.

Only ``triangle`` and ``polygon`` entities are exported; points, lines and
polylines are not surfaces and are counted as skipped. Polygons are split into
a triangle fan from their first vertex, which is exact only for convex planar
polygons; non-convex polygons are outside this exporter. No welding, repair or
re-orientation is applied: winding is kept, and a zero-area triangle refuses
the export instead of being dropped.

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
import struct
from pathlib import Path

from .models import CadGeometry, Point3D

_SURFACE = ("triangle", "polygon")
_FLOAT = 5126  # glTF componentType FLOAT
_UINT = 5125  # glTF componentType UNSIGNED_INT


class CadExportError(ValueError):
    """Geometry cannot be exported without changing it."""


def _cross(a: Point3D, b: Point3D, c: Point3D) -> tuple[float, float, float]:
    u = [b[i] - a[i] for i in range(3)]
    v = [c[i] - a[i] for i in range(3)]
    return (u[1] * v[2] - u[2] * v[1], u[2] * v[0] - u[0] * v[2], u[0] * v[1] - u[1] * v[0])


def surface_triangles(geometry: CadGeometry) -> tuple[list[tuple[int, int, int]], int]:
    """Return (triangles as point-index triples, count of skipped non-surface entities)."""
    triangles: list[tuple[int, int, int]] = []
    skipped = 0
    for entity in geometry.entities:
        if entity.kind not in _SURFACE:
            skipped += 1
            continue
        indices = list(entity.indices)
        if len(indices) > 3 and indices[0] == indices[-1]:
            indices.pop()  # a closed loop repeats its first index
        if len(indices) < 3:
            raise CadExportError("a surface entity needs at least three vertices")
        for k in range(1, len(indices) - 1):
            tri = (indices[0], indices[k], indices[k + 1])
            n = _cross(*(geometry.points[i] for i in tri))
            if math.hypot(*n) == 0.0:
                raise CadExportError("zero-area triangle; the exporter does not repair geometry")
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
        pts = [geometry.points[i] for i in tri]
        n = _cross(*pts)
        length = math.hypot(*n)
        body += struct.pack("<3f", *(c / length for c in n))
        for p in pts:
            body += struct.pack("<3f", *p)
        body += struct.pack("<H", 0)
    path = Path(destination)
    path.write_bytes(bytes(body))
    return {"facets": len(triangles), "bytes": len(body), "skipped_entities": skipped, "units": "m"}


def to_gltf_axes(point: Point3D) -> tuple[float, float, float]:
    """CAD Z-up metres to glTF Y-up metres: (x, y, z) -> (x, z, -y)."""
    x, y, z = point
    return (x, z, -y)


def write_gltf(geometry: CadGeometry, destination: str | Path) -> dict:
    """Write a single-mesh glTF 2.0 JSON file with an embedded buffer."""
    triangles, skipped = surface_triangles(geometry)
    used = sorted({i for tri in triangles for i in tri})
    remap = {old: new for new, old in enumerate(used)}
    positions = [to_gltf_axes(geometry.points[i]) for i in used]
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
