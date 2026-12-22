# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""STL and glTF exports (#3297) on synthetic geometry; expected values by hand."""

import base64
import json
import struct

import pytest

from digitalmodel.cad import GeometryEntity, UnitDecision, read_cad
from digitalmodel.cad.export import CadExportError, to_gltf_axes, write_gltf, write_stl
from digitalmodel.cad.models import CadGeometry

M = UnitDecision("m", 1.0, "caller")
# 2 m by 1 m rectangle in the XY plane, counter-clockwise seen from +Z, plus a line.
SQUARE = CadGeometry(
    points=((0.0, 0.0, 0.0), (2.0, 0.0, 0.0), (2.0, 1.0, 0.0), (0.0, 1.0, 0.0)),
    entities=(GeometryEntity("polygon", (0, 1, 2, 3, 0)), GeometryEntity("line", (0, 2))),
    unit_decision=M,
    format="dxf",
)


def test_stl_layout_normal_and_round_trip(tmp_path):
    """Hand: closed 4-vertex polygon -> fan (0,1,2), (0,2,3): 2 facets;
    84 + 50 * 2 = 184 bytes; normal (2,0,0) x (2,1,0) = (0,0,2) -> (0,0,1)."""
    path = tmp_path / "square.stl"
    info = write_stl(SQUARE, path)
    assert info == {"facets": 2, "bytes": 184, "skipped_entities": 1, "units": "m"}
    raw = path.read_bytes()
    assert len(raw) == 184 and struct.unpack_from("<I", raw, 80) == (2,)
    assert struct.unpack_from("<3f", raw, 84) == (0.0, 0.0, 1.0)
    back = read_cad(path, units="m")
    triangles = [tuple(back.points[i] for i in e.indices) for e in back.entities]
    assert triangles == [
        ((0.0, 0.0, 0.0), (2.0, 0.0, 0.0), (2.0, 1.0, 0.0)),
        ((0.0, 0.0, 0.0), (2.0, 1.0, 0.0), (0.0, 1.0, 0.0)),
    ]


def test_gltf_accessors_axes_and_buffer(tmp_path):
    """Hand: 4 vertices * 12 B + 6 indices * 4 B = 72 B. (x, y, z) -> (x, z, -y):
    y in [0, 1] m becomes glTF z in [-1, 0] m; height (glTF y) is 0."""
    path = tmp_path / "square.gltf"
    info = write_gltf(SQUARE, path)
    assert info["triangles"] == 2 and info["vertices"] == 4 and info["bytes"] == 72
    doc = json.loads(path.read_text(encoding="utf-8"))
    assert doc["asset"]["version"] == "2.0"
    pos, idx = doc["accessors"]
    assert pos["min"] == [0.0, 0.0, -1.0] and pos["max"] == [2.0, 0.0, 0.0]
    assert pos["count"] == 4 and idx["count"] == 6
    assert doc["meshes"][0]["primitives"][0]["mode"] == 4
    data = base64.b64decode(doc["buffers"][0]["uri"].split(",", 1)[1])
    assert len(data) == doc["buffers"][0]["byteLength"] == 72
    assert struct.unpack_from("<6I", data, 48) == (0, 1, 2, 0, 2, 3)
    assert struct.unpack_from("<3f", data, 24) == (2.0, 0.0, -1.0)  # CAD (2, 1, 0)


def test_gltf_axis_map_is_a_proper_rotation():
    """Right-handedness kept: images of X, Y, Z are (1,0,0), (0,0,-1), (0,1,0);
    their triple product (1,0,0) . ((0,0,-1) x (0,1,0)) = 1."""
    ex, ey, ez = (to_gltf_axes(v) for v in ((1, 0, 0), (0, 1, 0), (0, 0, 1)))
    cross = (ey[1] * ez[2] - ey[2] * ez[1], ey[2] * ez[0] - ey[0] * ez[2], ey[0] * ez[1] - ey[1] * ez[0])
    assert sum(a * b for a, b in zip(ex, cross)) == 1
    assert ez == (0, 1, 0)


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
def test_refuses_geometry_it_would_have_to_change(tmp_path, writer):
    lines_only = CadGeometry(SQUARE.points, (GeometryEntity("line", (0, 1)),), M, "dxf")
    with pytest.raises(CadExportError, match="no triangle"):
        writer(lines_only, tmp_path / "a")
    collinear = CadGeometry(((0.0, 0, 0), (1.0, 0, 0), (2.0, 0, 0)),
                            (GeometryEntity("triangle", (0, 1, 2)),), M, "dxf")
    with pytest.raises(CadExportError, match="zero-area"):
        writer(collinear, tmp_path / "b")
    assert not (tmp_path / "a").exists() and not (tmp_path / "b").exists()
