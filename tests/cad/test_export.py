# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""STL and glTF exports (#3297) on synthetic geometry; expected values by hand."""

import base64
import json
import math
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


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
def test_refuses_triangle_that_collapses_in_float32(tmp_path, writer):
    """Review r1 point 1. Area in float64: 0.5 * 0.01 m * 1 m = 0.005 m^2. Near
    x = 1e6 m (2**19 <= x < 2**20) float32 spacing is 2**(19 - 23) = 0.0625 m,
    so 1000000.01 is stored as 1000000.0 and the stored triangle has zero area."""
    assert struct.unpack("<f", struct.pack("<f", 1000000.01))[0] == 1000000.0
    far = CadGeometry(((1000000.0, 0.0, 0.0), (1000000.01, 0.0, 0.0), (1000000.0, 1.0, 0.0)),
                      (GeometryEntity("triangle", (0, 1, 2)),), M, "dxf")
    with pytest.raises(CadExportError, match="zero-area"):
        writer(far, tmp_path / "far")
    assert not (tmp_path / "far").exists()


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("dx, match", [(11 / 128, "reversed"), (10 / 128, "zero-area")])
def test_refuses_triangle_reversed_or_created_by_float32(tmp_path, writer, dx, match):
    """Review r2 point 1. Input double area dx - 2 x 5/128: +1/128 m^2 for
    dx = 11/128 m, zero for dx = 10/128 m. Spacing near 1e6 m is 1/16 = 8/128 m,
    so 11/128, 10/128 and 5/128 all store as 8/128 and the stored double area is
    8/128 - 2 x 8/128 = -8/128 m^2: a +1/256 m^2 face flips to -1/32 m^2 and a
    line becomes that face. Both are refused before any file is written."""
    def f32(v):
        return struct.unpack("<f", struct.pack("<f", v))[0]

    for v in (1e6 + 11 / 128, 1e6 + 10 / 128, 1e6 + 5 / 128):
        assert f32(v) == 1e6 + 8 / 128
    assert dx - 2 * 5 / 128 == (1 / 128 if dx == 11 / 128 else 0.0)
    pts = ((1e6, 0.0, 0.0), (1e6 + dx, 2.0, 0.0), (1e6 + 5 / 128, 1.0, 0.0))
    g = CadGeometry(pts, (GeometryEntity("triangle", (0, 1, 2)),), M, "obj")
    with pytest.raises(CadExportError, match=match):
        writer(g, tmp_path / "face")
    assert not (tmp_path / "face").exists()


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
def test_refuses_concave_polygon_read_from_obj(tmp_path, writer):
    """Review r1 point 2. Shoelace area of (0,0) (3,0) (3,3) (2,1) (0,3) is
    (0 + 9 - 3 + 6 + 0) / 2 = 6 m^2; the fan from vertex 1 gives signed areas
    +4.5, -1.5 and +3 m^2 (9 m^2 of facets, one reversed). The turn at (2,1) is
    (-1,-2) x (-2,2) = -6, a reflex vertex."""
    src = tmp_path / "concave.obj"
    src.write_text("v 0 0 0\nv 3 0 0\nv 3 3 0\nv 2 1 0\nv 0 3 0\nf 1 2 3 4 5\n", encoding="utf-8")
    geometry = read_cad(src, units="m")
    with pytest.raises(CadExportError, match="concave"):
        writer(geometry, tmp_path / "out")
    assert not (tmp_path / "out").exists()


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
def test_refuses_star_and_non_planar_polygons(tmp_path, writer):
    """A pentagram turns the same way at every vertex but twice round (4 pi);
    a 1 m square with one corner lifted 0.1 m is not planar."""
    ring = [(math.cos(2 * math.pi * k / 5), math.sin(2 * math.pi * k / 5), 0.0) for k in range(5)]
    star = CadGeometry(tuple(ring), (GeometryEntity("polygon", (0, 2, 4, 1, 3)),), M, "dxf")
    with pytest.raises(CadExportError, match="self-intersecting|concave"):
        writer(star, tmp_path / "star")
    bent = CadGeometry(((0.0, 0.0, 0.0), (1.0, 0.0, 0.0), (1.0, 1.0, 0.1), (0.0, 1.0, 0.0)),
                       (GeometryEntity("polygon", (0, 1, 2, 3)),), M, "dxf")
    with pytest.raises(CadExportError, match="non-planar"):
        writer(bent, tmp_path / "bent")


def test_convex_pentagon_far_from_origin_is_exported(tmp_path):
    """Convex polygon with a straight (collinear) vertex at x = 1e6 m: fan
    areas 1, 2 and 1 m^2 in fan order sum to the shoelace area 4 m^2 of the 2 x 2 m square."""
    x0 = 1000000.0
    pts = ((x0, 0.0, 0.0), (x0 + 1, 0.0, 0.0), (x0 + 2, 0.0, 0.0), (x0 + 2, 2.0, 0.0), (x0, 2.0, 0.0))
    geometry = CadGeometry(pts, (GeometryEntity("polygon", (1, 2, 3, 4, 0)),), M, "dxf")
    info = write_stl(geometry, tmp_path / "p.stl")
    assert info["facets"] == 3
    raw = (tmp_path / "p.stl").read_bytes()
    total = 0.0
    for f in range(3):
        v = [struct.unpack_from("<3f", raw, 84 + 50 * f + 12 * (j + 1)) for j in range(3)]
        u, w = [v[1][i] - v[0][i] for i in range(3)], [v[2][i] - v[0][i] for i in range(3)]
        total += 0.5 * (u[0] * w[1] - u[1] * w[0])
        assert struct.unpack_from("<3f", raw, 84 + 50 * f) == (0.0, 0.0, 1.0)
    assert total == 4.0


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
def test_refuses_line_given_as_polygon_that_float32_widens(tmp_path, writer):
    """Review r3 point 1. Four collinear points, each step exactly
    (1/256 + 2**-33, 1, 0) m: every input fan cross product is zero. Near 1e6 m
    the float32 spacing is 1/16 m, so the X offsets 7/256 + k (1/256 + 2**-33)
    store as 0, 1/16, 1/16, 1/16 m and each stored fan triangle has area
    (1/16 x 1) / 2 = 1/32 m^2. Refused on the input area, before any file."""
    def f32(v):
        return struct.unpack("<f", struct.pack("<f", v))[0]

    pts = tuple((1e6 + 7 / 256 + k * (1 / 256 + 2**-33), k + 2**-27, 0.0) for k in range(4))
    assert [f32(p[0]) - 1e6 for p in pts] == [0.0, 1 / 16, 1 / 16, 1 / 16]
    g = CadGeometry(pts, (GeometryEntity("polygon", (0, 1, 2, 3)),), M, "obj")
    with pytest.raises(CadExportError, match="zero-area"):
        writer(g, tmp_path / "line")
    assert not (tmp_path / "line").exists()


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
def test_refuses_crossing_polygon_whose_turns_pass(tmp_path, writer):
    """Review r4 point 1. With e = 2**-22 (all coordinates exact in float32),
    edge 2->3 crosses edge 0->1 at (2048 x 2/5, 0) = (819.2, 0) m. Both negative
    turn sines (about -7.0e-10 and -1.2e-10) are inside the 1e-9 straight-line
    tolerance and the turns sum to 2 pi within 1e-6, so the turn test passes.
    Newell z = (-1024)(-3e) + 2048(-e) = 1024e > 0: the polygon normal is +Z.
    Fan double areas are 1024(-3e) = -3072e (012, pointing -Z) and
    2048(2e) = +4096e (023, +Z): triangle 012 opposes the polygon normal.
    Since r6 the exact turn test refuses it first: the turn at vertex 1 is
    (1024,0) x (1024,-3e) = -3072e < 0."""
    e = 2**-22
    src = tmp_path / "cross.obj"
    src.write_text(f"v 0 0 0\nv 1024 0 0\nv 2048 {-3 * e!r} 0\nv 0 {2 * e!r} 0\nf 1 2 3 4\n",
                   encoding="utf-8")
    g = read_cad(src, units="m")
    assert g.points[2][1] == -3 * e and g.points[3][1] == 2 * e
    with pytest.raises(CadExportError, match="concave|opposes the polygon normal"):
        writer(g, tmp_path / "cross")
    assert not (tmp_path / "cross").exists()


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("order", [(0, 1, 2), (2, 0, 1)])
def test_refuses_collinear_triangle_that_binary64_cancellation_hides(tmp_path, writer, order):
    """Review r5 point 1. All three points lie on y = 3x, z = 0 and are exact in
    float32. Exact double area with a = 1e6: (b - a)(-3a) - (3b - 3a)(-a) = 0.
    In binary64 the two products near 3e12 m^2 round one step apart,
    2**(41 - 52) = 2**-11 m^2, so a float cross product is non-zero for order
    012. The area test is now exact, so both orders are refused."""
    from fractions import Fraction

    b = 2**-10 + 2**-32
    pts = tuple((x, 3 * x, 0.0) for x in (1e6, b, 0.0))
    assert all(struct.unpack("<3f", struct.pack("<3f", *p)) == p for p in pts)
    a, bf = Fraction(1e6), Fraction(b)
    assert (bf - a) * (-3 * a) - (3 * bf - 3 * a) * (-a) == 0
    g = CadGeometry(pts, (GeometryEntity("triangle", order),), M, "obj")
    with pytest.raises(CadExportError, match="zero-area"):
        writer(g, tmp_path / "line")
    assert not (tmp_path / "line").exists()


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("order", ["1 2 3 4", "2 3 4 1"])
def test_refuses_shallow_concave_dart_from_any_start(tmp_path, writer, order):
    """Review r6 point 1. With e = 2**-22 (all coordinates exact in float32) the
    dart (0,e) (-1024,0) (0,e/2) (1024,0) has shoelace double area
    1024e - 512e - 512e + 1024e = 1024e > 0 (normal +Z). The turn at the notch
    (0,e/2) is (1024,e/2) x (1024,-e/2) = -1024e = -1/4096 m^2: reflex. Its sine,
    about -2.33e-10, was inside the old 1e-9 straight-line cutoff, and the fan
    from vertex 1 has double areas +512e and +512e, so order 1234 was written.
    The turn sign is now exact, so both starts are refused."""
    e = 2**-22
    src = tmp_path / "dart.obj"
    src.write_text(f"v 0 {e!r} 0\nv -1024 0 0\nv 0 {e / 2!r} 0\nv 1024 0 0\nf {order}\n",
                   encoding="utf-8")
    g = read_cad(src, units="m")
    assert all(struct.unpack("<3f", struct.pack("<3f", *p)) == p for p in g.points)
    with pytest.raises(CadExportError, match="concave"):
        writer(g, tmp_path / "dart")
    assert not (tmp_path / "dart").exists()


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("x", [0.0, 1e6])
def test_flat_trapezoid_is_planar_after_translation(tmp_path, writer, x):
    """Review r7: a 10 mm trapezoid in the plane X = x. Hand: fan double areas
    0.01 x 0.001 = 0.00001 and 0.01 x 0.01 = 0.0001 m^2, so 2 facets and area
    (0.00001 + 0.0001) / 2 = 0.000055 m^2 at both offsets. A binary64 Newell
    sum at X = 1e6 leaves -3.64e-12 m^2 of Y residue, a spurious 3.3e-10 m
    offset against the 1e-9 x sqrt(2) x 0.01 = 1.41e-11 m limit."""
    pts = ((x, 0.0, 0.0), (x, 0.01, 0.0), (x, 0.01, 0.001), (x, 0.0, 0.01))
    g = CadGeometry(pts, (GeometryEntity("polygon", (0, 1, 2, 3)),), M, "obj")
    info = writer(g, tmp_path / "face")
    assert info.get("facets", info.get("triangles")) == 2
    if writer is write_stl:
        raw = (tmp_path / "face").read_bytes()
        area = 0.0
        for f in range(2):
            a, b, c = (struct.unpack_from("<3f", raw, 84 + 50 * f + 12 * k) for k in (1, 2, 3))
            u = [b[i] - a[i] for i in range(3)]
            v = [c[i] - a[i] for i in range(3)]
            area += math.hypot(u[1] * v[2] - u[2] * v[1], u[2] * v[0] - u[0] * v[2], u[0] * v[1] - u[1] * v[0]) / 2
        assert area == pytest.approx(0.000055, rel=1e-6)


SQ = ((0, 0, 0), (1, 0, 0), (1, 1, 0), (0, 1, 0))


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("kind", ["int32", "float32"])
def test_numpy_coordinates_are_exported(tmp_path, writer, kind):
    """A 2**20 m int32 square: binary64 Newell terms reach 2**41 but int32
    products overflow; exact rationals give double area 2 x 2**40, 2 facets.
    float32 coordinates convert exactly (previously a bare TypeError)."""
    np = pytest.importorskip("numpy")
    scale, dtype = (2**20, np.int32) if kind == "int32" else (1, np.float32)
    pts = tuple(tuple(dtype(v * scale) for v in p) for p in SQ)
    g = CadGeometry(pts, (GeometryEntity("polygon", (0, 1, 2, 3)),), M, "obj")
    info = writer(g, tmp_path / "face")
    assert info.get("facets", info.get("triangles")) == 2


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("bad", [float("nan"), float("inf"), None, "missing"])
def test_refuses_non_finite_or_missing_coordinate(tmp_path, writer, bad):
    pts = [list(map(float, p)) for p in SQ]
    if bad == "missing":
        pts = [p[:2] for p in pts]  # the Z column absent throughout
        match = "three coordinates"
    else:
        pts[2][1] = bad
        match = "not finite" if bad is not None else "not a number"
    g = CadGeometry(tuple(map(tuple, pts)), (GeometryEntity("polygon", (0, 1, 2, 3)),), M, "obj")
    with pytest.raises(CadExportError, match=match):
        writer(g, tmp_path / "face")


@pytest.mark.parametrize("dtype", ["uint8", "int32"])
def test_gltf_axis_map_uses_float_values_of_numpy_integers(tmp_path, dtype):
    """Issue #5962 point 1. (x, y, z) -> (x, z, -y) on the float values, not on
    the NumPy scalar: uint8 y = 1 gave z = 255 (winding reversed) and int32
    y = -2**31 stayed -2**31. Hand: uint8 unit square -> z in [-1, 0];
    int32 square with y in [-2**31, 0] -> z in [0, 2**31] (exact in float32)."""
    np = pytest.importorskip("numpy")
    if dtype == "uint8":
        sq, lo, hi = SQ, [0.0, 0.0, -1.0], [1.0, 0.0, 0.0]
    else:
        x, y = 2**30, -(2**31)
        sq, lo, hi = ((0, y, 0), (x, y, 0), (x, 0, 0), (0, 0, 0)), [0.0, 0.0, 0.0], [2.0**30, 0.0, 2.0**31]
    pts = tuple(tuple(getattr(np, dtype)(v) for v in p) for p in sq)
    g = CadGeometry(pts, (GeometryEntity("polygon", (0, 1, 2, 3)),), M, "obj")
    write_gltf(g, tmp_path / "face.gltf")
    doc = json.loads((tmp_path / "face.gltf").read_text(encoding="utf-8"))
    assert doc["accessors"][0]["min"] == lo and doc["accessors"][0]["max"] == hi
    data = base64.b64decode(doc["buffers"][0]["uri"].split(",", 1)[1])
    got = [struct.unpack_from("<3f", data, 12 * k) for k in range(4)]
    assert got == [(float(a), float(c), -float(b)) for a, b, c in sq]
    a, b, c = got[:3]  # first fan triangle faces glTF +Y (CAD +Z)
    assert (b[2] - a[2]) * (c[0] - a[0]) - (b[0] - a[0]) * (c[2] - a[2]) > 0


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("kind", ["Fraction", "Decimal"])
def test_refuses_collinear_rational_triangle(tmp_path, writer, kind):
    """Issue #5962 point 2. (0, 0), (1/2, 1/10), (5/2, 1/2) lie on y = x/5:
    exact double area 1/2 x 1/2 - 1/10 x 5/2 = 0. Rounded to binary64 first,
    1/10 and 1/2 x 5/2 no longer cancel and the triangle was exported."""
    from decimal import Decimal
    from fractions import Fraction

    T = Fraction if kind == "Fraction" else Decimal
    pts = ((T(0), T(0), T(0)), (T(1) / 2, T(1) / 10, T(0)), (T(5) / 2, T(1) / 2, T(0)))
    g = CadGeometry(pts, (GeometryEntity("triangle", (0, 1, 2)),), M, "obj")
    with pytest.raises(CadExportError, match="zero-area"):
        writer(g, tmp_path / "line")
    assert not (tmp_path / "line").exists()


@pytest.mark.parametrize("bad", ["NaN", "Infinity"])
def test_refuses_non_finite_decimal(tmp_path, bad):
    from decimal import Decimal

    pts = [tuple(Decimal(v) for v in p) for p in SQ]
    pts[2] = (Decimal(1), Decimal(bad), Decimal(0))
    g = CadGeometry(tuple(pts), (GeometryEntity("polygon", (0, 1, 2, 3)),), M, "obj")
    with pytest.raises(CadExportError, match="not finite"):
        write_stl(g, tmp_path / "face")
