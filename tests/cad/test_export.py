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
    exact double area 1/2 x 1/2 - 1/10 x 5/2 = 0. With the inputs rounded to
    binary64 the terms no longer cancel when multiplied exactly (-2**-56), though
    binary64 multiplication 0.25 - 0.1 * 2.5 happens to round to 0; as stored in
    float32 the exact determinant is -2**-28, and the triangle was exported."""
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


# --- Follow-up to #6012 (the second reader, after merge) -----------------------


def _one(points, kind, indices):
    return CadGeometry(tuple(points), (GeometryEntity(kind, tuple(indices)),), M, "obj")


# Plane z = 1e6 + 1/128 + x + y over a 1/64 m square. Float32 spacing at 1e6 m is
# 2**(19 - 23) = 1/16 m, so the height offsets 1/128, 3/128, 5/128, 3/128 are
# stored as 0, 0, 1/16, 0 (5/128 > 1/32 rounds up; 3/128 < 1/32 rounds down).
BENT = tuple((i / 64, j / 64, 1e6 + 1 / 128 + (i + j) / 64) for i, j in ((0, 0), (1, 0), (1, 1), (0, 1)))


def _fan_normals(points):
    """Exact cross products of the fan (0,1,2), (0,2,3) on the stored vertices."""
    from fractions import Fraction

    from digitalmodel.cad.export import stored_point

    s = [[Fraction(c) for c in stored_point(p)] for p in points]

    def cross(a, b, c):
        u = [b[i] - a[i] for i in range(3)]
        v = [c[i] - a[i] for i in range(3)]
        return (u[1] * v[2] - u[2] * v[1], u[2] * v[0] - u[0] * v[2], u[0] * v[1] - u[1] * v[0])

    return s, cross(s[0], s[1], s[2]), cross(s[0], s[2], s[3])


def _angle_and_area_ratio(n1, n2, input_area):
    dot = sum(float(a * b) for a, b in zip(n1, n2))
    l1, l2 = (math.sqrt(float(sum(c * c for c in n))) for n in (n1, n2))
    return math.degrees(math.acos(dot / (l1 * l2))), (l1 + l2) / 2 / input_area


def test_flat_polygon_is_bent_by_float32_as_the_review_states():
    """Hand: stored fans (0,1,2), (0,2,3) have cross products (0,-4,1)/4096 and
    (-4,0,1)/4096: cos = 1/17, angle 86.63 deg; area sqrt(17)/4096 against the
    input's sqrt(3)/4096 m^2 (ratio 2.38). Derived here from the stored vertices."""
    from fractions import Fraction

    s, n1, n2 = _fan_normals(BENT)
    assert [z - 10**6 for _, _, z in s] == [0, 0, Fraction(1, 16), 0]
    assert n1 == (0, Fraction(-4, 4096), Fraction(1, 4096))
    assert n2 == (Fraction(-4, 4096), 0, Fraction(1, 4096))
    angle, ratio = _angle_and_area_ratio(n1, n2, math.sqrt(3) / 4096)
    assert angle == pytest.approx(math.degrees(math.acos(1 / 17)), abs=1e-9)  # 86.62771
    assert ratio == pytest.approx(math.sqrt(17 / 3), rel=1e-12)  # 2.380476


# Round 2, point 1. Heights z + (3 + 2x) u/8 lie on one plane. Float32 spacing
# at 8192 m is 2**(13 - 23) = u, so offsets u/8, 3u/8, 5u/8, 3u/8 are stored as
# 0, 0, u, 0 (5u/8 > u/2 rounds up; 3u/8 < u/2 rounds down). The diamond is
# 2 m long and u/2 = 2**-11 m wide, so the plane ratio and turn sum pass.
U, Z = 2**-10, 8192
DIAMOND = ((-1, 0, Z + U / 8), (0, -U / 4, Z + 3 * U / 8), (1, 0, Z + 5 * U / 8), (0, U / 4, Z + 3 * U / 8))


def test_narrow_diamond_is_folded_by_float32_as_the_review_states():
    """Hand, from the stored vertices: fan crosses (-2**-22, -+2**-10, 2**-11);
    dot = 2**-44 - 2**-20 + 2**-22, lengths sqrt(2**-44 + 2**-20 + 2**-22):
    angle 126.869892 deg. Input area 2 x 2**-11 / 2 = 2**-11 = 0.00048828 m^2;
    stored area sqrt(5 + 2**-22) x 2**-11 = 0.00109183 m^2, ratio 2.23607."""
    from fractions import Fraction

    s, n1, n2 = _fan_normals(DIAMOND)
    assert [z - Z for _, _, z in s] == [0, 0, Fraction(U), 0]
    assert n1 == (Fraction(-1, 2**22), Fraction(-1, 2**10), Fraction(1, 2**11))
    assert n2 == (Fraction(-1, 2**22), Fraction(1, 2**10), Fraction(1, 2**11))
    angle, ratio = _angle_and_area_ratio(n1, n2, 2**-11)
    assert angle == pytest.approx(126.869892, abs=5e-7)
    assert ratio == pytest.approx(math.sqrt(5), rel=1e-6)
    assert 2**-11 * ratio == pytest.approx(0.0010918301, abs=1e-10)


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
def test_refuses_narrow_polygon_that_float32_folds(tmp_path, writer):
    """Round 2, point 1: the plane and turn tests passed this diamond and both
    writers wrote two facets folded by 126.87 deg."""
    with pytest.raises(CadExportError, match="fold"):
        writer(_one(DIAMOND, "polygon", range(4)), tmp_path / "fold")
    assert not (tmp_path / "fold").exists()


def _ngon(n, off):
    a, b = math.radians(20), math.radians(47)
    pts = []
    for k in range(n):
        x, y, z = math.cos(2 * math.pi * k / n), math.sin(2 * math.pi * k / n), 0.0
        y, z = y * math.cos(a) - z * math.sin(a), y * math.sin(a) + z * math.cos(a)
        x, z = x * math.cos(b) + z * math.sin(b), -x * math.sin(b) + z * math.cos(b)
        pts.append((off + x, off + y, off + z))
    return pts


def test_fold_limit_keeps_tessellated_circle_near_site_origin(tmp_path):
    """Guard on the 0.02 rad fold limit: a 1 m 64-gon at 1 km folds by under
    0.015 rad as stored and is exported as 62 fan facets. At 10 km and this
    20 deg X tilt the maximum fold is 0.0689 rad, above the limit."""
    assert write_stl(_one(_ngon(64, 1e3), "polygon", range(64)), tmp_path / "c1")["facets"] == 62
    with pytest.raises(CadExportError, match="fold"):
        write_stl(_one(_ngon(64, 1e4), "polygon", range(64)), tmp_path / "c2")


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
def test_refuses_flat_polygon_that_float32_bends(tmp_path, writer):
    """Review point 1. Stored Newell normal (-2,-2,1)/2048, length 3/2048; vertex 1
    is (2/(2048*64)) / (3/2048) = 1/96 m off the plane through vertex 0. The stored
    polygon is sqrt(18)/64 = 0.0663 m across (vertex 0 to vertex 2), so the ratio
    is 0.157, far above the stored limit 1e-3. Main wrote both fans."""
    with pytest.raises(CadExportError, match="non-planar"):
        writer(_one(BENT, "polygon", (0, 1, 2, 3)), tmp_path / "bent")
    assert not (tmp_path / "bent").exists()


@pytest.mark.parametrize("off", [0.0, 1000.0])
def test_tilted_hexagon_is_still_exported_after_float32(tmp_path, off):
    """Guard on the stored planarity limit: a 1 m regular hexagon turned 20 deg
    about X then 47 deg about Y is off its plane by 1.49e-8 (origin) and 1.30e-5
    (1 km) of its size as float32; both are below 1e-3, so 4 fan facets."""
    a, b = math.radians(20), math.radians(47)
    pts = []
    for k in range(6):
        x, y, z = math.cos(math.pi * k / 3), math.sin(math.pi * k / 3), 0.0
        y, z = y * math.cos(a) - z * math.sin(a), y * math.sin(a) + z * math.cos(a)
        x, z = x * math.cos(b) + z * math.sin(b), -x * math.sin(b) + z * math.cos(b)
        pts.append((off + x, off + y, off + z))
    assert write_stl(_one(pts, "polygon", range(6)), tmp_path / "hex")["facets"] == 4


X_FRACTION = "fraction"
X_DECIMAL = "decimal"


def _midpoint_plus(kind):
    """Just above the binary32 midpoint 1 + 2**-24 between 1 and 1 + 2**-23."""
    from decimal import Decimal
    from fractions import Fraction

    if kind == X_FRACTION:
        return Fraction(1) + Fraction(1, 2**24) + Fraction(1, 2**54)
    return Decimal("1.00000005960464478")  # midpoint is 1.000000059604644775390625


@pytest.mark.parametrize("kind", [X_FRACTION, X_DECIMAL])
def test_exact_coordinate_is_rounded_once_to_float32(kind):
    """Review point 2. x exceeds 1 + 2**-24 by 2**-54 (Fraction) or ~4.6e-18
    (Decimal), both under half the binary64 step 2**-53 there, so float(x) is
    the midpoint itself and binary32 ties to even give 1. Rounded once, x is
    nearer 1 + 2**-23."""
    from fractions import Fraction

    from digitalmodel.cad.export import stored_point

    x = _midpoint_plus(kind)
    assert Fraction(x) > 1 + Fraction(1, 2**24) and float(x) == 1 + 2**-24
    assert stored_point((x, 0, 0)) == (1 + 2**-23, 0.0, 0.0)


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("kind", [X_FRACTION, X_DECIMAL])
def test_refuses_triangle_that_direct_float32_rounding_collapses(tmp_path, writer, kind):
    """Review point 2. Vertices 0 and 1 both round to 1 + 2**-23, so the stored
    triangle has zero area; main wrote x = 1 and 1.0000001192092896 (area 2**-24)."""
    pts = ((_midpoint_plus(kind), 0, 0), (1 + 2**-23, 0, 0), (1, 1, 0))
    with pytest.raises(CadExportError, match="zero-area"):
        writer(_one(pts, "triangle", (0, 1, 2)), tmp_path / "tri")
    assert not (tmp_path / "tri").exists()


@pytest.mark.parametrize("dtype", ["int64", "uint64", "int"])
def test_large_integer_is_rounded_once_to_float32(dtype):
    """n = 2**60 + 2**36 + 1. Binary32 step there is 2**37 (midpoint 2**60 + 2**36);
    binary64 step is 2**8, so float(n) is the midpoint and ties to even give 2**60.
    n is above the midpoint: direct rounding gives 2**60 + 2**37."""
    from digitalmodel.cad.export import stored_point

    n = 2**60 + 2**36 + 1
    if dtype != "int":
        np = pytest.importorskip("numpy")
        n = getattr(np, dtype)(n)
    assert float(n) == 2**60 + 2**36
    assert stored_point((n, 0, -n if dtype != "uint64" else 0))[0] == 2.0**60 + 2.0**37


def test_float32_overflow_edge_is_rounded_once():
    """The largest binary32 is 2**128 - 2**104; values from the midpoint
    2**128 - 2**103 up round to infinity (ties to even) and refuse the export."""
    from fractions import Fraction

    from digitalmodel.cad.export import stored_point

    edge = Fraction(2**128 - 2**103)
    assert stored_point((edge - Fraction(1, 2**60), 0, 0))[0] == 2.0**128 - 2.0**104
    with pytest.raises(CadExportError, match="does not fit a float32"):
        stored_point((edge, 0, 0))


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("kind, indices", [
    ("triangle", (0, 1, -1)),
    ("triangle", (0, 1, 4)),
    ("polygon", (0, 1, 2, -1)),
    ("triangle", (0, 1, 2.0)),
    ("triangle", (0, True, 2)),
])
def test_refuses_index_outside_the_point_list(tmp_path, writer, kind, indices):
    """Review point 3. Python reads -1 as the last point: main wrote the STL
    facet (0,0,0), (1,0,0), (0,0,7) with area |(1,0,0) x (0,0,7)|/2 = 3.5 m^2,
    and glTF remapped (0, 1, -1) to (1, 2, 0) with vertex 0 = (0, 7, 0). Index 4
    raised a bare IndexError; non-integer indices are refused too."""
    pts = ((0, 0, 0), (1, 0, 0), (0, 1, 0), (0, 0, 7))
    with pytest.raises(CadExportError, match="point index"):
        writer(_one(pts, kind, indices), tmp_path / "idx")
    assert not (tmp_path / "idx").exists()


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
def test_numpy_integer_indices_are_exported(tmp_path, writer):
    np = pytest.importorskip("numpy")
    g = _one(SQ, "polygon", tuple(np.int64(i) for i in (0, 1, 2, 3)))
    info = writer(g, tmp_path / "face")
    assert info.get("facets", info.get("triangles")) == 2


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("third, match", [
    ((0, 1), "three coordinates"),
    ((0, None, 0), "not a number"),
    ((0, float("nan"), 0), "not finite"),
    ("column", "three coordinates"),
    ("010", "not a sequence"),
    (b"010", "not a sequence"),
    (None, "not a sequence"),
    ((0, "1", 0), "not a number"),
    ((0, b"1", 0), "not a number"),
    ("numpy-text", "not a number"),
])
def test_refuses_malformed_triangle_coordinate(tmp_path, writer, third, match):
    """Review note. On main a standalone triangle with a short or None point
    raised struct.error; "column" drops Z from every point. Round 2, point 2:
    the text point "010" (and NumPy text) was read as (0, 1, 0) and both
    writers emitted a 0.5 m^2 triangle; b"010" iterates bytes, (48, 49, 48),
    area |(1,0,0) x (48,49,48)|/2 = |(0,-48,49)|/2 = sqrt(4705)/2 = 34.2965 m^2;
    a None point raised TypeError."""
    pts = [(0, 0, 0), (1, 0, 0), third]
    if third == "column":
        pts = [(0, 0), (1, 0), (0, 1)]
    if third == "numpy-text":
        np = pytest.importorskip("numpy")
        pts[2] = np.array(["0", "1", "0"])
    with pytest.raises(CadExportError, match=match):
        writer(_one(pts, "triangle", (0, 1, 2)), tmp_path / "tri")
    assert not (tmp_path / "tri").exists()


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
def test_numpy_int32_point_rows_are_exported(tmp_path, writer):
    """Hand: int32 rows (0,0,0), (1,0,0), (0,1,0) are one 0.5 m^2 triangle."""
    np = pytest.importorskip("numpy")
    pts = tuple(np.array(p, dtype=np.int32) for p in ((0, 0, 0), (1, 0, 0), (0, 1, 0)))
    info = writer(_one(pts, "triangle", range(3)), tmp_path / "tri")
    assert info.get("facets", info.get("triangles")) == 1


def _round3_third(name):
    np = pytest.importorskip("numpy")
    return {
        "np-0d-str": (0, np.array("1"), 0),
        "np-0d-bytes": (0, np.array(b"1"), 0),
        "complex-nan": (0, np.complex128(complex(1, float("nan"))), 0),
        "complex-real": (0, complex(1, 0), 0),
        "np-1d-coord": (0, np.array([1.0]), 0),
        "dict": {0: 0, 1: 1, 2: 0},
        "set": {0, 1, 2},
        "dict-keys": {0: 0, 1: 1, 2: 0}.keys(),
    }[name]


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("name, match", [
    ("np-0d-str", "not a number"),
    ("np-0d-bytes", "not a number"),
    ("complex-nan", "not real"),
    ("complex-real", "not real"),
    ("np-1d-coord", "not a number"),
    ("dict", "not a sequence"),
    ("set", "not a sequence"),
    ("dict-keys", "not a sequence"),
])
def test_refuses_round3_false_coordinates(tmp_path, writer, name, match):
    """Round 3. Before the fix: np.array("1") and np.array(b"1") passed the
    text check and float() parsed them to 1, so vertex 2 was (0,1,0) and both
    writers wrote one 0.5 m^2 triangle; complex(1, nan) was cast to 1 with a
    ComplexWarning, same 0.5 m^2 triangle; the dict {0:0, 1:1, 2:0} iterated
    its keys, vertex 2 = (0,1,2), area |(1,0,0) x (0,1,2)|/2 = |(0,-2,1)|/2 =
    sqrt(5)/2 = 1.118034 m^2. Each now refuses before any file is created."""
    third = _round3_third(name)
    with pytest.raises(CadExportError, match=match):
        writer(_one(((0, 0, 0), (1, 0, 0), third), "triangle", range(3)), tmp_path / "face")
    assert not (tmp_path / "face").exists()


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("kind", ["0d-float", "0d-int32", "float32-row", "list", "0d-object-fraction"])
def test_numeric_point_rows_still_export(tmp_path, writer, kind):
    """Round 3 guard: numeric rows and 0-d numeric arrays are unwrapped, not
    refused. Hand: (0,0,0), (1,0,0), (0,1,0) is one 0.5 m^2 triangle."""
    np = pytest.importorskip("numpy")
    from fractions import Fraction

    third = {
        "0d-float": (0, np.array(1.0), 0),
        "0d-int32": (0, np.array(1, dtype=np.int32), 0),
        "float32-row": np.array((0, 1, 0), dtype=np.float32),
        "list": [0, 1, 0],
        "0d-object-fraction": (0, np.array(Fraction(1), dtype=object), 0),
    }[kind]
    info = writer(_one(((0, 0, 0), (1, 0, 0), third), "triangle", range(3)), tmp_path / "face")
    assert info.get("facets", info.get("triangles")) == 1


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
def test_input_only_fold_names_the_input(tmp_path, writer):
    """Round 2 note: with h = 2**-30 every stored height rounds to 8192 (float32
    spacing there is 2**-10), so the fold is in the input only and the message
    shall not blame float32 storage."""
    h = 2**-30
    pts = ((-1, 0, 8192), (0, -h, 8192), (1, 0, 8192 + h), (0, h, 8192))
    with pytest.raises(CadExportError, match="fold") as err:
        writer(_one(pts, "polygon", range(4)), tmp_path / "fold")
    assert "as stored" not in str(err.value) and "input" in str(err.value)
    assert not (tmp_path / "fold").exists()


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("case", range(3))
def test_missing_numpy_coordinate(tmp_path, writer, case):
    """A masked (missing) NumPy coordinate is refused, not unwrapped.

    Hand: the hidden 7 in case 0 would give vertex (0,7,0), area 7/2 = 3.5 m^2;
    cases 1 and 2 would read the missing z as 0, vertex (0,1,0), area 0.5 m^2.
    """
    np = pytest.importorskip("numpy")
    third = [
        (0, np.ma.array(7.0, mask=True), 0),
        np.ma.array([0., 1., 7.], mask=[False, False, True]),
        (0, 1, np.ma.masked),
    ][case]
    g = _one(((0, 0, 0), (1, 0, 0), third), "triangle", range(3))
    path = tmp_path / "face"
    with pytest.raises(CadExportError, match="missing"):
        writer(g, path)
    assert not path.exists()


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("case", range(3))
def test_unmasked_numpy_coordinate_is_exported(tmp_path, writer, case):
    """Hand: an unmasked masked-array value is ordinary; (0,0,0), (1,0,0),
    (0,1,0) is one triangle of area 1/2 m^2."""
    np = pytest.importorskip("numpy")
    third = [
        (0, np.ma.array(1.0, mask=False), 0),
        np.ma.array([0., 1., 0.], mask=[False, False, False]),
        np.ma.array(np.array([0, 1, 0], dtype=np.int32)),
    ][case]
    info = writer(_one(((0, 0, 0), (1, 0, 0), third), "triangle", range(3)), tmp_path / "f")
    assert info.get("facets", info.get("triangles")) == 1


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("case", ["index", "ns", "ps"])
def test_temporal_input(tmp_path, writer, case):
    """A NumPy duration is not an index and a timestamp is not a length.

    np.timedelta64 is registered as numbers.Integral and int() gives its
    count, so (0, 1, timedelta64(2, "ns")) selected vertex 2; datetime64
    .item() gives an integer count for units finer than microseconds, so
    1 ns (= 1000 ps) after the epoch became Y = 1 or 1000 m.
    """
    np = pytest.importorskip("numpy")
    y, i = 1, 2
    if case == "index":
        i = np.timedelta64(2, "ns")
    else:
        y = np.datetime64(1, "ns") if case == "ns" else np.datetime64(1000, "ps")
    g = _one(((0, 0, 0), (1, 0, 0), (0, y, 0)), "triangle", (0, 1, i))
    path = tmp_path / "face"
    with pytest.raises(CadExportError):
        writer(g, path)
    assert not path.exists()


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("case", ["td_coord", "array_ns", "obj_dt", "row_dt"])
def test_temporal_coordinate_forms(tmp_path, writer, case):
    """Durations and timestamps refuse in every wrapping: a timedelta64
    coordinate, a 0-d datetime64 array, a 0-d object array holding one, and
    a datetime64 row."""
    np = pytest.importorskip("numpy")
    y = {
        "td_coord": np.timedelta64(1, "ns"),
        "array_ns": np.array(np.datetime64(1, "ns")),
        "obj_dt": np.array(np.datetime64(1, "ns"), dtype=object),
        "row_dt": None,
    }[case]
    if case == "row_dt":
        pts = ((0, 0, 0), (1, 0, 0), np.array([0, 1, 0], dtype="datetime64[ns]"))
    else:
        pts = ((0, 0, 0), (1, 0, 0), (0, y, 0))
    g = _one(pts, "triangle", (0, 1, 2))
    path = tmp_path / "face"
    with pytest.raises(CadExportError):
        writer(g, path)
    assert not path.exists()


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("case", ["int32_index", "float_array", "obj_fraction", "int32_row"])
def test_temporal_controls_still_export(tmp_path, writer, case):
    """Numeric controls keep giving one 0.5 m^2 triangle."""
    from fractions import Fraction
    np = pytest.importorskip("numpy")
    i, pts = 2, ((0, 0, 0), (1, 0, 0), (0, 1, 0))
    if case == "int32_index":
        i = np.int32(2)
    elif case == "float_array":
        pts = ((0, 0, 0), (1, 0, 0), (0, np.array(1.0), 0))
    elif case == "obj_fraction":
        pts = ((0, 0, 0), (1, 0, 0), (0, np.array(Fraction(1), dtype=object), 0))
    else:
        pts = ((0, 0, 0), (1, 0, 0), np.array([0, 1, 0], dtype=np.int32))
    g = _one(pts, "triangle", (0, 1, i))
    path = tmp_path / ("face.stl" if writer is write_stl else "face.gltf")
    info = writer(g, path)
    assert path.exists()
    if writer is write_stl:
        assert info["facets"] == 1
        v = struct.unpack("<9f", path.read_bytes()[96:132])
        a, b, c = v[0:3], v[3:6], v[6:9]
        u = [b[k] - a[k] for k in range(3)]
        w = [c[k] - a[k] for k in range(3)]
        cr = (u[1] * w[2] - u[2] * w[1], u[2] * w[0] - u[0] * w[2], u[0] * w[1] - u[1] * w[0])
        assert math.hypot(*cr) / 2 == 0.5  # |(1,0,0) x (0,1,0)| / 2


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("case", ["nat", "missing_column"])
def test_temporal_nat_and_missing_column(tmp_path, writer, case):
    """NaT (not-a-time) and a row with a missing column both refuse."""
    np = pytest.importorskip("numpy")
    last = (0, np.datetime64("NaT", "ns"), 0) if case == "nat" else (0, np.timedelta64(1, "ns"))
    g = _one(((0, 0, 0), (1, 0, 0), last), "triangle", (0, 1, 2))
    path = tmp_path / "face"
    with pytest.raises(CadExportError):
        writer(g, path)
    assert not path.exists()


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
def test_equal_x_coordinates(tmp_path, writer):
    """Round 6: an mpmath real equal to a Fraction is not a different point.

    Both X values are exactly 1 + 2**-24 + 2**-54 (55-bit numerator over 2**54,
    exact at 64-bit precision). float() of the mpf drops 2**-54 and leaves the
    binary32 midpoint 1 + 2**-24, which ties to 1; the Fraction rounds directly
    to 1 + 2**-23, so the stored triangle had area 2**-23 / 2 = 5.96e-8 m**2.
    The mpf cannot be held exactly in binary64, so it is refused.
    """
    from fractions import Fraction
    mp = pytest.importorskip("mpmath")

    q = Fraction(2**54 + 2**30 + 1, 2**54)
    with mp.workprec(64):
        x = mp.mpf(q.numerator) / q.denominator
        assert x * q.denominator == q.numerator
        g = _one(((x, 0, 0), (q, 0, 0), (1, 1, 0)), "triangle", range(3))
        path = tmp_path / "face"
        with pytest.raises(CadExportError):
            writer(g, path)
        assert not path.exists()


def _other_real(case):
    np = pytest.importorskip("numpy")
    mp = pytest.importorskip("mpmath")
    if case == "mpf_inexact":
        with mp.workprec(64):
            return mp.mpf(1) + mp.mpf(2) ** -60
    if case == "mpf_nan":
        return mp.nan
    if case == "longdouble_inexact":
        if np.finfo(np.longdouble).nmant <= 52:
            pytest.skip("longdouble is binary64 here")
        return np.longdouble(1) + np.longdouble(2) ** -60
    if case == "mpf_exact":
        return mp.mpf(1)
    if case == "longdouble_exact":
        return np.longdouble(1)
    return np.float32(1)


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("case", ["mpf_inexact", "mpf_nan", "longdouble_inexact"])
def test_refuses_real_not_exact_in_binary64(tmp_path, writer, case):
    """A real whose float() would lose bits (or is NaN) refuses the export."""
    y = _other_real(case)
    g = _one(((0, 0, 0), (1, 0, 0), (0, y, 0)), "triangle", range(3))
    path = tmp_path / "face"
    with pytest.raises(CadExportError):
        writer(g, path)
    assert not path.exists()


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("case", ["mpf_exact", "longdouble_exact", "float32"])
def test_real_exact_in_binary64_exports(tmp_path, writer, case):
    """Controls: Y = 1 held exactly gives one 0.5 m**2 triangle."""
    y = _other_real(case)
    g = _one(((0, 0, 0), (1, 0, 0), (0, y, 0)), "triangle", range(3))
    path = tmp_path / ("face.stl" if writer is write_stl else "face.gltf")
    info = writer(g, path)
    assert path.exists()
    if writer is write_stl:
        assert info["facets"] == 1
        assert struct.unpack("<9f", path.read_bytes()[96:132]) == (0, 0, 0, 1, 0, 0, 0, 1, 0)


# After-merge read of #6012, point 1: a straight vertex next to the fan start.
# 2 x 1 m rectangle with a straight vertex at (1, 0). Fan triangles by hand
# (double areas, z of the cross product): from point 0, (0,1,2) = 1*0 - 0*2 = 0,
# (0,2,3) = 2*1 - 0*2 = 2, (0,3,4) = 2*1 - 1*0 = 2; from point 1, 1 + 2 + 1.
# Area 2 m^2 from every start; 2 facets when the start is either
# endpoint of the straight run, else 3.
RECT_T = ((0.0, 0.0, 0.0), (1.0, 0.0, 0.0), (2.0, 0.0, 0.0), (2.0, 1.0, 0.0), (0.0, 1.0, 0.0))


def _stl_area_and_normals(raw):
    count = struct.unpack_from("<I", raw, 80)[0]
    total, normals = 0.0, set()
    for f in range(count):
        v = [struct.unpack_from("<3f", raw, 84 + 50 * f + 12 * (j + 1)) for j in range(3)]
        u, w = [v[1][i] - v[0][i] for i in range(3)], [v[2][i] - v[0][i] for i in range(3)]
        total += 0.5 * (u[0] * w[1] - u[1] * w[0])
        normals.add(struct.unpack_from("<3f", raw, 84 + 50 * f))
    return count, total, normals


@pytest.mark.parametrize("order, facets", [
    ((0, 1, 2, 3, 4), 2), ((0, 1, 2, 3, 4, 0), 2), ((1, 2, 3, 4, 0), 3),
    ((2, 3, 4, 0, 1), 2), ((3, 4, 0, 1, 2), 3), ((4, 0, 1, 2, 3), 3)])
def test_straight_vertex_next_to_fan_start_is_exported(tmp_path, order, facets):
    g = CadGeometry(RECT_T, (GeometryEntity("polygon", order),), M, "obj")
    info = write_stl(g, tmp_path / "r.stl")
    assert info == {"facets": facets, "bytes": 84 + 50 * facets, "skipped_entities": 0, "units": "m"}
    count, total, normals = _stl_area_and_normals((tmp_path / "r.stl").read_bytes())
    assert (count, total, normals) == (facets, 2.0, {(0.0, 0.0, 1.0)})
    gl = write_gltf(g, tmp_path / "r")
    assert gl["triangles"] == facets
    # Unused points are not written: 4 vertices (48 B) + 6 indices (24 B) = 72 B,
    # or 5 vertices (60 B) + 9 indices (36 B) = 96 B.
    assert gl["bytes"] == {2: 72, 3: 96}[facets]


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
def test_hexagon_with_two_straight_vertices_is_exported(tmp_path, writer):
    """2 x 2 m square with straight vertices (1, 0) and (2, 1). From (0, 0):
    (0,1,2) is a segment; (0,2,3) = 2*1 - 0*2 = 2, (0,3,4) = 2*2 - 1*2 = 2,
    (0,4,5) = 2*2 - 2*0 = 4: double area 8, so 4 m^2 in 3 facets."""
    pts = ((0.0, 0, 0), (1.0, 0, 0), (2.0, 0, 0), (2.0, 1, 0), (2.0, 2, 0), (0.0, 2, 0))
    g = CadGeometry(pts, (GeometryEntity("polygon", (0, 1, 2, 3, 4, 5)),), M, "obj")
    info = writer(g, tmp_path / "h")
    assert info.get("facets", info.get("triangles")) == 3
    if writer is write_stl:
        assert _stl_area_and_normals((tmp_path / "h").read_bytes())[:2] == (3, 4.0)


@pytest.mark.parametrize("dtype", ["int64", "uint8", "float32"])
def test_numpy_rectangle_with_straight_vertex_is_exported(tmp_path, dtype):
    np = pytest.importorskip("numpy")
    pts = tuple(tuple(np.array(p, dtype=dtype)) for p in RECT_T)
    order = tuple(np.array((0, 1, 2, 3, 4), dtype="int64"))
    g = CadGeometry(pts, (GeometryEntity("polygon", order),), M, "obj")
    assert write_stl(g, tmp_path / "r.stl")["facets"] == 2
    assert _stl_area_and_normals((tmp_path / "r.stl").read_bytes())[1] == 2.0


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("bad", [float("nan"), None, "missing"])
def test_straight_vertex_polygon_still_refuses_bad_coordinates(tmp_path, writer, bad):
    pts = [list(p) for p in RECT_T]
    if bad == "missing":
        pts = [p[:2] for p in pts]
        match = "three coordinates"
    else:
        pts[1][1] = bad  # on the straight vertex itself
        match = "not finite" if bad is not None else "not a number"
    g = CadGeometry(tuple(map(tuple, pts)), (GeometryEntity("polygon", (0, 1, 2, 3, 4)),), M, "obj")
    with pytest.raises(CadExportError, match=match):
        writer(g, tmp_path / "r")
    assert not (tmp_path / "r").exists()


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
def test_refuses_straight_vertex_that_float32_bends(tmp_path, writer):
    """Exact input points (0,0), (3,5), (7, 35/3) on y = 5x/3, then (7,14), (0,14).
    35/3 = 11 + 2/3; the float32 step in [8, 16) is 2**-20 and (2/3) * 2**20 =
    699050.67 rounds up to 699051, so the stored y is 35/3 + 2**-20/3. Stored
    fan triangle (0,1,2): 3 * y - 5 * 7 = 2**-20 > 0 (convex as stored), so the
    skipped segment would have area once written: refused."""
    from fractions import Fraction

    pts = ((0, 0, 0), (3, 5, 0), (7, Fraction(35, 3), 0), (7, 14, 0), (0, 14, 0))
    g = CadGeometry(pts, (GeometryEntity("polygon", (0, 1, 2, 3, 4)),), M, "obj")
    with pytest.raises(CadExportError, match="not straight after float32"):
        writer(g, tmp_path / "b")


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("case", ["true", "false", "array"])
def test_boolean_is_not_a_coordinate(tmp_path, writer, case):
    """Reading flags as 1 or 0 would create a unit right triangle of area 0.5 m²."""
    third = (False, 1, 0) if case == "false" else (0, True, 0)
    if case == "array":
        third = (0, pytest.importorskip("numpy").array(True), 0)
    face = _one(((0, 0, 0), (1, 0, 0), third), "triangle", range(3))
    with pytest.raises(CadExportError, match="coordinate"):
        writer(face, tmp_path / "face")
    assert not (tmp_path / "face").exists()


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("indices", [None, b"\x00\x01\x02", {0, 1, 2}, {0: 2, 1: 1, 2: 0}, (0, 1, 2, 3)])
def test_triangle_requires_three_ordered_indices(tmp_path, writer, indices):
    """Byte values and unordered keys can invent a face. Four corners give two facets."""
    face = CadGeometry(SQ, (GeometryEntity("triangle", indices),), M, "obj")
    with pytest.raises(CadExportError, match="indices"):
        writer(face, tmp_path / "face")
    assert not (tmp_path / "face").exists()


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
@pytest.mark.parametrize("case", ["overflow", "underflow", "short_edges", "huge_index", "huge_point"])
def test_extreme_face_inputs_raise_export_error(tmp_path, writer, case):
    """A square of side 1e-200 m collapses in float32. So do consecutive short edges."""
    tiny = 1e-200
    kind = "polygon"
    if case == "short_edges":
        pts = ((0, 0, 0), (tiny, 0, 0), (2 * tiny, 0, 0), *SQ[1:])
    elif case in ("huge_index", "huge_point"):
        kind = "triangle"
        pts = SQ[:3] if case == "huge_index" else (*SQ[:2], (0, 10**5000, 0))
    else:
        side = 10**400 if case == "overflow" else tiny
        pts = tuple((x * side, y * side, z) for x, y, z in SQ)
    indices = (0, 1, 10**5000) if case == "huge_index" else range(len(pts))
    with pytest.raises(CadExportError):
        writer(_one(pts, kind, indices), tmp_path / "face")
    assert not (tmp_path / "face").exists()


@pytest.mark.parametrize("writer", [write_stl, write_gltf])
def test_refuse_distorted_float32_width(tmp_path, writer):
    # 40 mm becomes 31.25 mm at this easting, reducing area by 21.875%.
    points = ((500000, 0, 0), (500000.04, 0, 0), (500000, 1, 0))
    geometry = CadGeometry(points, (GeometryEntity("triangle", (0, 1, 2)),), M, "dxf")
    with pytest.raises(CadExportError, match="distort"):
        writer(geometry, tmp_path / "face")


@pytest.mark.parametrize("count,radius,x", [(64, 0.1, 500), (360, 0.5, 100)])
def test_polygon_fidelity_uses_boundary_and_total_area(tmp_path, count, radius, x):
    # Regular n-gon area from n equal isosceles triangles about the centre.
    step = math.tau / count
    points = [(x + radius * math.cos(i * step), radius * math.sin(i * step), 0)
              for i in range(count)]
    path = tmp_path / "disc.stl"
    result = write_stl(_one(points, "polygon", range(count)), path)
    assert result["facets"] == count - 2
    data = path.read_bytes()
    area = 0.0
    for i in range(count - 2):
        ax, ay, _, bx, by, _, cx, cy, _ = struct.unpack_from("<9f", data, 96 + 50 * i)
        area += ((bx - ax) * (cy - ay) - (by - ay) * (cx - ax)) / 2
    assert area == pytest.approx(count * radius**2 * math.sin(step) / 2, rel=0.0001)


@pytest.mark.parametrize("points", [
    # A 40 mm boundary edge becomes 31.25 mm. Trapezoid area changes by 0.84%.
    [(500000, 0, 0), (500000.04, 0, 0), (500001, 1, 0), (500000, 1, 0)],
    # Shear keeps each edge within 1%, but the parallelogram loses 21.875% of its area.
    [(500000, 0, 0), (500000.04, 1, 0), (500000.04, 2, 0), (500000, 1, 0)],
])
def test_polygon_refuses_distorted_boundary_or_area(tmp_path, points):
    with pytest.raises(CadExportError, match="distort"):
        write_stl(_one(points, "polygon", range(4)), tmp_path / "face.stl")
