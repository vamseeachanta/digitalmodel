"""Analytic geometry and mesh exchange regressions."""

from pathlib import Path

import numpy as np
import pytest
from click.testing import CliRunner

from digitalmodel.hydrodynamics.bemrosetta.cli import cli
from digitalmodel.hydrodynamics.bemrosetta.core.exceptions import MeshError
from digitalmodel.hydrodynamics.bemrosetta.mesh import (
    DATHandler,
    GDFHandler,
    STLHandler,
    convert_mesh,
)
from digitalmodel.hydrodynamics.bemrosetta.models import PanelMesh


def square():
    return PanelMesh(
        np.array([[0.0, 0, 0], [1, 0, 0], [1, 1, 0], [0, 1, 0]]),
        np.array([[0, 1, 2, 3]]),
    )


def tetrahedron():
    vertices = np.vstack([np.zeros(3), np.eye(3)])
    return PanelMesh(vertices, np.array([[0, 2, 1], [0, 1, 3], [0, 3, 2], [1, 2, 3]]))


def test_watertight(tmp_path):
    path = tmp_path / "case.gdf"
    args = ["validate-mesh", str(path), "--check-watertight"]
    GDFHandler().write(tetrahedron(), path)
    assert CliRunner().invoke(cli, args).exit_code == 0
    GDFHandler().write(square(), path)
    result = CliRunner().invoke(cli, args)
    assert result.exit_code == 1 and "4 open edges" in result.output


@pytest.mark.parametrize("ext,handler", [("stl", STLHandler()), ("dat", DATHandler())])
def test_quarter_box(tmp_path, ext, handler):
    vertices = np.vstack([square().vertices, square().vertices - [0, 0, 1]])
    mesh = PanelMesh(
        vertices,
        np.array([[4, 7, 6, 5], [1, 5, 6, 2], [2, 6, 7, 3]]),
        symmetry_plane="xy",
    )
    path = GDFHandler().write(mesh, tmp_path / "box.gdf")
    full = handler.read(convert_mesh(path, tmp_path / f"box.{ext}"))
    assert full.total_area == 2 * 2 + 4 * 2 * 1
    assert handler.validate_mesh(full).is_valid


def test_gdf_units(tmp_path):
    mesh = square()
    mesh.scale(10)
    path = GDFHandler().write(mesh, tmp_path / "feet.gdf")
    path.write_text(path.read_text().replace("1.0  9.81", "10  32.174"))
    original = GDFHandler().read(path)
    GDFHandler().write(original, path)
    assert list(map(float, path.read_text().splitlines()[1].split())) == [10, 32.174]
    assert original.total_area * 0.3048**2 == pytest.approx(9.290304)


def test_watertight_flag_requires_a_boolean():
    handler = GDFHandler()
    mesh = tetrahedron()
    for bad in (None, np.nan, np.ma.masked, np.int32(1), np.bool_(False),
                np.timedelta64(1, "s"), np.datetime64("2020-01-01"), 1j, "False"):
        with pytest.raises(TypeError, match="check_watertight"):
            handler.validate_mesh(mesh, check_watertight=bad)


def test_moonpool_with_damping_lid():
    path = (
        Path(__file__).resolve().parents[3]
        / "docs/domains/orcawave/L00_validation_wamit/2.9"
        / "Wamit v7.3 files/with damping lid/test02a.gdf"
    )
    handler = GDFHandler()
    mesh = handler.read(path)
    report = handler.validate_mesh(mesh)
    assert report.is_valid, report.errors
    # Different edge subdivisions at the rim leave the volume unverified.
    assert any("orientation not established" in w for w in report.warnings)
    assert not handler.validate_mesh(mesh, check_watertight=True).is_valid


def test_inward_component():
    tet = tetrahedron()
    both = PanelMesh(
        np.vstack([2 * tet.vertices, tet.vertices + 4]),
        np.vstack([tet.panels, tet.panels[:, ::-1] + 4]),
    )
    report = GDFHandler().validate_mesh(both)
    assert not report.is_valid and not report.has_consistent_normals


@pytest.mark.parametrize("binary", [False, True])
def test_triangle(tmp_path, binary):
    tri = PanelMesh(
        np.array([[0.0, 0, 0], [20, 0, 0], [0, 1, 0]]), np.array([[0, 1, 2]])
    )
    gdf = GDFHandler()
    loaded = gdf.read(gdf.write(tri, tmp_path / "tri.gdf"))
    assert gdf.validate_mesh(loaded).aspect_ratio_max == pytest.approx(np.sqrt(401))
    assert loaded.panel_centers[0] == pytest.approx([20 / 3, 1 / 3, 0])
    stl = STLHandler()
    assert list(
        stl.read(stl.write(loaded, tmp_path / "tri.stl", binary)).panel_areas
    ) == [10]


@pytest.mark.parametrize(
    "field,value", [("normals", 0), ("normals", np.nan), ("panel_areas", np.nan)]
)
def test_metrics(field, value):
    mesh = tetrahedron()
    assert mesh.total_area == pytest.approx((3 + np.sqrt(3)) / 2)
    getattr(mesh, field)[0] = value
    assert not GDFHandler().validate_mesh(mesh).is_valid


def test_fortran_coordinates(tmp_path):
    path = tmp_path / "mesh.dat"
    path.write_text(
        "*********\nCOOR\n1 1 0 0 0\n1 2 1.0D+01 0 0\n1 3 0 2d0 0\n"
        "END\n1 TPPL 1(1)(1)(2)(3)\n"
    )
    assert DATHandler().read(path).total_area == 10
    path.write_text(path.read_text().replace("D+", "X+"))
    with pytest.raises(MeshError):
        DATHandler().read(path)


@pytest.mark.parametrize("binary", [False, True])
def test_stl_count(tmp_path, binary):
    path = STLHandler().write(square(), tmp_path / "square.stl", binary)
    if binary:
        data = path.read_bytes()
        path.write_bytes(data[:80] + (1).to_bytes(4, "little") + data[84:])
    else:
        path.write_text(path.read_text().rsplit("endfacet", 1)[0])
    with pytest.raises(MeshError):
        STLHandler().read(path)


def test_nemoh(tmp_path):
    # Nemoh input-output tables 4 and 6, coarse geometry and solver mesh.
    dat = DATHandler()
    path = dat.write(square(), tmp_path / "square.dat")
    lines = path.read_text().splitlines()
    assert lines[0].split() == ["2", "0"]
    assert [int(row.split()[0]) for row in lines[1:5]] == [1, 2, 3, 4]
    assert dat.read(path).total_area == 1
    path.write_text("4\n1\n0 0 0\n1 0 0\n1 1 0\n0 1 0\n1 2 3 4\n")
    assert dat.read(path).total_area == 1


def test_trapezoid():
    mesh = PanelMesh(
        np.array([[0.0, 0, 0], [4, 0, 0], [1, 2, 0], [0, 2, 0]]),
        np.array([[0, 1, 2, 3]]),
    )
    # Areas 4 and 1, centroids (5/3,2/3) and (1/3,4/3).
    assert mesh.panel_centers[0] == pytest.approx([1.4, 0.8, 0])


def test_dat_triangle_preserves_quality_and_facets(tmp_path):
    mesh = PanelMesh(
        np.array([[0, 0, 0], [20, 0, 0], [0, 1, 0]], dtype=np.int32),
        np.array([[0, 1, 2]], dtype=np.int32),
    )
    dat, stl = DATHandler(), STLHandler()
    loaded = dat.read(dat.write(mesh, tmp_path / "tri.dat"))
    # Longest edge sqrt(20**2 + 1**2), shortest edge 1, base times height / 2.
    assert dat.validate_mesh(loaded).aspect_ratio_max == pytest.approx(np.sqrt(401))
    assert list(stl.read(stl.write(loaded, tmp_path / "tri.stl")).panel_areas) == [10]


def test_dat_tetrahedron_stays_closed(tmp_path):
    dat = DATHandler()
    mesh = dat.read(dat.write(tetrahedron(), tmp_path / "tet.dat"))
    assert dat.validate_mesh(mesh, check_watertight=True).is_valid


def test_distant_inward_body_uses_own_extent():
    tet = tetrahedron()
    mesh = PanelMesh(
        np.vstack([2 * tet.vertices, 0.5 * tet.vertices + [300, 0, 0]]),
        np.vstack([tet.panels, tet.panels[:, ::-1] + 4]).astype(np.int32),
    )
    report = GDFHandler().validate_mesh(mesh, check_watertight=True)
    assert not report.is_valid and not report.has_consistent_normals
    assert any(f"{-0.5**3 / 6:.6g}" in error for error in report.errors)


def test_reflected_warped_panel_keeps_diagonal(tmp_path):
    mesh = PanelMesh(
        np.array([[0, 0, 0], [3, 0, 0], [1, 1, -0.5], [0, 1, 0]]),
        np.array([[0, 1, 2, 3]], dtype=np.int32),
        symmetry_plane="x",
    )
    path = GDFHandler().write(mesh, tmp_path / "warped.gdf")
    full = STLHandler().read(convert_mesh(path, tmp_path / "warped.stl"))
    # The two cross products have lengths 3 sqrt(5)/2 and sqrt(5)/2.
    assert full.total_area == pytest.approx(2 * np.sqrt(5))
    assert full.panel_areas[2:] == pytest.approx(full.panel_areas[1::-1])
    assert np.all(full.normals[:, 2] > 0)


@pytest.mark.parametrize("field", ["vertices", "panels", "normals", "panel_areas"])
def test_mesh_rejects_hidden_values(field):
    mesh = tetrahedron()
    data = np.ma.array(getattr(mesh, field), mask=False)
    data.mask[..., 0] = True
    setattr(mesh, field, data)
    report = GDFHandler().validate_mesh(mesh)
    assert not report.is_valid and report.quality_score == 0


@pytest.mark.parametrize("point", ["NaN 0 0", "0 0 0 bad"])
def test_bad_dat_coordinate(tmp_path, point):
    path = tmp_path / "bad.dat"
    path.write_text(f"3 1\n{point}\n1 0 0\n0 1 0\n1 2 3 3\n")
    with pytest.raises(MeshError):
        DATHandler().read(path)


@pytest.mark.parametrize("ext,handler", [("dat", DATHandler()), ("stl", STLHandler())])
def test_imperial_gdf_to_metres(tmp_path, ext, handler):
    # WAMIT 7.5 §6.1 identifies feet by GRAV. NIST defines 1 ft = 0.3048 m.
    path = tmp_path / "feet.gdf"
    path.write_text("square\n10 32.174\n1 1\n1\n0 0 0\n10 0 0\n10 10 0\n0 10 0\n")
    output = tmp_path / f"full.{ext}"
    runner = CliRunner()
    result = runner.invoke(cli, ["convert-mesh", str(path), "-o", str(output)])
    assert result.exit_code == 0, result.output
    full = handler.read(output)
    assert full.vertices[:, :2].min(axis=0) == pytest.approx([-3.048, -3.048])
    assert full.vertices[:, :2].max(axis=0) == pytest.approx([3.048, 3.048])
    assert full.total_area == pytest.approx(37.161216)  # (2 × 10 × 0.3048)²
    result = runner.invoke(cli, ["validate-mesh", str(output)])
    assert result.exit_code == 0 and "Total Area: 37.16 m^2" in result.output

    # A direct write of a full mesh must scale once and leave the GDF intact.
    original = GDFHandler().read(path)
    original.symmetry_plane = None
    quarter = handler.read(handler.write(original, output))
    assert quarter.total_area == pytest.approx(9.290304)
    assert original.total_area == 100
    assert original.metadata == {"ulen": 10, "grav": 32.174}


@pytest.mark.parametrize("ext", ["dat", "stl"])
def test_unknown_gdf_units_preserve_output(tmp_path, ext):
    path = tmp_path / "unknown.gdf"
    path.write_text("unknown\n10 1\n0 0\n1\n0 0 0\n1 0 0\n1 1 0\n0 1 0\n")
    output = tmp_path / f"saved.{ext}"
    output.write_text("saved")
    with pytest.raises(MeshError, match="GRAV"):
        convert_mesh(path, output)
    assert output.read_text() == "saved"
    copy = convert_mesh(path, tmp_path / "copy.gdf")
    assert GDFHandler().read(copy).metadata == {"ulen": 10, "grav": 1}


def test_gdf_export_validates_metadata_and_geometry(tmp_path):
    path = GDFHandler().write(square(), tmp_path / "metres.gdf")
    output = tmp_path / "mesh.dat"
    mesh = GDFHandler().read(path)
    mesh.metadata.update(ulen=np.int32(10), grav=9.80665)
    assert DATHandler().read(DATHandler().write(mesh, output)).total_area == 1
    for key in ("grav", "ulen"):
        original = mesh.metadata[key]
        for bad in (True, np.bool_(True), np.nan, None, np.ma.masked, np.timedelta64(1, "s"),
                    np.datetime64("2020-01-01"), 1j, "bad", 0):
            mesh.metadata[key] = bad
            with pytest.raises(MeshError):
                DATHandler().write(mesh, output)
        mesh.metadata[key] = original
    mesh.vertices = np.ma.array(mesh.vertices, mask=False)
    mesh.vertices.mask[:, 1] = True
    with pytest.raises(MeshError):
        DATHandler().write(mesh, output)
