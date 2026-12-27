"""Analytic geometry and mesh exchange regressions."""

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
