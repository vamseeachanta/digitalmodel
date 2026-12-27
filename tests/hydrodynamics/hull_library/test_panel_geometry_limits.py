"""Exact areas, centroids, winding and edge ownership for small analytic meshes."""

from collections import Counter
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.hydrodynamics.bemrosetta.models.mesh_models import PanelMesh
from digitalmodel.hydrodynamics.hull_library import (
    decimation_gmsh as stl,
    decimation_vtk as vtk,
    mesh_refiner as refine,
    mesh_scaler as scale,
)
from digitalmodel.hydrodynamics.hull_library.coarsen_mesh import coarsen_mesh
from digitalmodel.hydrodynamics.hull_library.curvature_regions import (
    summarize_curvature_regions,
)
from digitalmodel.hydrodynamics.hull_library.curvature_screen import (
    _triangles_from_panels,
)
from digitalmodel.hydrodynamics.hull_library.decimation import decimate_mesh
from digitalmodel.hydrodynamics.hull_library.mesh_generator import HullMeshGenerator

from .test_catalog_additional import _profile
from .test_decimation import make_box_mesh
from .test_fail_open_4979_hl_medium import _signature


def grid(nx, ny, padding="quads"):
    v = np.array([[x, y, 0.0] for y in range(ny + 1) for x in range(nx + 1)])
    faces = []
    for y in range(ny):
        for x in range(nx):
            i = y * (nx + 1) + x
            q = [i, i + 1, i + nx + 2, i + nx + 1]
            if padding == "quads":
                faces.append(q)
            else:
                for tri in (q[:3], [q[0], *q[2:]]):
                    if padding is not None:
                        tri.append(-1 if padding == -1 else tri[-1])
                    faces.append(tri)
    return PanelMesh(v, np.array(faces, dtype=np.int32))


@pytest.mark.parametrize("padding", ["repeat", -1])
@pytest.mark.parametrize("n,target", [(2, 7), (3, 16)])
def test_qem_triangle_area(n, target, padding):
    result = decimate_mesh(grid(n, n, padding), target)
    assert result.total_area == pytest.approx(n**2)
    assert result.n_panels <= target


def test_collinear_merge():
    assert decimate_mesh(grid(3, 3), 8).total_area == pytest.approx(9)


def test_sharp_chine():
    from digitalmodel.hydrodynamics.hull_library._decimation_helpers import (
        merge_tris_to_quads,
    )

    vertices = np.vstack([np.zeros(3), np.eye(3)])
    faces = merge_tris_to_quads(np.array([[0, 1, 2], [1, 0, 3]]), vertices)
    assert PanelMesh(vertices, faces).total_area == pytest.approx(1)


def test_nonfinite_quadrics():
    mesh = grid(2, 2)
    mesh.vertices[0, 2] = np.nan
    with pytest.raises(ValueError):
        decimate_mesh(mesh, 3)


@pytest.mark.parametrize("padding", [-1, "repeat"])
def test_stl_split(padding):
    mesh = grid(1, 1, padding)
    tris = stl._quads_to_tris(mesh.panels)
    assert len(tris) == 2 and PanelMesh(mesh.vertices, tris).total_area == 1


def test_shared_stl_vertices(tmp_path):
    path = tmp_path / "square.stl"
    mesh = grid(1, 1, None)
    stl._write_binary_stl(path, mesh.vertices, mesh.panels)
    result = stl._read_binary_stl(path)
    assert (result.n_vertices, result.n_panels, result.total_area) == (4, 2, 1)


def test_vtk_centroid(monkeypatch):
    monkeypatch.setattr(vtk, "VTK_AVAILABLE", True)
    poly = SimpleNamespace(points=[[0, 0, 0], [1, 0, 0], [1, 1, 0]], faces=[3, 0, 1, 2])
    result = vtk.pyvista_to_panel_mesh(poly, "triangle")
    np.testing.assert_allclose(result.panel_centers[0], [2 / 3, 1 / 3, 0])


def test_native_centroid():
    result = decimate_mesh(grid(3, 3), 8)
    for face, center in zip(result.panels, result.panel_centers):
        real = np.unique(face[face >= 0])
        np.testing.assert_allclose(center, result.vertices[real].mean(axis=0))


def test_vtk_pentagon(monkeypatch):
    monkeypatch.setattr(vtk, "VTK_AVAILABLE", True)
    poly = SimpleNamespace(points=np.zeros((5, 3)), faces=[5, 0, 1, 2, 3, 4])
    with pytest.raises(ValueError):
        vtk.pyvista_to_panel_mesh(poly, "pentagon")


def test_concave_split():
    v = np.array([[0, 0, 0], [4, -1, 0], [3, 0, 0], [4, 1, 0]])
    tris = _triangles_from_panels(np.array([[0, 1, 2, 3]]), v, "shortest")
    mesh = PanelMesh(v, np.array(tris))
    assert mesh.total_area == 4 - 1
    assert np.all(mesh.normals[:, 2] > 0)


@pytest.mark.parametrize("bad", [{"a_saddle": -0.2}, {"valid_area_fraction": 80}])
def test_fraction_bounds(bad):
    assert "not evaluated" in _signature(**bad).saddle_warning()


@pytest.mark.parametrize("flag", [True, np.bool_(True)])
def test_reference_length(flag):
    with pytest.raises(ValueError):
        summarize_curvature_regions(
            [0, 5, 10],
            [0.01, -0.02, 0.03],
            [1, 2, 1],
            [True] * 3,
            lref=flag,
            end_fraction=0.2,
        )


@pytest.mark.parametrize("padding", [None, "repeat", -1])
def test_cluster_triangles(padding):
    result = coarsen_mesh(grid(2, 1, padding), 2, method="vertex_clustering")
    assert result.total_area == pytest.approx(2)


def cube():
    box = make_box_mesh(9, 9, 9)
    vertices, inverse = np.unique(box.vertices * 4, axis=0, return_inverse=True)
    return PanelMesh(vertices, inverse[box.panels])


def test_cluster_cube():
    result = coarsen_mesh(cube(), 96, method="vertex_clustering")
    edges = Counter()
    for panel in result.panels:
        p = list(dict.fromkeys(i for i in panel if i >= 0))
        edges.update(tuple(sorted(e)) for e in zip(p, p[1:] + p[:1]))
    assert set(edges.values()) == {2}
    assert result.total_area == pytest.approx(6 * 8**2)
    assert result.n_panels < 384


def test_cluster_metadata():
    source = cube()
    source.reference_point = [2, 2, 2]
    source.metadata = {
        "units": "m",
        "moonpool_index": list(range(384)),
        "moonpool_wall": [True] * 384,
    }
    result = coarsen_mesh(source, 96, method="vertex_clustering")
    assert result.reference_point == [2, 2, 2] and result.metadata["units"] == "m"
    assert (
        len(result.metadata["moonpool_index"])
        == len(result.metadata["moonpool_wall"])
        == result.n_panels
    )
    assert result.metadata["moonpool_index"] == sorted(
        set(result.metadata["moonpool_index"])
    )


def v_hull():
    profile = _profile()
    profile.length_bp = 20
    profile.beam = 8
    profile.stations[-1].x_position = 20
    for station in profile.stations:
        station.waterline_offsets = [(0, 0), (4, 4)]
    return HullMeshGenerator().generate(profile)


def test_v_hull_orientation():
    assert np.allclose(v_hull().normals, np.array([0, 1, -1]) / np.sqrt(2))


def test_inward_validation():
    mesh = v_hull()
    mesh.normals[:] = np.array([0, -1, 1]) / np.sqrt(2)
    assert not scale.validate_scaled_mesh(mesh, scale.ScaleDimensions(20, 8, 4))[
        "normals_consistent"
    ]


@pytest.mark.parametrize("symmetry,y,length", [("xy", 3, 8), ("y", -3, 4)])
def test_mirrored_dimensions(symmetry, y, length):
    mesh = grid(1, 1)
    mesh.vertices *= [4, y, 1]
    mesh.vertices[:, 2] = -2
    mesh.symmetry_plane = symmetry
    assert scale.validate_scaled_mesh(mesh, scale.ScaleDimensions(length, 6, 2))[
        "bounding_box_ok"
    ]


def thin_strip(padding):
    mesh = grid(1, 1, padding)
    mesh.vertices *= [4, 0.4, 1]
    mesh.vertices[:, 2] = -2
    return PanelMesh(mesh.vertices, mesh.panels)


@pytest.mark.parametrize("padding", [None, -1, "repeat"])
def test_triangle_children(padding):
    result = refine.refine_mesh(thin_strip(padding))
    assert result.n_panels == 8
    assert result.panel_areas == pytest.approx(np.full(8, 1.6 / 8))


@pytest.mark.parametrize("padding", [None, -1])
def test_triangle_quality(padding):
    mesh = thin_strip(padding)
    assert refine.compute_quality_metrics(mesh).min_aspect_ratio == pytest.approx(
        np.sqrt(101)
    )
    assert (
        scale.validate_scaled_mesh(mesh, scale.ScaleDimensions(4, 0.4, 2))[
            "high_aspect_panels"
        ]
        == 2
    )


def test_empty_validation():
    mesh = PanelMesh(thin_strip(None).vertices, np.empty((0, 4), int))
    result = scale.validate_scaled_mesh(mesh, scale.ScaleDimensions(4, 0.4, 2))
    assert not result["normals_consistent"] and not result["no_degenerate_panels"]


def test_empty_family():
    with pytest.raises(ValueError):
        refine.generate_mesh_family(
            PanelMesh(np.zeros((4, 3)), np.empty((0, 4), int)), [1]
        )


@pytest.mark.parametrize("bad", [True, np.bool_(True)])
def test_boolean_scales(bad):
    with pytest.raises((TypeError, ValueError)):
        scale.ScaleDimensions(bad, 2, 3)
    with pytest.raises((TypeError, ValueError)):
        scale.scale_mesh_uniform(grid(1, 1), bad)
    with pytest.raises((TypeError, ValueError)):
        scale.scale_mesh_parametric(grid(1, 1), bad, 2, 2)


@pytest.mark.parametrize("n", [2, 3, 4])
def test_flat_decimation_keeps_area(n):
    # A flat n x n grid keeps n**2 m2 at every target; grid(2, 2) -> 3 once kept 3 m2.
    for target in range(1, n * n):
        result = decimate_mesh(grid(n, n), target)
        assert result.total_area == pytest.approx(n**2), target


def test_vtk_mixed_collinear_triangle(monkeypatch):
    # Triangle (2, 1, 0) is collinear on y = 0; the -1 pad once read vertex 4.
    from digitalmodel.hydrodynamics.diffraction.geometry_quality import (
        GeometryQualityChecker,
    )

    monkeypatch.setattr(vtk, "VTK_AVAILABLE", True)
    points = [[0, 0, 0], [1, 0, 0], [2, 0, 0], [2, 1, 0], [1, 1, 0]]
    poly = SimpleNamespace(points=points, faces=[3, 2, 1, 0, 4, 1, 2, 3, 4])
    mesh = vtk.pyvista_to_panel_mesh(poly, "mixed")
    report = GeometryQualityChecker().generate_report("mixed", mesh.vertices, mesh.panels)
    assert report.degenerate_panel_count == 1
    assert report.overall_status == "FAIL"
    count, _ = GeometryQualityChecker.check_degenerate_panels(mesh.vertices, mesh.panels)
    assert count == 1
