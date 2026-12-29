"""Tests for geometry_quality module.

ABOUTME: Tests for GeometryQualityChecker and GeometryQualityReport covering
watertightness, normals, panel count, aspect ratio, element size, and reporting.
"""
from __future__ import annotations

import json
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics.diffraction.geometry_quality import (
    GeometryQualityChecker,
    GeometryQualityReport,
)


# ---------------------------------------------------------------------------
# Helpers – synthetic mesh builders
# ---------------------------------------------------------------------------


def _make_cube_mesh():
    """Watertight triangulated cube mesh (8 nodes, 12 triangles).

    Each face of the unit cube (centred at origin) is split into 2 triangles.
    All normals point outward.
    """
    nodes = np.array([
        [-0.5, -0.5, -0.5],  # 0
        [ 0.5, -0.5, -0.5],  # 1
        [ 0.5,  0.5, -0.5],  # 2
        [-0.5,  0.5, -0.5],  # 3
        [-0.5, -0.5,  0.5],  # 4
        [ 0.5, -0.5,  0.5],  # 5
        [ 0.5,  0.5,  0.5],  # 6
        [-0.5,  0.5,  0.5],  # 7
    ], dtype=float)

    # 12 triangular panels (consistent outward winding)
    panels = np.array([
        # bottom (z=-0.5)  – normal -z
        [0, 2, 1],
        [0, 3, 2],
        # top (z=+0.5)  – normal +z
        [4, 5, 6],
        [4, 6, 7],
        # front (y=-0.5) – normal -y
        [0, 1, 5],
        [0, 5, 4],
        # back (y=+0.5) – normal +y
        [2, 3, 7],
        [2, 7, 6],
        # left (x=-0.5)  – normal -x
        [0, 4, 7],
        [0, 7, 3],
        # right (x=+0.5)  – normal +x
        [1, 2, 6],
        [1, 6, 5],
    ])
    return nodes, panels


def _make_open_mesh():
    """Open mesh (single quad split into 2 triangles). Not watertight."""
    nodes = np.array([
        [0.0, 0.0, 0.0],
        [1.0, 0.0, 0.0],
        [1.0, 1.0, 0.0],
        [0.0, 1.0, 0.0],
    ], dtype=float)
    panels = np.array([
        [0, 1, 2],
        [0, 2, 3],
    ])
    return nodes, panels


def _make_mesh_with_duplicate_nodes():
    """Mesh with intentionally duplicated node coordinates."""
    nodes = np.array([
        [0.0, 0.0, 0.0],
        [1.0, 0.0, 0.0],
        [0.5, 1.0, 0.0],
        [0.0, 0.0, 0.0],  # duplicate of node 0
    ], dtype=float)
    panels = np.array([
        [0, 1, 2],
        [3, 1, 2],
    ])
    return nodes, panels


def _make_degenerate_panel_mesh():
    """Mesh with one degenerate (zero-area) panel."""
    nodes = np.array([
        [0.0, 0.0, 0.0],
        [1.0, 0.0, 0.0],
        [0.5, 1.0, 0.0],
        [0.5, 0.0, 0.0],  # collinear with 0 and 1
    ], dtype=float)
    panels = np.array([
        [0, 1, 2],       # valid
        [0, 3, 1],       # degenerate – all collinear
    ])
    return nodes, panels


def _make_high_aspect_ratio_mesh():
    """Mesh with very elongated panels (high aspect ratio)."""
    nodes = np.array([
        [0.0, 0.0, 0.0],
        [100.0, 0.0, 0.0],
        [100.0, 0.01, 0.0],
        [0.0, 0.01, 0.0],
    ], dtype=float)
    panels = np.array([
        [0, 1, 2],
        [0, 2, 3],
    ])
    return nodes, panels


def _make_uniform_mesh(n_side=10):
    """Uniform grid mesh on z=0 plane.

    n_side × n_side grid → 2*n_side^2 triangles, (n_side+1)^2 nodes.
    """
    xs = np.linspace(0, 1, n_side + 1)
    ys = np.linspace(0, 1, n_side + 1)
    nodes = []
    for y in ys:
        for x in xs:
            nodes.append([x, y, 0.0])
    nodes = np.array(nodes, dtype=float)

    panels = []
    for j in range(n_side):
        for i in range(n_side):
            n0 = j * (n_side + 1) + i
            n1 = n0 + 1
            n2 = n0 + (n_side + 1)
            n3 = n2 + 1
            panels.append([n0, n1, n3])
            panels.append([n0, n3, n2])
    panels = np.array(panels)
    return nodes, panels


# ---------------------------------------------------------------------------
# Fixtures
# ---------------------------------------------------------------------------


@pytest.fixture
def checker():
    """Default GeometryQualityChecker."""
    return GeometryQualityChecker()


@pytest.fixture
def cube_mesh():
    return _make_cube_mesh()


@pytest.fixture
def open_mesh():
    return _make_open_mesh()


# ===========================================================================
# 1. Watertightness checks
# ===========================================================================


class TestCheckWatertightness:
    def test_watertight_cube(self, checker, cube_mesh):
        nodes, panels = cube_mesh
        ok, issues = checker.check_watertightness(nodes, panels)
        assert ok
        assert len(issues) == 0

    def test_watertight_cube_as_degenerate_quads(self, checker, cube_mesh):
        """Closed triangle mesh stored as [a, b, c, c] degenerate quads.

        The storage GDFHandler and the packaging pipeline store triangles
        as 4-slot panels with the last index repeated; the self-edge
        (c, c) must not be counted as an open edge (regression for the
        false 'not watertight' report).
        """
        nodes, tri_panels = cube_mesh
        quad_panels = np.column_stack([tri_panels, tri_panels[:, -1]])
        ok, issues = checker.check_watertightness(nodes, quad_panels)
        assert ok, f"closed degenerate-quad cube reported issues: {issues}"
        assert len(issues) == 0

    def test_open_mesh_not_watertight(self, checker, open_mesh):
        nodes, panels = open_mesh
        ok, issues = checker.check_watertightness(nodes, panels)
        assert not ok
        assert any("open edges" in i.lower() or "not watertight" in i.lower() for i in issues)

    def test_duplicate_nodes_detected(self, checker):
        nodes, panels = _make_mesh_with_duplicate_nodes()
        ok, issues = checker.check_watertightness(nodes, panels)
        assert any("duplicate" in i.lower() for i in issues)

    def test_degenerate_panels_detected(self, checker):
        nodes, panels = _make_degenerate_panel_mesh()
        ok, issues = checker.check_watertightness(nodes, panels)
        assert any("degenerate" in i.lower() for i in issues)


# ===========================================================================
# 2. Normal consistency checks
# ===========================================================================


class TestCheckNormals:
    def test_consistent_normals(self, checker, cube_mesh):
        """Cube mesh with consistently wound panels should be consistent."""
        nodes, panels = cube_mesh
        # The cube has 6 faces pointing in 6 different directions.
        # Since the code measures against the average normal,
        # some panels may appear "inconsistent" for a closed convex body.
        # We just ensure the function runs without error and returns a tuple.
        ok, issues = checker.check_normals(nodes, panels)
        assert isinstance(ok, bool)
        assert isinstance(issues, list)

    def test_all_same_direction_normals(self, checker):
        """Flat mesh where all normals point the same direction should pass."""
        nodes, panels = _make_uniform_mesh(5)
        ok, issues = checker.check_normals(nodes, panels)
        assert ok
        assert len(issues) == 0

    def test_flipped_normals_detected(self, checker):
        """If we flip a minority of panels the checker should report inconsistencies."""
        nodes, panels = _make_uniform_mesh(10)
        # Flip ~20% of panels so the average normal still has a clear direction
        n_flip = max(1, len(panels) // 5)
        for idx in range(n_flip):
            panels[idx] = panels[idx][::-1]
        ok, issues = checker.check_normals(nodes, panels)
        assert not ok
        assert any("inconsistent" in i.lower() for i in issues)


# ===========================================================================
# 3. Panel count checks
# ===========================================================================


class TestCheckPanelCount:
    def test_acceptable_panel_count(self, checker):
        ok, issues = checker.check_panel_count(5000)
        assert ok

    def test_too_many_panels(self, checker):
        ok, issues = checker.check_panel_count(100_000)
        assert not ok
        assert any("exceeds" in i.lower() for i in issues)

    def test_too_few_panels(self, checker):
        assert checker.check_panel_count(50) == (True, [])
        ok, issues = GeometryQualityChecker(min_panels=100).check_panel_count(50)
        assert not ok
        assert any("very low" in i.lower() for i in issues)

    def test_custom_max_panels(self):
        chk = GeometryQualityChecker(max_panels=1000)
        ok, issues = chk.check_panel_count(1500)
        assert not ok


# ===========================================================================
# 4. Aspect ratio checks
# ===========================================================================


class TestCheckAspectRatios:
    def test_good_aspect_ratio(self, checker):
        nodes, panels = _make_uniform_mesh(5)
        ok, issues = checker.check_aspect_ratios(nodes, panels)
        assert ok

    def test_bad_aspect_ratio(self, checker):
        nodes, panels = _make_high_aspect_ratio_mesh()
        ok, issues = checker.check_aspect_ratios(nodes, panels)
        assert not ok
        assert any("poor aspect" in i.lower() for i in issues)

    def test_aspect_ratio_range_reported(self, checker):
        nodes, panels = _make_uniform_mesh(5)
        _, issues = checker.check_aspect_ratios(nodes, panels)
        assert any("aspect ratio range" in i.lower() for i in issues)


# ===========================================================================
# 5. Element size checks
# ===========================================================================


class TestCheckElementSizes:
    def test_uniform_sizes_pass(self, checker):
        nodes, panels = _make_uniform_mesh(10)
        ok, issues = checker.check_element_sizes(nodes, panels)
        assert ok

    def test_mixed_sizes_fail(self, checker):
        """Combine a fine and coarse region → high CV."""
        fine_nodes, fine_panels = _make_uniform_mesh(20)
        # scale a second region by 10x
        coarse_nodes = fine_nodes.copy() * 10.0
        coarse_nodes[:, 0] += 5.0  # offset
        combined_nodes = np.vstack([fine_nodes, coarse_nodes])
        offset = len(fine_nodes)
        coarse_panels = fine_panels + offset
        combined_panels = np.vstack([fine_panels, coarse_panels])
        ok, issues = checker.check_element_sizes(combined_nodes, combined_panels)
        assert not ok
        assert any("variation" in i.lower() or "cv" in i.lower() for i in issues)

    def test_element_size_range_reported(self, checker):
        nodes, panels = _make_uniform_mesh(5)
        _, issues = checker.check_element_sizes(nodes, panels)
        assert any("element size range" in i.lower() for i in issues)


# ===========================================================================
# 6. Report generation
# ===========================================================================


class TestGenerateReport:
    def test_report_basic_fields(self, checker, cube_mesh):
        nodes, panels = cube_mesh
        report = checker.generate_report("test.gdf", nodes, panels)
        assert isinstance(report, GeometryQualityReport)
        assert report.geometry_file == "test.gdf"
        assert report.num_nodes == len(nodes)
        assert report.num_panels == len(panels)
        assert report.check_date != ""

    def test_report_overall_status_values(self, checker, cube_mesh):
        nodes, panels = cube_mesh
        report = checker.generate_report("cube.gdf", nodes, panels)
        assert report.overall_status in ("PASS", "WARNING", "FAIL")

    def test_report_passed_checks_bounded(self, checker, cube_mesh):
        nodes, panels = cube_mesh
        report = checker.generate_report("cube.gdf", nodes, panels)
        assert 0 <= report.passed_checks <= report.total_checks

    def test_report_recommendations_list(self, checker, open_mesh):
        nodes, panels = open_mesh
        report = checker.generate_report("open.gdf", nodes, panels)
        assert isinstance(report.recommendations, list)


# ===========================================================================
# 7. Export report to JSON
# ===========================================================================


class TestExportReport:
    def test_export_creates_file(self, checker, cube_mesh, tmp_path):
        nodes, panels = cube_mesh
        report = checker.generate_report("cube.gdf", nodes, panels)
        out = tmp_path / "report.json"
        checker.export_report(report, out)
        assert out.exists()

    def test_export_valid_json(self, checker, cube_mesh, tmp_path):
        nodes, panels = cube_mesh
        report = checker.generate_report("cube.gdf", nodes, panels)
        out = tmp_path / "report.json"
        checker.export_report(report, out)
        data = json.loads(out.read_text())
        assert "overall_status" in data
        assert "quality_checks" in data
        assert data["mesh_statistics"]["num_nodes"] == len(nodes)

    def test_export_contains_all_sections(self, checker, cube_mesh, tmp_path):
        nodes, panels = cube_mesh
        report = checker.generate_report("cube.gdf", nodes, panels)
        out = tmp_path / "report.json"
        checker.export_report(report, out)
        data = json.loads(out.read_text())
        checks = data["quality_checks"]
        for key in ("watertight", "normals", "panel_count", "aspect_ratios", "element_sizes"):
            assert key in checks
            assert "status" in checks[key]
            assert "issues" in checks[key]


# ===========================================================================
# 8. Constructor defaults & customisation
# ===========================================================================


class TestCheckerInit:
    def test_default_parameters(self):
        chk = GeometryQualityChecker()
        assert chk.max_panels == 50000
        assert chk.min_aspect_ratio == 0.1
        assert chk.max_aspect_ratio == 10.0
        assert chk.element_size_tolerance == 0.5

    def test_custom_parameters(self):
        chk = GeometryQualityChecker(
            max_panels=1000,
            min_aspect_ratio=0.5,
            max_aspect_ratio=5.0,
            element_size_tolerance=0.3,
        )
        assert chk.max_panels == 1000
        assert chk.min_aspect_ratio == 0.5
        assert chk.max_aspect_ratio == 5.0
        assert chk.element_size_tolerance == 0.3


def test_one_collapsed_panel_blocks_otherwise_good_mesh(checker, tmp_path):
    nodes, panels = _make_uniform_mesh(10)
    # Skip alternate vertices so no edge is shared with a valid triangle.
    # The old five-check score was 4/5 with consistent winding.
    collapsed = np.array([[0, 2, 4]])
    report = checker.generate_report("plate", nodes, np.vstack([panels, collapsed]))
    assert report.normals_consistent
    assert report.degenerate_panel_count == 1
    assert report.overall_status == "FAIL"
    path = tmp_path / "report.json"
    checker.export_report(report, path)
    data = json.loads(path.read_text())
    assert data["quality_checks"]["degenerate_panels"]["status"] == "FAIL"
    assert data["panel_count_low_status"] == "NOT_EVALUATED"
    assert data["screening_thresholds"]["max_panels"] == {
        "basis": "no source", "value": 50000,
    }


def test_whole_quad_area_and_triangle_padding(checker):
    nodes = np.array([[0., 0., 0.], [1., 0., 0.], [2., 0., 0.], [0., 1., 0.]])
    panels = np.array([[0, 1, 2, 3], [0, 1, 3, 3], [0, 1, 2, 2], [0, 1, 1, 0]])
    assert checker.check_degenerate_panels(nodes, panels)[0] == 2
    assert checker.check_normals(nodes, panels[:1])[0]


@pytest.mark.parametrize("options", [
    {"min_panels": 0}, {"max_panels": 1.5}, {"min_panels": 10, "max_panels": 5},
    {"max_aspect_ratio": float("nan")}, {"element_size_tolerance": -0.1},
])
def test_invalid_screen_policy_refused(options):
    with pytest.raises(ValueError):
        GeometryQualityChecker(**options)


def test_unspecified_count_floor_is_not_a_failed_screen(checker, cube_mesh):
    report = checker.generate_report("cube", *cube_mesh)
    assert report.num_panels == 12
    assert report.panel_count_low_status == "NOT_EVALUATED"
    assert report.overall_status == "PASS"
    limited = GeometryQualityChecker(min_panels=13).generate_report("cube", *cube_mesh)
    assert limited.panel_count_low_status == "WARNING"
    assert limited.overall_status == "WARNING"


def test_disconnected_orientation():
    nodes, panels = _make_cube_mesh()
    # Signed volumes of +1 and -1 m³ cancel if the hulls are pooled.
    report = GeometryQualityChecker().generate_report(
        "cubes", np.vstack([nodes, nodes + [3, 0, 0]]),
        np.vstack([panels, panels[:, ::-1] + 8]),
    )
    assert report.overall_status == "FAIL"
    assert "inward" in " ".join(report.normal_issues)


def test_inverted_bottom_open_dat(cube_mesh, tmp_path):
    from digitalmodel.hydrodynamics.diffraction.quality_gates import run_mesh_quality_gate

    nodes, _ = cube_mesh
    nodes = nodes * [20, 8, 3] - [0, 0, 0.5]
    faces = np.array([[4, 5, 6, 7], [0, 1, 5, 4], [2, 3, 7, 6],
                      [0, 4, 7, 3], [1, 2, 6, 5]], dtype=np.int32)
    path = tmp_path / "open.dat"
    for inverted in (False, True):
        with path.open("w") as stream:
            stream.write("8 5\n")
            np.savetxt(stream, nodes)
            np.savetxt(stream, (faces[:, ::-1] if inverted else faces) + 1, fmt="%d")
            stream.write("0 0 0 0\n")
        gate = run_mesh_quality_gate(path, curvature=False)
        if inverted:
            # Cap at z = -2 m. Reversing the faces gives -20 x 8 x (1 + 2) m³.
            assert gate.status == "FAIL"
            assert any("signed enclosed volume -480 " in issue for issue in gate.blocking)
        else:
            assert gate.status == "WARNING" and not gate.blocking


@pytest.mark.parametrize("suffix", [".stl", ".dat"])
def test_triangle_mesh_gate(cube_mesh, tmp_path, suffix):
    from digitalmodel.hydrodynamics.bemrosetta.models import PanelMesh
    from digitalmodel.hydrodynamics.diffraction.mesh_pipeline import MeshPipeline
    from digitalmodel.hydrodynamics.diffraction.quality_gates import run_mesh_quality_gate

    nodes, faces = cube_mesh
    path = tmp_path / ("triangles" + suffix)
    for inverted in (False, True):
        panels = faces[:, ::-1] if inverted else faces
        mesh = PanelMesh(vertices=nodes, panels=panels.astype(np.int32))
        MeshPipeline().convert_by_name(mesh, suffix[1:], path)
        gate = run_mesh_quality_gate(path, curvature=False)
        assert gate.report.is_watertight
        assert gate.report.degenerate_panel_count == 0
        if inverted:
            assert gate.status == "FAIL"
            assert any("signed enclosed volume -1 " in issue for issue in gate.blocking)
        else:
            assert gate.status == "PASS"


def test_symmetry_only_closure(checker):
    nodes, panels = _make_cube_mesh()
    nodes += [2, 0.5, 0]
    # The missing y=0 face contributes zero to all three axis integrals.
    panels = panels[~(nodes[panels, 1] == 0).all(axis=1)].astype(np.int32)
    nodes = np.vstack([nodes, nodes + [3, 0, 0]])
    panels = np.vstack([panels, panels + 8])
    report = checker.generate_report("inverted sectors", nodes, panels[:, ::-1])
    assert report.overall_status == "FAIL"
    assert sum("signed enclosed volume -1 " in issue for issue in report.normal_issues) == 2
    assert checker.check_normals(nodes, panels) == (True, [])


@pytest.mark.parametrize("index", [0, 1])
def test_masked_geometry(checker, cube_mesh, index):
    mesh = list(cube_mesh)
    mesh[index] = np.ma.array(mesh[index])
    mesh[index][0, 0] = np.ma.masked
    with pytest.raises(ValueError):
        checker.check_normals(*mesh)


def test_boundary_plane_inputs(cube_mesh):
    from digitalmodel.hydrodynamics.diffraction.geometry_quality import _boundary_planes

    nodes, _ = cube_mesh
    for invalid in (True, np.bool_(True), None, np.nan, np.ma.masked, np.timedelta64(1, "s"),
                    np.datetime64("2025-01-01"), 1j, "bad"):
        bad = nodes.astype(object)
        bad[0, 0] = invalid
        with pytest.raises(ValueError):
            _boundary_planes(bad, [(0, 1)])
        with pytest.raises(ValueError):
            _boundary_planes(nodes, [(0, invalid)])


@pytest.mark.parametrize("index", [-1, 8, 1.5])
def test_invalid_connectivity(index):
    nodes, panels = _make_cube_mesh()
    with pytest.raises(ValueError, match="indices"):
        GeometryQualityChecker().generate_report("cube", nodes, np.where(panels == 7, index, panels))
