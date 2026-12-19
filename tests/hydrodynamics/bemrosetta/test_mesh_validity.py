"""Mesh validation reports an unusable mesh as invalid (#4979 AQ-09)."""

import numpy as np
import pytest
from click.testing import CliRunner

from digitalmodel.hydrodynamics.bemrosetta.cli import cli
from digitalmodel.hydrodynamics.bemrosetta.mesh.gdf_handler import GDFHandler
from digitalmodel.hydrodynamics.bemrosetta.models.mesh_models import PanelMesh

# Open box 4 x 2 x 1 m below z = 0: 0-3 at the waterline, 4-7 at the keel.
NODES = np.array(
    [
        [-2, -1, 0], [2, -1, 0], [2, 1, 0], [-2, 1, 0],
        [-2, -1, -1], [2, -1, -1], [2, 1, -1], [-2, 1, -1],
    ],
    dtype=float,
)
OUTWARD = np.array([[4, 7, 6, 5], [0, 4, 5, 1], [3, 2, 6, 7], [0, 3, 7, 4], [1, 5, 6, 2]])


def _mesh(vertices=NODES, panels=OUTWARD, **kwargs):
    return PanelMesh(vertices=np.array(vertices, dtype=float), panels=np.array(panels), **kwargs)


def _report(mesh):
    return GDFHandler().validate_mesh(mesh)


def test_outward_box_is_valid_and_has_the_hand_area():
    """Area = L B + 2 T (L + B) = 8 + 2 * 6 = 20 m2; keel normal points down."""
    mesh = _mesh()
    report = _report(mesh)
    assert mesh.normals[0] == pytest.approx([0, 0, -1])
    assert report.total_area == pytest.approx(20.0)
    assert report.is_valid, report.errors
    assert report.errors == []
    assert report.has_consistent_normals and not report.has_inconsistent_normals


def test_box_stored_panel_by_panel_is_valid():
    """GDF files repeat the vertices of every panel; edges still match."""
    mesh = _mesh(NODES[OUTWARD].reshape(-1, 3), np.arange(20).reshape(5, 4))
    assert _report(mesh).is_valid


def test_inward_box_is_invalid():
    report = _report(_mesh(panels=OUTWARD[:, ::-1]))
    assert not report.is_valid
    assert report.errors and report.has_inconsistent_normals


def test_one_reversed_panel_is_invalid():
    panels = OUTWARD.copy()
    panels[1] = panels[1][::-1]
    assert not _report(_mesh(panels=panels)).is_valid


def test_stored_normals_against_the_winding_are_invalid():
    normals = -_mesh().normals
    report = _report(_mesh(normals=normals))
    assert not report.is_valid
    assert any("5 stored panel normals" in error for error in report.errors)


def test_empty_mesh_is_invalid():
    report = _report(_mesh(panels=np.empty((0, 4), dtype=int)))
    assert not report.is_valid
    assert report.quality_score == 0.0
    assert report.errors == ["mesh has no panels"]


def test_nonfinite_vertex_is_invalid():
    vertices = NODES.copy()
    vertices[6, 2] = np.nan
    report = _report(_mesh(vertices))
    assert not report.is_valid
    assert "1 vertices have non-finite" in report.errors[0]


def test_box_with_zero_draft_is_invalid():
    """Zero draft collapses the four sides to zero area."""
    report = _report(_mesh(NODES * [1, 1, 0]))
    assert not report.is_valid
    assert report.n_degenerate_panels == 4
    assert report.has_degenerate_panels


def test_hole_below_the_waterline_is_reported():
    """Without the bottom the enclosed volume is undefined; that is stated."""
    report = _report(_mesh(panels=OUTWARD[1:]))
    assert report.warnings


def test_cli_exits_nonzero_for_an_inward_mesh(tmp_path):
    good, bad = tmp_path / "good.gdf", tmp_path / "bad.gdf"
    GDFHandler().write(_mesh(), good)
    GDFHandler().write(_mesh(panels=OUTWARD[:, ::-1]), bad)
    assert CliRunner().invoke(cli, ["validate-mesh", str(good)]).exit_code == 0
    result = CliRunner().invoke(cli, ["validate-mesh", str(bad)])
    assert result.exit_code == 1
    assert "not valid" in result.output
