"""Synthetic sections with known surface areas, normals and drawing coordinates."""

from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.hydrodynamics.hull_library.line_generator.exporter import (
    export_orcawave, export_sections_svg,
)
from digitalmodel.hydrodynamics.hull_library.line_generator.line_parser import LineParser
from digitalmodel.hydrodynamics.hull_library.line_generator.panelizer import (
    PanelMesh, Panelizer, PanelizerConfig, compute_mesh_quality,
)


def mesh(widths, symmetry=True):
    surface = SimpleNamespace(x_grid=np.array([0, 5, 10]), z_grid=np.array([0, 1, 2]),
                              y_grid=np.array(widths, float), draft=2)
    return Panelizer(PanelizerConfig(symmetry=symmetry, n_y_bottom=2)).panelise(
        surface, SimpleNamespace(name="barge"))


def test_submerged_end_caps():
    hull = mesh([[2]*3]*3, False)
    assert sum(hull.panel_areas) == pytest.approx(10*4 + 2*10*2 + 2*4*2)
    for sign in (-1, 1):
        assert sum(hull.panel_areas[hull.normals[:, 0] == sign]) == pytest.approx(8)


def test_half_mesh_flare_normals():
    hull = mesh([[0, .25, 2]] * 3)
    assert hull.normals[0] == pytest.approx(np.array([0, 1, -.25]) / np.sqrt(1.0625))
    assert np.all(hull.normals[:4, 1] > 0)


def test_bottom_triangle():
    hull = mesh([[0]*3, [2]*3, [0]*3])
    assert hull.panels[4, 3] == -1
    assert hull.normals[4] == pytest.approx([0, 0, -1])
    assert hull.panel_centers[4] == pytest.approx([10/3, 1/3, -2])


def test_nemoh_connectivity(tmp_path):
    hull = mesh([[2]*3]*3)
    path = export_orcawave(hull, tmp_path / "hull.dat")
    rows = [line.split() for line in path.read_text().splitlines()]
    assert rows[0] == ["2", "1"]
    assert [int(r[0]) for r in rows[1:1+hull.n_vertices]] == list(range(1, hull.n_vertices+1))
    assert rows[1+hull.n_vertices] == rows[-1] == ["0"]*4
    np.testing.assert_array_equal(np.array(rows[2+hull.n_vertices:-1], int), hull.panels + 1)


def test_triangle_minimum_angle():
    hull = PanelMesh(vertices=np.array([[0,0,0], [1,0,0], [2,.2,0], [1,1,0]]),
                     panels=np.array([[0,1,2,-1]]))
    angle = np.degrees(np.arctan(.2) - np.arctan(.1))
    assert compute_mesh_quality(hull).min_angle_deg == pytest.approx(angle)


def lines(x=10, y=2, draft=2):
    return LineParser().parse_json_dict(dict(
        name="vee", hull_type="barge", length_bp=10, beam=4, depth=3, draft=draft,
        stations=[dict(x=p, offsets=[[0, 0], [2, y]]) for p in (0, x)],
    ))


@pytest.mark.parametrize("bad", [dict(x=np.nan), dict(y=np.nan), dict(draft=True)])
def test_invalid_geometry(bad):
    with pytest.raises(ValueError):
        lines(**bad)


def test_section_origin(tmp_path):
    svg = export_sections_svg(lines(), tmp_path / "vee.svg").read_text()
    for edge in (40, 760):
        assert f'points="400.0,360.0 {edge:.1f},40.0"' in svg
