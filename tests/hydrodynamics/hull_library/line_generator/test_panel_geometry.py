"""Synthetic sections with known surface areas, normals and drawing coordinates."""

from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.hydrodynamics.hull_library.line_generator.exporter import (
    export_orcawave, export_sections_svg,
)
from digitalmodel.hydrodynamics.hull_library.line_generator.hull_surface import (
    HullSurfaceConfig, HullSurfaceInterpolator,
)
from digitalmodel.hydrodynamics.hull_library.line_generator.line_parser import LineParser
from digitalmodel.hydrodynamics.hull_library.line_generator.panelizer import (
    PanelMesh, Panelizer, PanelizerConfig, compute_mesh_quality,
)
from digitalmodel.hydrodynamics.hull_library.mesh_refiner import (
    compute_quality_metrics, refine_mesh,
)
from digitalmodel.hydrodynamics.hull_library.mesh_scaler import (
    ScaleDimensions, validate_scaled_mesh,
)
from digitalmodel.hydrodynamics.hull_library.parametric_rao_pilot import (
    homogeneous_mass_properties,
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
    assert hull.panels[4, 3] == hull.panels[4, 2]
    assert hull.normals[4] == pytest.approx([0, 0, -1])
    assert hull.panel_centers[4] == pytest.approx([10/3, 1/3, -2])


def test_pointed_barge_refinement():
    definition = LineParser().parse_json_dict(dict(
        name="diamond", hull_type="barge", length_bp=10, beam=4, depth=3, draft=2,
        stations=[dict(x=x, offsets=[[0, y], [2, y]])
                  for x, y in [(0, 0), (5, 2), (10, 0)]],
    ))
    surface = HullSurfaceInterpolator(HullSurfaceConfig(
        n_x=2, n_z=2, waterline_refinement=1, interpolation_method="linear",
    )).interpolate(definition)
    hull = Panelizer(PanelizerConfig(symmetry=False, n_y_bottom=2)).panelise(
        surface, definition)

    # Rhombus with diagonals 10 and 4, four vertical sides and no deck.
    bottom = 10 * 4 / 2
    side = np.hypot(5, 2)
    wetted = bottom + 4 * side * 2
    refined = refine_mesh(hull)
    assert hull.total_area == pytest.approx(wetted)
    assert refined.total_area == pytest.approx(wetted)
    # The shortest edge is one metre on this grid.
    assert compute_quality_metrics(hull).max_aspect_ratio == pytest.approx(side)
    quality = validate_scaled_mesh(hull, ScaleDimensions(10, 4, 2))
    assert quality["max_aspect_ratio"] == pytest.approx(side)
    assert quality["high_aspect_panels"] == 0
    for shape in (hull, refined):
        mass, center, _ = homogeneous_mass_properties(shape.vertices, shape.panels, 1025)
        assert mass / 1025 == pytest.approx(bottom * 2)
        assert center == pytest.approx([5, 0, -1])
        for face, point, normal in zip(shape.panels, shape.panel_centers, shape.normals):
            nodes = np.unique(face)
            if len(nodes) == 3:
                assert point == pytest.approx(shape.vertices[nodes].mean(axis=0))
                assert normal == pytest.approx([0, 0, -1])


@pytest.mark.parametrize("panels", [
    np.array([[0, 1, 2, -1]], dtype=np.int32),
    np.array([[0, 1, 2]], dtype=np.int32),
    np.ma.array([[0, 1, 2, 3]], mask=[[False, False, False, True]]),
    *[np.array([[0, 1, 2, bad]], dtype=object) for bad in (
        True, np.bool_(False), np.nan, None, np.timedelta64(1, "s"),
        np.datetime64("2026-01-01"), 3j, "bad", 2.5,
    )],
])
def test_invalid_panel_indices(panels):
    with pytest.raises(ValueError, match="panels"):
        Panelizer._remove_degenerate(panels)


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
