"""Panel orientation checks for surface-piercing diffraction meshes.

A panel mesh that closes at the free surface satisfies a strong invariant: the
displaced volume obtained by applying the divergence theorem along x, along y
and along z must give the same answer. The waterplane lid contributes nothing
to any of the three, because it lies in z = 0 and its normal has no horizontal
component. Any disagreement between the three therefore proves the panel
normals are not consistently outward, independently of what the body looks
like.

That invariant is what these tests are built on. It catches both faults found
in the committed fixtures, which the existing mean-normal check in
geometry_quality.check_normals cannot: comparing each normal against the mean
normal is vacuous for a closed body, where the mean is zero.
"""

from __future__ import annotations

from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.hydrodynamics.bemrosetta.mesh import GDFHandler
from digitalmodel.hydrodynamics.diffraction.mesh_orientation import (
    OrientationReport,
    UnreliableOrientation,
    _triangle_terms,
    orient_outward,
    orientation_report,
    panel_vector_areas,
    repair_gdf_text,
)
from digitalmodel.hydrodynamics.diffraction.mesh_pipeline import MeshPipeline

REPO = Path(__file__).resolve().parents[3]
COMMITTED_UNIT_BOX = (
    REPO / "examples" / "hydrodynamics" / "diffraction" / "unit_box_rao" / "unit_box.gdf"
)
CLEAN_UNIT_BOX = (
    REPO / "docs" / "domains" / "orcawave" / "L01_aqwa_benchmark"
    / "benchmark_results" / "aqwa" / "unit_box_clean.gdf"
)
VENDOR_CYLINDER = (
    REPO / "docs" / "domains" / "orcawave" / "L00_validation_wamit" / "2.6"
    / "Wamit v7.3 files" / "test05c.gdf"
)


# --------------------------------------------------------------- fixtures

def _box_panels(length=1.0, beam=1.0, draft=1.0):
    """Wetted surface of a box centred on x=y=0, every panel outward."""
    hx, hy, z = length / 2.0, beam / 2.0, -draft
    bottom = [(-hx, -hy, z), (-hx, hy, z), (hx, hy, z), (hx, -hy, z)]
    y_neg = [(-hx, -hy, z), (hx, -hy, z), (hx, -hy, 0.0), (-hx, -hy, 0.0)]
    x_pos = [(hx, -hy, z), (hx, hy, z), (hx, hy, 0.0), (hx, -hy, 0.0)]
    y_pos = [(hx, hy, z), (-hx, hy, z), (-hx, hy, 0.0), (hx, hy, 0.0)]
    x_neg = [(-hx, hy, z), (-hx, -hy, z), (-hx, -hy, 0.0), (-hx, hy, 0.0)]
    return np.asarray([bottom, y_neg, x_pos, y_pos, x_neg], dtype=float)


def _mesh_from_quads(quads):
    """Build a PanelMesh from explicit quads, preserving vertex order."""
    flat = quads.reshape(-1, 3)
    verts, inverse = np.unique(flat, axis=0, return_inverse=True)
    panels = inverse.reshape(-1, 4)

    from digitalmodel.hydrodynamics.bemrosetta.models.mesh_models import (
        MeshFormat,
        PanelMesh,
    )

    n = len(panels)
    return PanelMesh(
        vertices=verts,
        panels=panels,
        normals=np.zeros((n, 3)),
        panel_areas=np.zeros(n),
        panel_centers=np.zeros((n, 3)),
        name="synthetic",
        format_origin=MeshFormat.GDF,
    )


def test_orientation_rejects_invalid_geometry_before_array_conversion():
    box = _mesh_from_quads(_box_panels())
    mesh = SimpleNamespace(vertices=box.vertices, panels=box.panels.astype(np.int32))
    assert orientation_report(mesh).volume == pytest.approx(1)
    for field in ("vertices", "panels"):
        values = getattr(mesh, field)
        for bad in (np.ma.masked, np.bool_(True), True, np.timedelta64(1, "ns"),
                    np.datetime64("NaT"), np.nan, None, 1 + 2j, "invalid"):
            invalid = values.tolist()
            invalid[0][0] = bad
            with pytest.raises(ValueError, match=field):
                orientation_report(SimpleNamespace(**{**vars(mesh), field: invalid}))
    with pytest.raises(ValueError, match="vertices"):
        orientation_report(SimpleNamespace(vertices=mesh.vertices[:, :2], panels=mesh.panels))
    for field in ("rtol", "z_tol"):
        with pytest.raises((TypeError, ValueError), match=field):
            orientation_report(mesh, **{field: np.timedelta64(1, "ns")})


@pytest.mark.parametrize("reverse", [False, True])
def test_dat_triangle_orientation_and_repair(tmp_path, reverse):
    source = Path(__file__).parents[1] / "bemrosetta/fixtures/sample_box.dat"
    lines = source.read_text().splitlines()
    lines[0] = "8 6"
    side = next(i for i, row in enumerate(lines) if row.split() == ["3", "4", "8", "7"])
    lines[side:side + 1] = ["3 4 8 0", "8 3 7 0" if reverse else "8 7 3 0"]
    path = tmp_path / "split.dat"
    path.write_text("\n".join(lines) + "\n")
    mesh = MeshPipeline().load(path)
    mesh.panels = mesh.panels.astype(np.int32)
    original = mesh.panels.copy()

    report = orientation_report(mesh)
    assert report.ok == (not reverse)
    fixed, flipped = orient_outward(mesh)
    assert flipped == ((4,) if reverse else ())
    np.testing.assert_array_equal(mesh.panels, original)
    np.testing.assert_array_equal(fixed.panels[3:5, 3], [-1, -1])
    assert fixed.panels.dtype == np.int32
    # Each half of the unit y=1 face has area 1/2. Its centroid is the
    # arithmetic mean of its three corners.
    np.testing.assert_allclose(fixed.panel_areas[3:5], [0.5, 0.5])
    np.testing.assert_allclose(fixed.normals[3:5], [[0, 1, 0], [0, 1, 0]])
    np.testing.assert_allclose(fixed.panel_centers[3:5],
                               [[1 / 3, 1, -2 / 3], [2 / 3, 1, -1 / 3]])
    checked = orientation_report(fixed)
    assert checked.ok and checked.boundary_edges == 4
    assert checked.axis_volumes == pytest.approx((1, 1, 1))
    assert checked.waterplane_area == pytest.approx(1)


def test_dat_padding_is_never_a_vertex():
    # The last vertex in storage need not be a corner of the triangle.
    vertices = np.eye(4, 3, dtype=np.int32)
    panel = np.array([[0, 1, 2, -1]], dtype=np.int32)
    areas, centers = panel_vector_areas(vertices, panel)
    np.testing.assert_allclose(areas, [[0.5, 0.5, 0.5]])
    np.testing.assert_allclose(centers, [[1 / 3] * 3])
    _, _, owners = _triangle_terms(vertices, panel)
    assert owners.tolist() == [0]
    for invalid in ([-1, 1, 2, 3], [0, -1, 2, -1], [0, 1, -1],
                    [0, 1, 2, -2], [0, 1, 4, -1], [0, 1, 2, 3, -1]):
        with pytest.raises(ValueError, match="panels"):
            _triangle_terms(vertices, [invalid])


def test_dat_padding_does_not_hide_invalid_input():
    vertices = np.eye(3)
    triangle = [[0, 1, 2, -1]]
    for bad in (True, np.bool_(False), np.ma.masked, None, np.nan, -1.0,
                np.timedelta64(-1, "ns"), np.datetime64("NaT"), -1 + 0j, "bad"):
        with pytest.raises(ValueError, match="panels"):
            panel_vector_areas(vertices, [[0, 1, 2, bad]])
    for invalid in (vertices[:, :2], np.full((3, 3), np.nan)):
        with pytest.raises(ValueError, match="vertices"):
            panel_vector_areas(invalid, triangle)
    box = _mesh_from_quads(_box_panels())
    with pytest.raises(TypeError, match="strict"):
        orient_outward(box, strict=np.nan)


def _flip(quads, indices):
    out = quads.copy()
    for i in indices:
        out[i] = out[i][::-1]
    return out


# ------------------------------------------------------- invariant itself

def test_outward_box_has_three_agreeing_axis_volumes():
    mesh = _mesh_from_quads(_box_panels())
    r = orientation_report(mesh)
    assert isinstance(r, OrientationReport)
    assert r.consistent
    assert r.outward
    assert r.inverted_panels == ()
    assert r.volume == pytest.approx(1.0, rel=1e-12)
    for v in r.axis_volumes:
        assert v == pytest.approx(1.0, rel=1e-12)


def test_vendor_mesh_is_accepted():
    """Guards against a check that rejects everything."""
    mesh = GDFHandler().read(VENDOR_CYLINDER)
    r = orientation_report(mesh)
    assert r.consistent
    assert r.outward
    assert r.inverted_panels == ()


# ------------------------------------------------------- fault detection

def test_inverted_sides_are_located():
    """The fault in the committed example: bottom correct, four sides flipped."""
    mesh = _mesh_from_quads(_flip(_box_panels(), [1, 2, 3, 4]))
    r = orientation_report(mesh)
    assert not r.outward
    assert r.inverted_panels == (1, 2, 3, 4)


def test_inverted_bottom_is_located():
    """The fault in the L01 fixture: sides correct, bottom flipped."""
    mesh = _mesh_from_quads(_flip(_box_panels(), [0]))
    r = orientation_report(mesh)
    assert not r.outward
    assert r.inverted_panels == (0,)


def test_wholly_inverted_mesh_is_rejected():
    """Every panel flipped is self-consistent but points into the body."""
    mesh = _mesh_from_quads(_flip(_box_panels(), [0, 1, 2, 3, 4]))
    r = orientation_report(mesh)
    assert r.consistent, "a uniformly flipped mesh is still mutually consistent"
    assert not r.outward
    assert r.volume == pytest.approx(-1.0, rel=1e-12)
    assert r.inverted_panels == (0, 1, 2, 3, 4)


def test_report_records_the_axis_disagreement():
    mesh = _mesh_from_quads(_flip(_box_panels(), [0]))
    r = orientation_report(mesh)
    assert r.max_axis_discrepancy > 0.5
    assert not r.consistent


# ------------------------------------------------------------- the repair

def test_orient_outward_fixes_inverted_sides():
    quads = _flip(_box_panels(), [1, 2, 3, 4])
    fixed, flipped = orient_outward(_mesh_from_quads(quads))
    assert flipped == (1, 2, 3, 4)
    r = orientation_report(fixed)
    assert r.outward and r.inverted_panels == ()
    assert r.volume == pytest.approx(1.0, rel=1e-12)


def test_orient_outward_is_idempotent():
    mesh = _mesh_from_quads(_flip(_box_panels(), [0]))
    once, first = orient_outward(mesh)
    twice, second = orient_outward(once)
    assert first == (0,)
    assert second == ()
    assert orientation_report(twice).outward


def test_orient_outward_preserves_geometry():
    """Repair may reorder vertices within a panel but must not move them."""
    quads = _flip(_box_panels(), [1, 3])
    mesh = _mesh_from_quads(quads)
    fixed, _ = orient_outward(mesh)
    before = np.sort(mesh.vertices, axis=0)
    after = np.sort(fixed.vertices, axis=0)
    np.testing.assert_allclose(before, after, atol=1e-12)
    r = orientation_report(fixed)
    assert r.volume == pytest.approx(1.0, rel=1e-12)


# ------------------------------------- regression on the committed fixtures

@pytest.mark.parametrize(
    "path",
    [
        pytest.param(COMMITTED_UNIT_BOX, id="examples-unit_box"),
        pytest.param(CLEAN_UNIT_BOX, id="L01-unit_box_clean"),
    ],
)
def test_committed_fixtures_are_outward(path):
    """Both fixtures shipped with inverted panels; this pins the repair.

    Before the repair, examples/unit_box.gdf reports axis volumes
    (-1, -1, +1) and OrcaWave refuses it with error 63; unit_box_clean.gdf
    reports (+1, +1, -1) and OrcaWave silently returns a negative heave
    stiffness. See issue #898.
    """
    mesh = GDFHandler().read(path)
    r = orientation_report(mesh)
    assert r.consistent, (
        f"{path.name}: axis volumes disagree {r.axis_volumes}, "
        f"inverted panels {r.inverted_panels}"
    )
    assert r.outward, f"{path.name}: inward-facing normals, volume {r.volume}"
    assert r.volume > 0.0


# --------------------------------------- warped panels and disjoint parts

def test_warped_panel_volume_matches_its_own_triangulation():
    """A quadrilateral that is not planar must integrate as its triangles do.

    Collapsing such a panel to one centroid and one summed vector area is
    exact only when the two triangle normals are parallel. Hull meshes are
    routinely warped, so this is the case that matters in practice.
    """
    quads = _box_panels()
    # Lift one bottom corner so two panels become non-planar.
    warped = quads.copy()
    for p in range(len(warped)):
        for v in range(4):
            if np.allclose(warped[p, v], (-0.5, -0.5, -1.0)):
                warped[p, v] = (-0.5, -0.5, -0.7)
    mesh = _mesh_from_quads(warped)
    r = orientation_report(mesh)

    # Same surface, but every quad split into two triangles explicitly. The
    # divergence theorem is exact on triangles, so this is the reference.
    tris = []
    for q in warped:
        tris.append(np.asarray([q[0], q[1], q[2], q[0]]))
        tris.append(np.asarray([q[0], q[2], q[3], q[0]]))
    tri_mesh = _mesh_from_quads(np.asarray(tris))
    rt = orientation_report(tri_mesh)

    assert r.volume == pytest.approx(rt.volume, rel=1e-12)
    for a, b in zip(r.axis_volumes, rt.axis_volumes):
        assert a == pytest.approx(b, rel=1e-12)


def test_disjoint_components_are_not_reported_as_ok():
    """Two separate bodies: adjacency cannot fix their relative orientation."""
    first = _box_panels(1.0, 1.0, 1.0)
    second = _box_panels(1.0, 1.0, 1.0) + np.array([10.0, 0.0, 0.0])
    mesh = _mesh_from_quads(np.concatenate([first, second]))
    r = orientation_report(mesh)
    assert r.components == 2
    assert not r.ok, "a multi-component mesh must not pass unchecked"


def test_single_component_box_reports_one_component():
    r = orientation_report(_mesh_from_quads(_box_panels()))
    assert r.components == 1
    assert r.non_manifold_edges == 0
    assert r.above_waterline_vertices == 0
    assert r.ok


def test_geometry_above_the_waterline_is_not_reported_as_ok():
    """The axis-volume identity assumes the body closes in the plane z = 0."""
    quads = _box_panels()
    lifted = quads.copy()
    lifted[:, :, 2] += 0.25  # push the top edge above the free surface
    r = orientation_report(_mesh_from_quads(lifted))
    assert r.above_waterline_vertices > 0
    assert not r.ok


# -------------------------------------------- lids and symmetry-reduced meshes

def _lid_panel(L=1.0, B=1.0):
    hx, hy = L / 2, B / 2
    return np.asarray([[(-hx, -hy, 0.0), (hx, -hy, 0.0),
                        (hx, hy, 0.0), (-hx, hy, 0.0)]])


def test_free_surface_lid_is_detected_not_silently_absorbed():
    """A lid cancels the hull's waterline edges, zeroing the waterplane area.

    Every other indicator still looks correct: the axis volumes agree, the
    volume is right and no panel is inverted. Only an explicit check catches
    it, so the report must carry one.
    """
    with_lid = np.concatenate([_box_panels(), _lid_panel()])
    r = orientation_report(_mesh_from_quads(with_lid))
    assert r.waterline_lid_panels == 1
    assert r.volume == pytest.approx(1.0, rel=1e-12)
    assert r.waterplane_area == pytest.approx(0.0, abs=1e-12)
    assert not r.ok, "a lid must not pass as a plain wetted-hull mesh"
    assert "free surface" in r.describe()


def test_repair_refuses_a_mesh_carrying_a_lid():
    with_lid = np.concatenate([_box_panels(), _lid_panel()])
    with pytest.raises(UnreliableOrientation, match="free surface"):
        orient_outward(_mesh_from_quads(with_lid))


def test_symmetry_reduced_mesh_reports_its_scope():
    """The vendor cylinder stores a quarter body and declares both planes."""
    mesh = GDFHandler().read(VENDOR_CYLINDER)
    r = orientation_report(mesh)
    assert r.symmetry_plane is not None
    assert r.sector_fraction == 4
    assert "stored sector" in r.describe()
    # The orientation verdict remains valid: the symmetry cuts lie at x = 0
    # and y = 0, so they contribute nothing to the axis integrals.
    assert r.outward


def test_plain_mesh_reports_no_symmetry_scope():
    r = orientation_report(_mesh_from_quads(_box_panels()))
    assert r.symmetry_plane is None
    assert r.sector_fraction == 1
    assert "stored sector" not in r.describe()


# ------------------------------------- repair refuses what it cannot judge

def test_orient_outward_refuses_disjoint_components():
    first = _box_panels(1.0, 1.0, 1.0)
    second = _box_panels(1.0, 1.0, 1.0) + np.array([10.0, 0.0, 0.0])
    mesh = _mesh_from_quads(np.concatenate([first, second]))
    with pytest.raises(UnreliableOrientation, match="disconnected"):
        orient_outward(mesh)


def test_orient_outward_refuses_geometry_above_the_waterline():
    lifted = _box_panels()
    lifted[:, :, 2] += 0.25
    with pytest.raises(UnreliableOrientation, match="above z = 0"):
        orient_outward(_mesh_from_quads(lifted))


def test_orient_outward_can_be_forced():
    """The caller may override, but must say so."""
    first = _box_panels(1.0, 1.0, 1.0)
    second = _box_panels(1.0, 1.0, 1.0) + np.array([10.0, 0.0, 0.0])
    mesh = _mesh_from_quads(np.concatenate([first, second]))
    fixed, flipped = orient_outward(mesh, strict=False)
    assert fixed is not None


def test_repair_gdf_text_refuses_disjoint_components():
    first = _box_panels(1.0, 1.0, 1.0)
    second = _box_panels(1.0, 1.0, 1.0) + np.array([10.0, 0.0, 0.0])
    text = _gdf_text(np.concatenate([first, second]))
    with pytest.raises(UnreliableOrientation, match="disconnected"):
        repair_gdf_text(text)


def test_repair_gdf_text_refuses_geometry_above_the_waterline():
    lifted = _box_panels()
    lifted[:, :, 2] += 0.25
    with pytest.raises(UnreliableOrientation, match="above z = 0"):
        repair_gdf_text(_gdf_text(lifted))


# ------------------------------------------- format-preserving text repair

def _gdf_text(quads, eol="\r\n"):
    """Serialise quads as GDF text, so tests do not depend on file state."""
    lines = [
        "synthetic unit box",
        "1.0  9.80665",
        "0  0",
        str(len(quads)),
    ]
    for q in quads:
        for v in q:
            lines.append(f"{v[0]:.6f}  {v[1]:.6f}  {v[2]:.6f}")
    return eol.join(lines) + eol


@pytest.mark.parametrize(
    "bad_panels, expected",
    [
        pytest.param([1, 2, 3, 4], (1, 2, 3, 4), id="sides-inverted"),
        pytest.param([0], (0,), id="bottom-inverted"),
    ],
)
def test_repair_touches_only_vertex_ordering(bad_panels, expected):
    """The repair rewrites line order, never the numbers or the line endings."""
    original = _gdf_text(_flip(_box_panels(), bad_panels))
    repaired, flipped = repair_gdf_text(original)
    assert flipped == expected

    assert original.count("\r\n") == repaired.count("\r\n")
    assert len(original) == len(repaired)
    assert sorted(original.splitlines()) == sorted(repaired.splitlines())
    # Header, ULEN/GRAV, symmetry flags and panel count are untouched.
    assert original.splitlines()[:4] == repaired.splitlines()[:4]


def test_repair_is_idempotent():
    original = _gdf_text(_flip(_box_panels(), [1, 2, 3, 4]))
    once, first = repair_gdf_text(original)
    twice, second = repair_gdf_text(once)
    assert first == (1, 2, 3, 4)
    assert second == ()
    assert once == twice


def test_repair_preserves_lf_line_endings():
    original = _gdf_text(_flip(_box_panels(), [0]), eol="\n")
    repaired, flipped = repair_gdf_text(original)
    assert flipped == (0,)
    assert "\r" not in repaired


def test_repaired_text_parses_as_outward(tmp_path):
    original = _gdf_text(_flip(_box_panels(), [0]))
    repaired, _ = repair_gdf_text(original)
    out = tmp_path / "repaired.gdf"
    out.write_bytes(repaired.encode("ascii"))
    r = orientation_report(GDFHandler().read(out))
    assert r.ok
    assert r.volume == pytest.approx(1.0, rel=1e-9)
    assert r.waterplane_area == pytest.approx(1.0, rel=1e-9)


def test_committed_unit_box_hydrostatics_are_physical():
    """Heave stiffness must be positive, which is what #898 reported failing."""
    mesh = GDFHandler().read(COMMITTED_UNIT_BOX)
    r = orientation_report(mesh)
    rho, g = 1025.0, 9.80665
    assert r.waterplane_area > 0.0
    k33 = rho * g * r.waterplane_area
    assert k33 == pytest.approx(10051.81625, rel=1e-9)


def test_dat_padding_is_not_a_corner():
    from digitalmodel.hydrodynamics.diffraction.mesh_orientation import panel_vector_areas
    vertices = np.array([[0, 0, -1], [1, 0, -1], [1, 1, -1], [0, 1, -1]])
    areas, _ = panel_vector_areas(vertices, [[0, 2, 1, -1], [0, 3, 2, -1]])
    np.testing.assert_allclose(areas, [[0, 0, -0.5]] * 2)


def test_collinear_wetted_panel_refused():
    # Split one side at the midpoint of its vertical edge. A collinear
    # triangle closes the connectivity to the unsplit neighbouring side.
    panels = _box_panels()
    a, b, c, d = panels[1]
    m = (a + d) / 2
    mesh = _mesh_from_quads(np.array([
        panels[0], [a, b, m, m], [m, b, c, d], [a, m, d, d], *panels[2:],
    ]))
    with pytest.raises(UnreliableOrientation, match="zero-area"):
        orientation_report(mesh)


def test_rewind_dat_padding():
    mesh = _mesh_from_quads(_box_panels())
    a, b, c, d = mesh.panels[0]
    mesh.panels = np.array([[a, c, b, -1], [a, c, d, -1], *mesh.panels[1:]])
    fixed, flipped = orient_outward(mesh)
    assert flipped == (0,)
    corners = fixed.panels[0].tolist()
    assert corners[3] == -1
    # Any cyclic rotation of (a, b, c) has the same outward winding.
    assert corners[:3] in ([a, b, c], [b, c, a], [c, a, b])
    assert orientation_report(fixed).volume == pytest.approx(1)
