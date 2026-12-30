"""Geometry and mesh stage adapters for the CFD pipeline (#9053, part of #155)."""

import builtins
import math
import sys
from unittest.mock import MagicMock

import numpy as np
import pytest

from digitalmodel.solvers.cfd_pipeline import adapters, run_pipeline

GEOMETRY = {"name": "geometry", "inputs": {"length_m": 10, "beam_m": 4, "depth_m": 2},
            "outputs": ["hull.step"], "checks": {"min_bytes": 1}}
MESH = {"name": "mesh", "inputs": {"geometry_file": "hull.step", "element_size_m": 0.5,
                                   "output_name": "hull.msh"},
        "outputs": ["hull.msh"], "checks": {"min_bytes": 1}}


def _spec(base, **inputs):
    return {**base, "inputs": {**base["inputs"], **inputs}}


def test_dry_run_maps_worked_case_unchanged(tmp_path, monkeypatch):
    (tmp_path / "hull.step").write_text("ISO-10303-21;\n")
    imported, real_import = [], builtins.__import__
    monkeypatch.setattr(builtins, "__import__",
                        lambda name, *a, **k: imported.append(name) or real_import(name, *a, **k))
    geo = adapters.geometry_stage(GEOMETRY, tmp_path, [], dry_run=True)
    mesh = adapters.mesh_stage(MESH, tmp_path, [], dry_run=True)
    monkeypatch.undo()
    assert (geo["length_bp"], geo["beam"], geo["depth"], geo["draft"]) == (10, 4, 2, 2)
    assert mesh["element_size"] == 0.5
    assert [geo["path"], mesh["path"]] == [tmp_path / "hull.step", tmp_path / "hull.msh"]
    assert mesh["step_file"] == tmp_path / "hull.step"
    assert not [n for n in imported if any(k in n for k in ("FreeCAD", "freecad", "gmsh"))]


def test_box_profile_spans_length_beam_and_depth():
    profile = adapters.box_profile(10.0, 4.0, 2.0)
    assert [s.x_position for s in profile.stations] == [0.0, 10.0]
    assert profile.stations[-1].waterline_offsets == [(0.0, 2.0), (2.0, 2.0)]


@pytest.mark.parametrize("key", ["length", "beam", "depth"])
@pytest.mark.parametrize("bad", [True, "2", None])
def test_box_profile_requires_real_dimensions(key, bad):
    dimensions = dict(length=10, beam=4, depth=2)
    dimensions[key] = bad
    with pytest.raises((TypeError, ValueError), match=key):
        adapters.box_profile(**dimensions)


def test_numpy_integer_inputs_accepted(tmp_path):
    spec = _spec(GEOMETRY, length_m=np.int32(10), beam_m=np.int64(4), depth_m=np.float32(2))
    geo = adapters.geometry_stage(spec, tmp_path, [], dry_run=True)
    assert geo["length_bp"] == 10.0 and type(geo["length_bp"]) is float


@pytest.mark.parametrize("key", ["length_m", "beam_m", "depth_m"])
@pytest.mark.parametrize("bad", [0, 0.0, -1.0, math.nan, math.inf, None, True, np.bool_(True),
                                 "10", 1 + 0j, np.ma.masked])
def test_geometry_refuses_bad_dimension(tmp_path, key, bad):
    with pytest.raises((TypeError, ValueError)):
        adapters.geometry_stage(_spec(GEOMETRY, **{key: bad}), tmp_path, [], dry_run=True)


@pytest.mark.parametrize("bad", [0, -0.5, math.nan, None, False, "0.5", 1j])
def test_mesh_refuses_bad_element_size(tmp_path, bad):
    (tmp_path / "hull.step").write_text("x")
    with pytest.raises((TypeError, ValueError)):
        adapters.mesh_stage(_spec(MESH, element_size_m=bad), tmp_path, [], dry_run=True)


def test_smallest_step_element_size_accepted(tmp_path):
    (tmp_path / "hull.step").write_text("x")
    size = 0.1 + 0.2 - 0.3  # tiny but positive, built the way callers sum steps
    out = adapters.mesh_stage(_spec(MESH, element_size_m=size), tmp_path, [], dry_run=True)
    assert out["element_size"] == size


@pytest.mark.parametrize("stage,spec", [("geometry", GEOMETRY), ("mesh", MESH)])
def test_unknown_or_missing_input_key_refused(tmp_path, stage, spec):
    fn = getattr(adapters, f"{stage}_stage")
    with pytest.raises(ValueError, match="unknown keys"):
        fn(_spec(spec, colour="red"), tmp_path, [], dry_run=True)
    inputs = dict(spec["inputs"])
    inputs.popitem()
    with pytest.raises(ValueError, match="missing keys"):
        fn({**spec, "inputs": inputs}, tmp_path, [], dry_run=True)


@pytest.mark.parametrize("bad", ["", "/abs/hull.step", "../hull.step", 5, None])
def test_mesh_refuses_bad_geometry_path(tmp_path, bad):
    with pytest.raises(ValueError):
        adapters.mesh_stage(_spec(MESH, geometry_file=bad), tmp_path, [], dry_run=True)


def test_mesh_output_name_must_be_the_declared_output(tmp_path):
    (tmp_path / "hull.step").write_text("x")
    with pytest.raises(ValueError, match="declared outputs"):
        adapters.mesh_stage(_spec(MESH, output_name="other.msh"), tmp_path, [], dry_run=True)


def test_geometry_needs_exactly_one_output(tmp_path):
    spec = {**GEOMETRY, "outputs": ["hull.step", "extra.step"]}
    with pytest.raises(ValueError, match="exactly one"):
        adapters.geometry_stage(spec, tmp_path, [], dry_run=True)


def test_empty_geometry_file_stops_pipeline_before_mesh_call(tmp_path, monkeypatch):
    calls = []
    monkeypatch.setattr(adapters, "_run_mesher", lambda *a: calls.append(a))

    def geometry(spec, work_dir, upstream):
        (work_dir / "hull.step").write_text("solid\n")
        (work_dir / "empty.step").write_text("")

    def later(spec, work_dir, upstream):
        raise AssertionError("later stage must not run")

    stage = {"inputs": {}, "outputs": ["x"], "checks": {"min_bytes": 1}}
    config = {"name": "t", "stages": [
        GEOMETRY, _spec(MESH, geometry_file="empty.step"),
        {**stage, "name": "solve"}, {**stage, "name": "post"}]}
    result = run_pipeline(config, {"geometry": geometry, "mesh": adapters.mesh_stage,
                                   "solve": later, "post": later}, work_dir=tmp_path)
    assert result.status == "failed" and result.failed_stage == "mesh"
    assert "empty.step" in result.reason and "empty" in result.reason
    assert calls == []


def test_missing_geometry_file_refused(tmp_path):
    with pytest.raises(FileNotFoundError, match="hull.step not found"):
        adapters.mesh_stage(MESH, tmp_path, [], dry_run=True)


@pytest.mark.parametrize("closed,volume", [(True, 80e9), (False, 80e9), (True, 40e9)])
def test_box_solid_in_millimetres(tmp_path, monkeypatch, closed, volume):
    cad, part = MagicMock(), MagicMock()
    monkeypatch.setitem(sys.modules, "FreeCAD", cad)
    monkeypatch.setitem(sys.modules, "Part", part)
    solid = part.makeBox.return_value
    solid.isClosed.return_value = closed
    solid.isValid.return_value = True
    solid.Volume = volume
    # Hand check: 10 x 4 x 2 m = 80 m³, or 80 billion mm³.
    if closed and volume == 80e9:
        adapters.geometry_stage(GEOMETRY, tmp_path, [])
        cad.Vector.assert_called_with(0, -2000, 0)
        part.makeBox.assert_called_once_with(10000, 4000, 2000, cad.Vector.return_value)
        solid.exportStep.assert_called_once_with(str(tmp_path / "hull.step"))
    else:
        with pytest.raises(RuntimeError, match="solid"):
            adapters.geometry_stage(GEOMETRY, tmp_path, [])
        solid.exportStep.assert_not_called()


@pytest.mark.parametrize("dimension,rows", [(2, [[0, 1, 2]]), (3, []), (3, [[0, 1, 2, 3]])])
def test_mesh_requires_volume_connectivity(tmp_path, monkeypatch, dimension, rows):
    from digitalmodel.solvers.gmsh_meshing import mesh_generator

    step = tmp_path / "hull.step"
    step.write_text("solid")
    generator = MagicMock()
    monkeypatch.setattr(mesh_generator, "GMSHMeshGenerator", generator)
    mesh = generator.return_value.__enter__.return_value
    mesh.generate_mesh_from_step.return_value = {
        "dimension": 3, "elements": {"cell": {"dimension": dimension, "connectivity": np.array(rows)}}
    }
    if dimension == 3 and rows:
        adapters.mesh_stage(MESH, tmp_path, [])
        mesh.save_mesh_msh.assert_called_once_with(str(tmp_path / "hull.msh"))
    else:
        with pytest.raises(RuntimeError, match="volume"):
            adapters.mesh_stage(MESH, tmp_path, [])
        mesh.save_mesh_msh.assert_not_called()
    mesh.generate_mesh_from_step.assert_called_once_with(str(step), element_size=500)


@pytest.mark.parametrize("name", ["hull.step", "hull.vtk", "alias.msh"])
def test_mesh_requires_distinct_msh(tmp_path, name):
    step = tmp_path / "hull.step"
    step.write_text("geometry")
    if name == "alias.msh":
        (tmp_path / name).hardlink_to(step)
    spec = {**_spec(MESH, output_name=name), "outputs": [name]}
    with pytest.raises(ValueError, match="MSH"):
        adapters.mesh_stage(spec, tmp_path, [], dry_run=True)


def test_real_mesh_of_box_step(tmp_path):
    pytest.importorskip("gmsh")
    from digitalmodel.solvers.gmsh_meshing.mesh_generator import GMSHMeshGenerator
    with GMSHMeshGenerator() as gen:
        gen.create_step_geometry("box", str(tmp_path / "hull.step"), dimensions=(10000, 4000, 2000))
    adapters.mesh_stage(_spec(MESH, element_size_m=2.0), tmp_path, [])
    assert (tmp_path / "hull.msh").stat().st_size > 0


def test_real_geometry_export(tmp_path):
    pytest.importorskip("FreeCAD")
    adapters.geometry_stage(GEOMETRY, tmp_path, [])
    import Part
    shape = Part.read(str(tmp_path / "hull.step"))
    assert shape.isValid() and len(shape.Solids) == 1 and shape.Solids[0].isClosed()
    assert shape.Volume == pytest.approx(80e9)


def test_freecad_step_to_gmsh_volume(tmp_path):
    """Mesh one native STEP export twice and independently read both MSH files."""
    pytest.importorskip("FreeCAD")
    pytest.importorskip("gmsh")
    import meshio

    adapters.geometry_stage(GEOMETRY, tmp_path, [])
    counts = {}
    for size_m in (0.5, 2.0):
        name = f"hull-{size_m}.msh"
        spec = _spec(MESH, element_size_m=size_m, output_name=name)
        adapters.mesh_stage({**spec, "outputs": [name]}, tmp_path, [])

        mesh = meshio.read(tmp_path / name)
        cells = mesh.get_cells_type("tetra")
        assert len(cells) > 0
        counts[size_m] = len(cells)
        vertices = mesh.points[cells]
        np.testing.assert_allclose(vertices.min(axis=(0, 1)), [0, -2000, 0], atol=1e-7)
        np.testing.assert_allclose(vertices.max(axis=(0, 1)), [10000, 2000, 2000], atol=1e-7)

        # Signed tetrahedron volumes in mm³. The box is 10 × 4 × 2 = 80 m³.
        edges = vertices[:, 1:] - vertices[:, :1]
        volumes_mm3 = np.linalg.det(edges) / 6
        assert np.all(volumes_mm3 > 0)
        assert volumes_mm3.sum() / 1e9 == pytest.approx(80.0, rel=1e-9)

    # Cell counts can vary by mesher version, but refinement must add cells.
    assert counts[0.5] > counts[2.0]
