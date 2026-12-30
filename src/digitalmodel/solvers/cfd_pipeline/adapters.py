"""Geometry and mesh stage adapters for :func:`run_pipeline` (#9053, slice 2 of #155).

Each adapter has the slice 1 stage signature ``stage(spec, work_dir, upstream)``
and writes its one declared output inside ``work_dir``. With ``dry_run=True``
it validates the inputs and returns the stage arguments in metres without importing
FreeCAD or gmsh.

Geometry ``inputs``: ``length_m``, ``beam_m``, ``depth_m`` (each real, finite,
> 0, in metres). FreeCAD builds a closed box in millimetres, centred on
y = 0 and extending from the keel at z = 0 to the deck, and exports it to STEP.

Mesh ``inputs``: ``geometry_file`` (relative path inside ``work_dir``, an
existing non-empty file), ``element_size_m`` (real, finite, > 0, metres) and
``output_name`` (the single declared output). Meshed by
``GMSHMeshGenerator.generate_mesh_from_step`` and saved as Gmsh MSH with
node coordinates in millimetres.

Unknown or missing input keys are refused. No new engineering method.
"""

from __future__ import annotations

from math import isclose
from pathlib import Path
from typing import Any

from digitalmodel.common.validate import positive

from .pipeline import _check_keys, _output_path

MM_PER_M = 1000.0  # FreeCAD internal units and Gmsh default STEP import units
GEOMETRY_INPUTS = {"length_m", "beam_m", "depth_m"}
MESH_INPUTS = {"geometry_file", "element_size_m", "output_name"}


def box_profile(length: float, beam: float, depth: float):
    """Box hull profile: end stations with constant half-breadth from keel to deck."""
    from digitalmodel.hydrodynamics.hull_library.profile_schema import (
        HullProfile,
        HullStation,
        HullType,
    )

    length = positive("length", length)
    beam = positive("beam", beam)
    depth = positive("depth", depth)
    offsets = [(0.0, beam / 2), (depth, beam / 2)]
    return HullProfile(
        name="box", hull_type=HullType.BARGE, source="cfd_pipeline box adapter",
        stations=[HullStation(x_position=x, waterline_offsets=offsets) for x in (0.0, length)],
        length_bp=length, beam=beam, draft=depth, depth=depth,
    )


def _single_output(spec: dict, work_dir: Path) -> Path:
    outputs = spec["outputs"]
    if not isinstance(outputs, list) or len(outputs) != 1:
        raise ValueError(f"{spec['name']}: exactly one declared output is required")
    return Path(work_dir) / _output_path(spec["name"], outputs[0])


def geometry_stage(spec: dict, work_dir: Path, upstream: list, *, dry_run: bool = False) -> Any:
    """Export a box hull STEP file to the declared output."""
    inputs = spec["inputs"]
    _check_keys("geometry.inputs", inputs, GEOMETRY_INPUTS)
    length = positive("length_m", inputs["length_m"])
    beam = positive("beam_m", inputs["beam_m"])
    depth = positive("depth_m", inputs["depth_m"])
    path = _single_output(spec, work_dir)
    call = {"length_bp": length, "beam": beam, "depth": depth, "draft": depth, "path": path}
    if dry_run:
        return call
    _run_hull_export(length, beam, depth, path)
    return call


def mesh_stage(spec: dict, work_dir: Path, upstream: list, *, dry_run: bool = False) -> Any:
    """Mesh the geometry file with gmsh and save the declared MSH output."""
    inputs = spec["inputs"]
    _check_keys("mesh.inputs", inputs, MESH_INPUTS)
    size = positive("element_size_m", inputs["element_size_m"])
    path = _single_output(spec, work_dir)
    if inputs["output_name"] != spec["outputs"][0]:
        raise ValueError(
            f"mesh: output_name {inputs['output_name']!r} is not in declared outputs {spec['outputs']}"
        )
    step = Path(work_dir) / _output_path("mesh", inputs["geometry_file"])
    if not step.is_file():
        raise FileNotFoundError(f"mesh: geometry file {inputs['geometry_file']} not found")
    if path.suffix.lower() != ".msh" or (path.exists() and path.samefile(step)):
        raise ValueError("mesh: declare an MSH output distinct from the geometry file")
    if step.stat().st_size == 0:
        raise ValueError(f"mesh: geometry file {inputs['geometry_file']} is empty")
    call = {"step_file": step, "element_size": size, "path": path}
    if dry_run:
        return call
    _run_mesher(step, size, path)
    return call


def _run_hull_export(length: float, beam: float, depth: float, path: Path) -> None:
    try:
        import FreeCAD
        import Part
    except ImportError as exc:
        raise RuntimeError("FreeCAD is not available; STEP export not written") from exc

    # Keep the profile centreline at y = 0 and the keel at z = 0.
    x, y, z = (dimension * MM_PER_M for dimension in (length, beam, depth))
    solid = Part.makeBox(x, y, z, FreeCAD.Vector(0, -y / 2, 0))
    if not solid.isValid() or not solid.isClosed() or not isclose(solid.Volume, x * y * z):
        raise RuntimeError("FreeCAD did not build a closed solid of the requested volume")
    path.parent.mkdir(parents=True, exist_ok=True)
    solid.exportStep(str(path))


def _run_mesher(step: Path, size: float, path: Path) -> None:
    from digitalmodel.solvers.gmsh_meshing.mesh_generator import GMSHMeshGenerator

    path.parent.mkdir(parents=True, exist_ok=True)
    with GMSHMeshGenerator() as gen:
        mesh = gen.generate_mesh_from_step(str(step), element_size=size * MM_PER_M)
        if not any(group["dimension"] == 3 and group["connectivity"].size
                   for group in mesh["elements"].values()):
            raise RuntimeError("mesh: no volume elements generated")
        gen.save_mesh_msh(str(path))
