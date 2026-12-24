# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Tessellate the solids of a STEP file into outward triangles in metres.

The result is a ``CadGeometry`` that ``digitalmodel.cad.export`` writes as STL
or glTF. Triangles are chords of the exact B-rep surface, so curved faces are
approximated within the kernel's deflection limits; fidelity beyond those
limits and watertightness are NOT_EVALUATED.
"""

import math
import os

from digitalmodel.common import validate

from .models import CadGeometry, CadReadError, GeometryEntity, UnitDecision, normalized_geometry
from .step_check import _source, read_solid_shape


def tessellate_step(
    path: str | os.PathLike[str],
    linear_deflection_m: float,
    angular_deflection_rad: float = 0.5,
) -> CadGeometry:
    """Mesh every face of the STEP solids with OpenCASCADE ``BRepMesh``.

    Accepted input: ``path`` is a ``str`` or ``os.PathLike`` naming an existing
    file (else ``TypeError``, or ``CadReadError`` when absent);
    ``linear_deflection_m`` is a real, finite value > 0 (the largest chord to
    surface distance, metres); ``angular_deflection_rad`` is a real, finite
    value in (0, pi] (the largest angle between adjacent facet normals).
    Booleans, None, NaN, complex, text, datetime and timedelta values are
    refused with ``TypeError`` or ``ValueError``. Both limits are checked
    before the kernel is imported.

    The file's own length unit sets the scale (the kernel converts to metres).
    Each face keeps its own nodes, so edges shared by two faces repeat their
    points. Triangles on a reversed face are flipped so that every normal
    points out of the solid. A malformed file, a file with no solid, or a face
    the kernel cannot mesh raises ``CadReadError``.
    """
    source = _source(path)
    linear = validate.positive("linear_deflection_m", linear_deflection_m)
    angular = validate.in_range(
        "angular_deflection_rad", angular_deflection_rad, 0.0, math.pi, low_inclusive=False
    )
    shape = read_solid_shape(source)
    from OCP.BRep import BRep_Tool
    from OCP.BRepMesh import BRepMesh_IncrementalMesh
    from OCP.TopAbs import TopAbs_FACE, TopAbs_REVERSED
    from OCP.TopExp import TopExp_Explorer
    from OCP.TopLoc import TopLoc_Location
    from OCP.TopoDS import TopoDS

    BRepMesh_IncrementalMesh(shape, linear, False, angular, True)
    points: list[tuple[float, float, float]] = []
    entities: list[GeometryEntity] = []
    explorer = TopExp_Explorer(shape, TopAbs_FACE)
    while explorer.More():
        face = TopoDS.Face_s(explorer.Current())
        location = TopLoc_Location()
        triangulation = BRep_Tool.Triangulation_s(face, location)
        if triangulation is None:
            raise CadReadError("STEP face cannot be meshed")
        transform = location.Transformation()
        offset = len(points)
        for i in range(1, triangulation.NbNodes() + 1):
            node = triangulation.Node(i).Transformed(transform)
            points.append((node.X(), node.Y(), node.Z()))
        reversed_face = face.Orientation() == TopAbs_REVERSED
        for i in range(1, triangulation.NbTriangles() + 1):
            a, b, c = triangulation.Triangle(i).Get()
            if reversed_face:
                b, c = c, b
            entities.append(GeometryEntity("triangle", (offset + a - 1, offset + b - 1, offset + c - 1)))
        explorer.Next()
    return normalized_geometry(points, entities, UnitDecision("m", 1.0, "file"), "step")
