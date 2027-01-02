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

# BRepMesh_IncrementalMesh raises Standard_NumericError below these limits
# (OCCT Precision::Confusion and Precision::Angular, cadquery-ocp 7.9.3).
MIN_LINEAR_DEFLECTION_M = 1e-7
MIN_ANGULAR_DEFLECTION_RAD = 1e-12


def tessellate_step(
    path: str | os.PathLike[str],
    linear_deflection_m: float,
    angular_deflection_rad: float = 0.5,
) -> CadGeometry:
    """Mesh every face of the STEP solids with OpenCASCADE ``BRepMesh``.

    Accepted input: ``path`` is a ``str`` or ``os.PathLike`` naming an existing
    file (else ``TypeError``, or ``CadReadError`` when absent);
    ``linear_deflection_m`` is a real, finite value >= 1e-7 (the largest chord
    to surface distance, metres); ``angular_deflection_rad`` is a real, finite
    value in [1e-12, pi] limiting the angle between successive polyline segments
    when tessellating an edge.
    The lower limits are the kernel's own (Precision::Confusion and
    Precision::Angular); smaller values raise ``ValueError``.
    Booleans, None, NaN, complex, text, datetime and timedelta values are
    refused with ``TypeError`` or ``ValueError``. Both limits are checked
    before the kernel is imported.

    The file's own length unit sets the scale (the kernel converts to metres).
    Each face keeps its own nodes, so edges shared by two faces repeat their
    points. Triangles on a reversed face are flipped so that every normal
    points out of the solid. Only faces that bound a solid are meshed: a free
    face or an open shell beside the solids is left out of the result. A
    malformed file, a file with no solid, or a face
    the kernel cannot mesh raises ``CadReadError``.
    """
    source = _source(path)
    linear = validate.positive("linear_deflection_m", linear_deflection_m)
    if linear < MIN_LINEAR_DEFLECTION_M:
        raise ValueError(
            f"linear_deflection_m must be >= {MIN_LINEAR_DEFLECTION_M}, got {linear!r}"
        )
    angular = validate.in_range(
        "angular_deflection_rad", angular_deflection_rad, MIN_ANGULAR_DEFLECTION_RAD, math.pi
    )
    shape = read_solid_shape(source)
    from OCP.BRep import BRep_Tool
    from OCP.BRepMesh import BRepMesh_IncrementalMesh
    from OCP.TopAbs import TopAbs_FACE, TopAbs_REVERSED, TopAbs_SOLID
    from OCP.TopExp import TopExp_Explorer
    from OCP.TopLoc import TopLoc_Location
    from OCP.TopoDS import TopoDS

    points: list[tuple[float, float, float]] = []
    entities: list[GeometryEntity] = []
    # Faces are taken solid by solid, so a free face or open shell in the same
    # file is not reported as the solid's surface (#6879 after-merge read).
    solids = TopExp_Explorer(shape, TopAbs_SOLID)
    while solids.More():
        solid = solids.Current()
        BRepMesh_IncrementalMesh(solid, linear, False, angular, True)
        explorer = TopExp_Explorer(solid, TopAbs_FACE)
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
                entities.append(
                    GeometryEntity("triangle", (offset + a - 1, offset + b - 1, offset + c - 1))
                )
            explorer.Next()
        solids.Next()
    return normalized_geometry(points, entities, UnitDecision("m", 1.0, "file"), "step")
