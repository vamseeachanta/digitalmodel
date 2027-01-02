# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Fill a STEP solid with gmsh tetrahedra and write a CalculiX/Abaqus input.

``mesh_step_tetra`` takes the outward triangles of ``tessellate_step`` as a
gmsh discrete surface, merges coincident nodes and fills the enclosed volume
with linear tetrahedra. ``write_c3d4_inp`` writes nodes and elements only
(``*NODE``, ``*ELEMENT, TYPE=C3D4``); material, section, boundary and step
cards are left to the analysis deck. Mesh quality and fidelity beyond the
facet chords are NOT_EVALUATED.
"""

import os
from pathlib import Path

import numpy as np

from digitalmodel.common import validate

from .models import CadReadError
from .step_mesh import tessellate_step


def _mesh_arrays(nodes: object, tets: object) -> tuple[np.ndarray, np.ndarray]:
    points = validate.finite_values("nodes", nodes)
    if points.ndim != 2 or points.shape[1] != 3 or len(points) == 0:
        raise ValueError(f"nodes must have shape (n, 3) with n >= 1, got {points.shape}")
    if not isinstance(tets, np.ndarray):
        # Mixed integer/boolean lists lose their boolean type in np.asarray.
        if any(isinstance(i, (bool, np.bool_)) for i in np.asarray(tets, dtype=object).flat):
            raise TypeError("tets must not contain booleans")
        if np.ma.is_masked(np.ma.asarray(tets)):
            raise ValueError("tets must not contain masked indices")
    elements = np.asarray(tets)
    if np.ma.isMaskedArray(tets) or elements.dtype.kind not in "iu":
        raise TypeError(f"tets must be an integer array, got dtype {elements.dtype}")
    if elements.ndim != 2 or elements.shape[1] != 4 or len(elements) == 0:
        raise ValueError(f"tets must have shape (m, 4) with m >= 1, got {elements.shape}")
    elements = elements.astype(np.int64)
    if elements.min() < 0 or elements.max() >= len(points):
        raise ValueError("tets index a node outside nodes")
    return points, elements


def tet_volumes(nodes: np.ndarray, tets: np.ndarray) -> np.ndarray:
    """Signed volume of each tetrahedron, (b - a) x (c - a) . (d - a) / 6."""
    return _signed_volumes(*_mesh_arrays(nodes, tets))


def _signed_volumes(nodes: np.ndarray, tets: np.ndarray) -> np.ndarray:
    a, b, c, d = (nodes[tets[:, k]] for k in range(4))
    u, v, w = b - a, c - a, d - a
    det = np.einsum("ij,ij->i", np.cross(u, v), w)
    # Bound roundoff by the sum of absolute determinant products. A sign
    # inside this bound cannot establish a positive element orientation.
    products = np.abs(u * np.roll(v, -1, axis=1)) + np.abs(v * np.roll(u, -1, axis=1))
    scale = np.einsum("ij,ij->i", products, np.abs(np.roll(w, 1, axis=1)))
    return np.where(np.abs(det) <= 8 * np.finfo(float).eps * scale, 0.0, det / 6.0)


def _surface_volume(points: np.ndarray, triangles: np.ndarray) -> float:
    # A closed surface has the same volume about any common origin.
    points = np.asarray(points, dtype=float)
    points = points - points[triangles[0, 0]]
    a, b, c = (points[triangles[:, k]] for k in range(3))
    return float(np.einsum("ij,ij->i", a, np.cross(b, c)).sum() / 6.0)


def mesh_step_tetra(
    path: str | os.PathLike[str],
    linear_deflection_m: float,
    angular_deflection_rad: float = 0.5,
) -> tuple[np.ndarray, np.ndarray]:
    """Return ``(nodes, tets)``: node coordinates in metres, shape (n, 3), and
    zero-based C3D4 connectivity, shape (m, 4), every element of positive volume.

    Accepted input is that of ``tessellate_step`` (``path`` names an existing
    STEP file; ``linear_deflection_m`` real, finite, >= 1e-7;
    ``angular_deflection_rad`` real, finite, in [1e-12, pi]); both limits are
    checked before any kernel is imported. The gmsh Python API (the ``cfd``
    extra) is imported only here. Nodes come from the surface facets, so the
    tetrahedra fill the faceted solid: their volume sum must equal the
    divergence-theorem volume of the facets within 1e-9 (relative), else
    ``CadReadError``. Triangles with two exactly coincident corners (left by
    the tessellation at a pole or apex, e.g. of a sphere or cone) are dropped
    first; they enclose no volume. All solids go into one surface loop, so a
    closed internal cavity or a nested solid is refused by the volume check,
    and coincident nodes of separate solids are merged (two cubes touching on
    an edge share its nodes). A volume gmsh cannot fill also raises
    ``CadReadError``. When the caller has already initialised gmsh, its option
    settings apply (``Mesh.ElementOrder`` 2 gives no C3D4 and is refused) and
    ``General.Terminal`` is left at 0.
    """
    geometry = tessellate_step(path, linear_deflection_m, angular_deflection_rad)
    try:
        import gmsh
    except ImportError as exc:
        raise ImportError("gmsh meshing requires digitalmodel[cfd] (the gmsh Python API)") from exc
    points = np.array(geometry.points, dtype=float)
    triangles = np.array([e.indices for e in geometry.entities], dtype=np.int64)
    # BRepMesh leaves zero-area triangles at a pole or apex (sphere, cone, dome):
    # two corners are the same point, so after the node merge the triangle would
    # repeat a node and gmsh refuses the volume. They bound nothing; drop them.
    a, b, c = (points[triangles[:, k]] for k in range(3))
    degenerate = (a == b).all(axis=1) | (b == c).all(axis=1) | (c == a).all(axis=1)
    triangles = triangles[~degenerate]
    started = not gmsh.isInitialized()
    if started:
        gmsh.initialize(readConfigFiles=False)
    try:
        gmsh.option.setNumber("General.Terminal", 0)
        gmsh.model.add("step_volume")
        surface = gmsh.model.addDiscreteEntity(2)
        gmsh.model.mesh.addNodes(2, surface, list(range(1, len(points) + 1)), points.ravel().tolist())
        gmsh.model.mesh.addElementsByType(
            surface, 2, list(range(1, len(triangles) + 1)), (triangles + 1).ravel().tolist()
        )
        gmsh.model.mesh.removeDuplicateNodes()
        loop = gmsh.model.geo.addSurfaceLoop([surface])
        gmsh.model.geo.addVolume([loop])
        gmsh.model.geo.synchronize()
        try:
            gmsh.model.mesh.generate(3)
        except Exception as exc:  # gmsh raises bare Exception
            raise CadReadError("gmsh cannot fill the STEP solid with tetrahedra") from exc
        tags, coords, _ = gmsh.model.mesh.getNodes()
        _, connectivity = gmsh.model.mesh.getElementsByType(4)
    finally:
        gmsh.model.remove()
        if started:
            gmsh.finalize()
    order = np.argsort(tags)
    nodes = coords.reshape(-1, 3)[order]
    tets = np.searchsorted(tags[order], connectivity).reshape(-1, 4).astype(np.int64)
    volumes = tet_volumes(nodes, tets)
    expected = _surface_volume(points, triangles)
    if len(tets) == 0 or volumes.min() <= 0.0 or not np.isclose(volumes.sum(), expected, rtol=1e-9, atol=0.0):
        raise CadReadError("gmsh tetrahedra do not fill the faceted STEP solid")
    return nodes, tets


def write_c3d4_inp(nodes: object, tets: object, destination: str | os.PathLike[str]) -> dict:
    """Write ``*NODE`` and ``*ELEMENT, TYPE=C3D4, ELSET=EALL`` cards; return counts.

    Accepted input: ``nodes`` is an (n, 3) array of finite real coordinates
    (checked with ``validate.finite_values``: NaN, infinity, booleans, complex,
    masked, time and text entries are refused); ``tets`` is an (m, 4) array of
    integers (any NumPy integer dtype) indexing ``nodes`` from zero, each
    element of positive signed volume (C3D4 node order); m >= 1. Anything else
    raises ``TypeError`` or ``ValueError`` before the file is written. Nodes and
    elements are numbered from 1 in array order, with 17 significant digits so
    binary64 coordinates read back exactly.
    """
    points, elements = _mesh_arrays(nodes, tets)
    if not (_signed_volumes(points, elements) > 0.0).all():
        raise ValueError("every C3D4 element must have positive volume")
    lines = ["*HEADING", "digitalmodel cad mesh; units m", "*NODE"]
    lines += [f"{i}, {x:.17g}, {y:.17g}, {z:.17g}" for i, (x, y, z) in enumerate(points, 1)]
    lines.append("*ELEMENT, TYPE=C3D4, ELSET=EALL")
    lines += [f"{i}, " + ", ".join(str(n + 1) for n in tet) for i, tet in enumerate(elements, 1)]
    Path(destination).write_text("\n".join(lines) + "\n", encoding="ascii")
    return {"nodes": len(points), "elements": len(elements), "units": "m"}
