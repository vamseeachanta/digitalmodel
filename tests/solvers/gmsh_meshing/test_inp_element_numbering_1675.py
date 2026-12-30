"""Element numbers in the Gmsh INP export are unique across blocks (#1675).

CalculiX element numbers are global; two *ELEMENT blocks that both start at 1
give duplicate numbers. A volume mesh also carries the surface triangles Gmsh
generates on its boundary; written as CPS3 plane-stress elements they would
add skin stiffness to the solid, so a volume export writes the solid blocks
only. The mesh is a synthetic stand-in for ``_extract_mesh_data`` (no gmsh
needed): two C3D4 tetrahedra, one surface triangle and one line.
"""

import numpy as np

from digitalmodel.solvers.gmsh_meshing import mesh_generator
from digitalmodel.solvers.gmsh_meshing.mesh_generator import GMSHMeshGenerator

NODES = np.array([[0, 0, 0], [1, 0, 0], [0, 1, 0], [0, 0, 1], [1, 1, 1]], dtype=float)


def _generator(elements):
    gen = object.__new__(GMSHMeshGenerator)  # skip the gmsh check of __init__
    gen.initialized = True
    gen._extract_mesh_data = lambda: (NODES, elements)
    return gen


def _block(rows, dim):
    return {"tags": np.arange(len(rows)), "connectivity": np.array(rows), "dimension": dim}


def _element_ids(path):
    ids, types, inside = [], [], False
    for line in path.read_text().splitlines():
        if line.startswith("*"):
            inside = line.upper().startswith("*ELEMENT")
            if inside:
                types.append(line.upper().split("TYPE=")[1].split(",")[0])
            continue
        if inside and line.strip():
            ids.append(int(line.split(",")[0]))
    return ids, types


def test_volume_export_numbers_once_and_skips_surface_blocks(tmp_path):
    elements = {
        "Line 2": _block([[0, 1]], 1),
        "Triangle 3": _block([[0, 1, 2]], 2),
        "Tetrahedron 4": _block([[0, 1, 2, 3], [1, 2, 3, 4]], 3),
    }
    ids, types = _element_ids(_generator(elements).export_mesh_inp(str(tmp_path / "v.inp")))
    assert types == ["C3D4"]
    assert ids == [1, 2]


def test_explicit_skin_mapping_keeps_all_four_faces_of_a_tetrahedron(tmp_path):
    elements = {
        "Triangle 3": _block([[0, 2, 1], [0, 1, 3], [1, 2, 3], [2, 0, 3]], 2),
        "Tetrahedron 4": _block([[0, 1, 2, 3]], 3),
    }
    path = _generator(elements).export_mesh_inp(str(tmp_path / "skin.inp"), {"Triangle 3": "S3"})
    assert _element_ids(path) == ([1, 2, 3, 4], ["S3"])


def test_two_solid_blocks_continue_the_numbering(tmp_path):
    elements = {
        "Tetrahedron 4": _block([[0, 1, 2, 3]], 3),
        "Hexahedron 8": _block([[0, 1, 2, 3, 4, 0, 1, 2]], 3),
    }
    ids, types = _element_ids(_generator(elements).export_mesh_inp(str(tmp_path / "s.inp")))
    assert types == ["C3D4", "C3D8"]
    assert ids == [1, 2]
    assert len(set(ids)) == len(ids)


def test_shell_only_mesh_keeps_its_surface_elements(tmp_path):
    elements = {"Line 2": _block([[0, 1]], 1),
                "Triangle 3": _block([[0, 1, 2], [1, 2, 4]], 2)}
    ids, types = _element_ids(_generator(elements).export_mesh_inp(str(tmp_path / "p.inp")))
    assert types == ["CPS3"]
    assert ids == [1, 2]


def test_module_import_does_not_need_gmsh():
    assert hasattr(mesh_generator, "GMSH_AVAILABLE")
