"""CalculiX node order of quadratic solids in the Gmsh INP export (#1675).

Gmsh and CalculiX order the mid-edge nodes of 10-node tetrahedra and 20-node
hexahedra differently (Gmsh reference manual, "Node ordering"; CalculiX
manual, element types C3D10 and C3D20). The check is geometric: on straight edges
each mid-edge node of a written element must lie at the midpoint of the
CalculiX edge it is listed for.
"""

import numpy as np
import pytest

try:
    import gmsh

    from digitalmodel.solvers.gmsh_meshing.mesh_generator import (
        GMSH_AVAILABLE,
        GMSHMeshGenerator,
    )
except (ImportError, OSError):
    GMSH_AVAILABLE = False

pytestmark = pytest.mark.skipif(not GMSH_AVAILABLE, reason="gmsh not available")

# Mid-edge nodes in CalculiX order, as zero-based corner pairs.
C3D10_EDGES = ((0, 1), (1, 2), (2, 0), (0, 3), (1, 3), (2, 3))
C3D20_EDGES = (
    (0, 1), (1, 2), (2, 3), (3, 0), (4, 5), (5, 6), (6, 7), (7, 4),
    (0, 4), (1, 5), (2, 6), (3, 7),
)


def _read_inp(path):
    nodes, blocks, current = {}, {}, None
    for line in path.read_text().splitlines():
        if line.startswith("*"):
            head = line.upper()
            current = ("NODE", None) if head.startswith("*NODE") and "NSET" not in head else None
            if head.startswith("*ELEMENT"):
                current = ("ELEMENT", head.split("TYPE=")[1].split(",")[0])
                blocks.setdefault(current[1], [])
            continue
        if current is None or not line.strip():
            continue
        values = [v.strip() for v in line.split(",")]
        if current[0] == "NODE":
            nodes[int(values[0])] = np.array([float(v) for v in values[1:4]])
        else:
            blocks[current[1]].append([int(v) for v in values[1:]])
    return nodes, blocks


def _max_midpoint_error(nodes, rows, edges):
    worst = []
    for k, (a, b) in enumerate(edges):
        n_corner = len(rows[0]) - len(edges)
        err = max(
            np.abs(nodes[r[n_corner + k]] - 0.5 * (nodes[r[a]] + nodes[r[b]])).max()
            for r in rows
        )
        worst.append(err)
    return worst


def test_tetrahedron_10_written_in_c3d10_order(tmp_path):
    with GMSHMeshGenerator() as gen:
        gen.generate_simple_box_mesh(dimensions=(2.0, 1.0, 1.0), element_size=0.5)
        gmsh.model.mesh.setOrder(2)
        path = gen.export_mesh_inp(str(tmp_path / "tet10.inp"))
    nodes, blocks = _read_inp(path)
    assert len(blocks["C3D10"]) > 20
    errors = _max_midpoint_error(nodes, blocks["C3D10"], C3D10_EDGES)
    assert max(errors) < 1e-8, [f"node {5 + k}: {e:.3g}" for k, e in enumerate(errors)]


def test_hexahedron_20_written_in_c3d20_order(tmp_path):
    with GMSHMeshGenerator() as gen:
        gen.initialize()
        gmsh.clear()
        gmsh.model.add("hex20")
        gmsh.model.occ.addBox(0, 0, 0, 2.0, 1.0, 1.0)
        gmsh.model.occ.synchronize()
        for dim, tag in gmsh.model.getEntities(1):
            gmsh.model.mesh.setTransfiniteCurve(tag, 3)
        for dim, tag in gmsh.model.getEntities(2):
            gmsh.model.mesh.setTransfiniteSurface(tag)
            gmsh.model.mesh.setRecombine(dim, tag)
        gmsh.model.mesh.setTransfiniteVolume(1)
        gmsh.option.setNumber("Mesh.SecondOrderIncomplete", 1)
        gmsh.model.mesh.generate(3)
        gmsh.model.mesh.setOrder(2)
        path = gen.export_mesh_inp(
            str(tmp_path / "hex20.inp"),
            element_type_map={"Hexahedron 20": "C3D20"},
        )
    nodes, blocks = _read_inp(path)
    assert len(blocks["C3D20"]) == 8
    errors = _max_midpoint_error(nodes, blocks["C3D20"], C3D20_EDGES)
    assert max(errors) < 1e-8, [f"node {9 + k}: {e:.3g}" for k, e in enumerate(errors)]
