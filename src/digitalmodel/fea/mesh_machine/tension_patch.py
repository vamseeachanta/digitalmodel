"""Affine displacement transfer for the homogeneous tension patch in #5585.

All coordinates and displacements use the same global Cartesian frame in mm.
Only the two interior cut pairs of this benchmark are supported. Nozzle
cut-boundary sensitivity and applicability to curves are not established.
"""

from dataclasses import dataclass
from pathlib import Path

import numpy as np

from digitalmodel.solvers.calculix import INPWriter

# C3D8 corner order on a unit brick, counterclockwise around +z.
_CORNERS = np.array(
    [
        (0, 0, 0),
        (1, 0, 0),
        (1, 1, 0),
        (0, 1, 0),
        (0, 0, 1),
        (1, 0, 1),
        (1, 1, 1),
        (0, 1, 1),
    ]
)
_GLOBAL_STEP = (30, 10, 10)


@dataclass(frozen=True)
class Block:
    """Zero-based arrays in INPWriter order."""

    nodes: np.ndarray
    elements: np.ndarray

    def face(self, axis: int, coordinate: float) -> list[int]:
        return np.flatnonzero(self.nodes[:, axis] == coordinate).tolist()

    def writer(self, force_sets: tuple[str, ...]) -> INPWriter:
        writer = INPWriter(
            self.nodes, {"Hexahedron 8": {"connectivity": self.elements}}
        )
        writer.add_material("BLOCK", 200000.0, 0.3)
        writer.add_solid_section("EALL", "BLOCK")
        writer.add_node_set("LEFT", self.face(0, self.nodes[:, 0].min()))
        writer.add_node_set("RIGHT", self.face(0, self.nodes[:, 0].max()))
        writer.add_step(dat_stress_set="EALL", dat_force_sets=force_sets)
        return writer


def _block(left: int, right: int, step: tuple[int, int, int]) -> Block:
    shape = ((right - left) // step[0] + 1, 10 // step[1] + 1, 10 // step[2] + 1)
    nodes = np.array(list(np.ndindex(shape))) * step + (left, 0, 0)
    origins = np.array(list(np.ndindex(tuple(n - 1 for n in shape))))
    indices = origins[:, None, :] + _CORNERS
    elements = np.ravel_multi_index(indices.transpose(2, 0, 1), shape)
    nodes.setflags(write=False)
    elements.setflags(write=False)
    return Block(nodes, elements)


GLOBAL = _block(0, 300, _GLOBAL_STEP)


def write_global(path: Path) -> Path:
    """Apply uniform end traction and allow unrestrained Poisson contraction."""
    writer = GLOBAL.writer(("LEFT",))
    writer.add_node_set("YMIN", GLOBAL.face(1, 0))
    writer.add_node_set("ZMIN", GLOBAL.face(2, 0))
    writer.add_boundary_condition("LEFT", 1)
    writer.add_boundary_condition("YMIN", 2)
    writer.add_boundary_condition("ZMIN", 3)
    writer.add_load("RIGHT", "cload", 100.0 * 10 * 10 / 4)
    return writer.write(path)


@dataclass(frozen=True)
class CutNode:
    """One-based local node and source element IDs as written in the decks."""

    node_id: int
    parent_element: int
    u_mm: tuple[float, float, float]


@dataclass(frozen=True)
class Transfer:
    cut_x_mm: tuple[int, int]
    mesh: Block
    mapped: tuple[CutNode, ...]

    @property
    def cut_ids(self) -> set[int]:
        return {i + 1 for x in self.cut_x_mm for i in self.mesh.face(0, x)}

    @property
    def coverage(self) -> float:
        required = self.cut_ids
        return len(required.intersection(row.node_id for row in self.mapped)) / len(
            required
        )

    def write_deck(self, path: Path) -> Path:
        """Drive both end faces by displacement alone. Leave all sides free."""
        if (
            self.coverage != 1
            or len(self.mapped) != len(self.cut_ids)
            or any(len(row.u_mm) != 3 for row in self.mapped)
        ):
            raise ValueError("incomplete or duplicate cut coverage")
        writer = self.mesh.writer(("LEFT", "RIGHT"))
        for row in self.mapped:
            name = f"CUT{row.node_id}"
            writer.add_node_set(name, [row.node_id - 1])
            for dof, value in enumerate(row.u_mm, 1):
                writer.add_boundary_condition(name, dof, value)
        return writer.write(path)


def map_cuts(global_u_mm: np.ndarray, cut_x_mm: tuple[int, int]) -> Transfer:
    """Interpolate all three nodal components from GLOBAL in deck node order.

    The source is a single row of axis-aligned C3D8s along x. Each shape
    function is the product of three linear weights in unit coordinates.
    """
    if cut_x_mm not in ((100, 200), (70, 230)) or any(
        type(x) is not int for x in cut_x_mm
    ):
        raise ValueError("expected the reference or enlarged tension patch cuts")
    u = np.asarray(global_u_mm, dtype=float)
    if u.shape != GLOBAL.nodes.shape or not np.isfinite(u).all():
        raise ValueError("complete finite global nodal displacements required")
    mesh = _block(*cut_x_mm, (5, 5, 5))
    mapped = []
    for x in cut_x_mm:
        parent = x // _GLOBAL_STEP[0]
        corners = GLOBAL.elements[parent]
        origin = GLOBAL.nodes[corners[0]]
        for i in mesh.face(0, x):
            local = (mesh.nodes[i] - origin) / _GLOBAL_STEP
            if np.any((local < 0) | (local > 1)):
                raise ValueError("cut node outside source element")
            weights = np.prod(np.where(_CORNERS, local, 1 - local), axis=1)
            displacement = weights @ u[corners]
            mapped.append(CutNode(i + 1, parent + 1, tuple(map(float, displacement))))
    return Transfer(cut_x_mm, mesh, tuple(mapped))
