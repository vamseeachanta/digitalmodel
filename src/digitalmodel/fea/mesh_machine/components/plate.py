"""Uniform S8R square mesh in the xy plane. All internal indices start at zero."""

from dataclasses import dataclass
from pathlib import Path

import numpy as np

from digitalmodel.fea.mesh_machine.schema import PlateCase
from digitalmodel.solvers.calculix import INPWriter

MESH_LADDER = (8, 16, 32)
SHELL = "ESHELL_S8R"


@dataclass(frozen=True)
class SquareMesh:
    case: PlateCase
    divisions: int
    nodes: np.ndarray
    elements: np.ndarray
    edge: list[int]
    center: int
    roller: int
    edge_midpoint: int  # (0, a/2), outward normal -x

    @property
    def h_mm(self) -> float:
        return self.case.length.mm / self.divisions

    def write_deck(self, path: Path) -> Path:
        """Restrain perimeter bending rotations only for the clamped case."""
        writer = INPWriter(
            self.nodes, {"Quadrilateral 8": {"connectivity": self.elements}}
        )
        case = self.case
        writer.add_material("PLATE", case.youngs_modulus.mpa, case.poissons_ratio)
        writer.add_shell_section(SHELL, "PLATE", case.design_thickness.mm)
        writer.add_node_set("EDGE", self.edge)
        writer.add_node_set("ORIGIN", [0])
        writer.add_node_set("ROLLER", [self.roller])
        writer.add_node_set("CENTER", [self.center])
        writer.add_step(output_2d=True, dat_stress_set=SHELL)
        writer.add_boundary_condition("EDGE", 3)
        if case.support == "clamped":
            # Hold the shell normal fixed. Leave drilling about z free.
            writer.add_boundary_condition("EDGE", 4)
            writer.add_boundary_condition("EDGE", 5)
        writer.add_boundary_condition("ORIGIN", 1)
        writer.add_boundary_condition("ORIGIN", 2)
        writer.add_boundary_condition("ROLLER", 2)
        writer.add_pressure(SHELL, case.pressure.mpa)
        return writer.write(path)


def square_mesh(case: PlateCase, divisions: int) -> SquareMesh:
    """Build shared corner and midside nodes with counterclockwise corners (+z)."""
    if case.length.mm != case.width.mm or case.support not in (
        "simply_supported",
        "clamped",
    ):
        raise ValueError("requires a simply supported or clamped square")
    if type(divisions) is not int or divisions <= 0 or divisions % 2:
        raise ValueError("positive even divisions required for a center node")
    end = 2 * divisions
    grid = [
        (i, j) for j in range(end + 1) for i in range(end + 1) if not (i % 2 and j % 2)
    ]
    ids = {point: index for index, point in enumerate(grid)}
    half = case.length.mm / end
    nodes = np.array([(i * half, j * half, 0.0) for i, j in grid])
    edge = [ids[i, j] for i, j in grid if i in (0, end) or j in (0, end)]
    offsets = ((0, 0), (2, 0), (2, 2), (0, 2), (1, 0), (2, 1), (1, 2), (0, 1))
    elements = np.array(
        [
            [ids[i + di, j + dj] for di, dj in offsets]
            for j in range(0, end, 2)
            for i in range(0, end, 2)
        ]
    )
    return SquareMesh(
        case,
        divisions,
        nodes,
        elements,
        edge,
        ids[divisions, divisions],
        ids[end, 0],
        ids[0, divisions],
    )
