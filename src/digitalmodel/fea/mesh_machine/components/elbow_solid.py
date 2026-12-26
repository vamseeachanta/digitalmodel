"""C3D20 solid mesh of a 90 degree elbow with straight tangents (#6444).

Same layout as :func:`~digitalmodel.fea.mesh_machine.components.elbow.elbow_mesh`:
the bend lies in the xy plane about z, the first tangent runs along +y at
x = R, the second along -x at y = R, and theta = 0 is the extrados. The wall
runs from pipe_radius - thickness/2 to pipe_radius + thickness/2, so the shell
and solid meshes share one mid-surface. Elements are 20-node bricks in the
CalculiX/Abaqus node order with local axes (along the pipe, around the ring,
outward through the wall), a right-handed set, so every Jacobian is positive.
All indices start at zero.

Accepted input: bend and pipe (mid-surface) radii and thickness finite and
positive; thickness below twice the pipe radius and pipe_radius + thickness/2
below the bend radius; tangent length finite and non-negative; division counts
plain or NumPy integers (not booleans), with the rules of ``elbow_mesh`` and
``through_thickness`` at least 1.
"""

import math
from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import non_negative, positive

from .elbow import _count, _stations

# (along, around, through) half-step offsets of the 20 nodes, CalculiX order.
_C3D20 = (
    (0, 0, 0), (2, 0, 0), (2, 2, 0), (0, 2, 0),
    (0, 0, 2), (2, 0, 2), (2, 2, 2), (0, 2, 2),
    (1, 0, 0), (2, 1, 0), (1, 2, 0), (0, 1, 0),
    (1, 0, 2), (2, 1, 2), (1, 2, 2), (0, 1, 2),
    (0, 0, 1), (2, 0, 1), (2, 2, 1), (0, 2, 1),
)


@dataclass(frozen=True)
class ElbowSolidMesh:
    nodes: np.ndarray
    elements: np.ndarray
    start_face: list[int]  # free end of the first tangent
    end_face: list[int]  # free end of the second tangent
    mid_bend_outer: list[int]  # outer surface at 45 degrees, theta ascending


def elbow_solid_mesh(
    bend_radius: float,
    pipe_radius: float,
    thickness: float,
    *,
    circumferential: int = 16,
    along_bend: int = 8,
    through_thickness: int = 2,
    tangent_length: float = 0.0,
    along_tangent: int = 0,
) -> ElbowSolidMesh:
    """Build shared corner and midside nodes through the elbow wall."""
    big_r = positive("bend_radius", bend_radius)
    r = positive("pipe_radius", pipe_radius)
    t = positive("thickness", thickness)
    if t >= 2 * r:
        raise ValueError("thickness must be below twice the pipe_radius")
    if r + t / 2 >= big_r:
        raise ValueError("pipe_radius + thickness/2 must be below bend_radius")
    length = non_negative("tangent_length", tangent_length)
    nc = _count("circumferential", circumferential, 4)
    nb = _count("along_bend", along_bend, 2)
    nl = _count("through_thickness", through_thickness, 1)
    nt = _count("along_tangent", along_tangent, 0)
    if nc % 2 or nb % 2:
        raise ValueError("circumferential and along_bend must be even")
    if (length == 0) != (nt == 0):
        raise ValueError("along_tangent must be zero exactly when tangent_length is")

    stations = _stations(big_r, length, nb, nt)
    around, layers = 2 * nc, 2 * nl + 1
    ids: dict[tuple[int, int, int], int] = {}
    points = []
    for i, (centre, radial) in enumerate(stations):
        for m in range(layers):
            rho = r - t / 2 + m * t / (2 * nl)
            for j in range(around):
                if (i % 2) + (m % 2) + (j % 2) > 1:
                    continue  # no node at a face or body centre
                c, s = math.cos(j * math.pi / nc), math.sin(j * math.pi / nc)
                ids[i, j, m] = len(points)
                points.append(
                    (
                        centre[0] + rho * c * radial[0],
                        centre[1] + rho * c * radial[1],
                        centre[2] + rho * s,
                    )
                )

    elements = [
        [ids[i + di, (j + dj) % around, m + dm] for di, dj, dm in _C3D20]
        for i in range(0, len(stations) - 1, 2)
        for j in range(0, around, 2)
        for m in range(0, layers - 1, 2)
    ]
    last, mid = len(stations) - 1, 2 * nt + nb
    return ElbowSolidMesh(
        np.array(points),
        np.array(elements),
        [n for (i, _, _), n in ids.items() if i == 0],
        [n for (i, _, _), n in ids.items() if i == last],
        [ids[mid, j, layers - 1] for j in range(around)],
    )
