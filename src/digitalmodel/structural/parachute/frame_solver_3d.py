# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Small-displacement space frames with circular sections and rigid joints."""

from dataclasses import dataclass

import numpy as np

from .frame_geometry_3d import FrameGeometry3D
from .frame_solver import FrameElement2D


@dataclass
class FrameResult3D:
    """Global translations/rotations, global reactions and local end actions.

    Each vector has XYZ components followed by rotations or moments about XYZ.
    End actions act on the member, in start and end node order.
    """

    displacements: dict[int, np.ndarray]
    reactions: dict[int, np.ndarray]
    ends: dict[int, tuple[np.ndarray, np.ndarray]]


def _element(delta, member, material):
    length = np.linalg.norm(delta)
    area, inertia = member.section["A"], member.section["I"]
    young, shear = material["E_psi"], material["G_psi"]
    if not all(np.isfinite(v) and v > 0 for v in (length, area, inertia, young, shear)):
        raise ValueError(f"Invalid length, section or modulus for member {member.id}")

    x = delta / length
    up = (0, 0, 1) if abs(x[2]) < 0.99 else (0, 1, 0)
    y = np.cross(up, x)
    y /= np.linalg.norm(y)
    rotation = np.stack((x, y, np.cross(x, y)))
    transform = np.kron(np.eye(4), rotation)

    # Reuse the plane frame in XY. In XZ, positive slope is rotation about -Y.
    plane = FrameElement2D(member.id, 0, 1, 0, 0, length, 0, young, area, inertia)
    k = np.zeros((12, 12))
    xy = [0, 1, 5, 6, 7, 11]
    k[np.ix_(xy, xy)] = plane.local_stiffness()
    xz = [2, 4, 8, 10]
    reverse = np.diag([1, -1, 1, -1])
    bending = [1, 5, 7, 11]
    k[np.ix_(xz, xz)] = reverse @ k[np.ix_(bending, bending)] @ reverse
    # Circular shaft torsion constant J = 2 I.
    k[np.ix_([3, 9], [3, 9])] = (
        2 * shear * inertia / length * np.array([[1, -1], [-1, 1]])
    )
    return k, transform


def solve_frame_3d(frame: FrameGeometry3D, load_node: int, load) -> FrameResult3D:
    """Apply a nodal (Fx, Fy, Fz, Mx, My, Mz) in lbf and lbf in.

    Fixed and bolted nodes restrain all six DOFs. Bends use straight chords.
    Local X follows the member, local Y follows global Z cross X (global Y
    cross X for near-vertical members). Local Z completes a right-handed triad.
    """
    dofs = {n: np.arange(6 * i, 6 * i + 6) for i, n in enumerate(frame.nodes)}
    points = {i: np.array([n.x, n.y, n.z]) for i, n in frame.nodes.items()}
    supports = frame.fixed_node_ids() + frame.bolted_node_ids()
    if not supports or load_node not in dofs or load_node in supports:
        raise ValueError("A free load node and restrained supports are required")
    if not set(supports).issubset(dofs):
        raise ValueError("Unknown support node")
    if np.shape(load) != (6,) or not np.isfinite(load).all():
        raise ValueError("Expected six finite load components")

    force = np.zeros(6 * len(dofs))
    force[dofs[load_node]] = load
    stiffness = np.zeros((force.size, force.size))
    elements = {}
    neighbors = {n: set() for n in dofs}
    for member in frame.members:
        if member.id in elements:
            raise ValueError(f"Duplicate member id {member.id}")
        i, j = member.start_node, member.end_node
        if i not in dofs or j not in dofs:
            raise ValueError(f"Unknown node on member {member.id}")
        neighbors[i].add(j)
        neighbors[j].add(i)
        indices = np.concatenate((dofs[i], dofs[j]))
        k, transform = _element(points[j] - points[i], member, frame.material)
        stiffness[np.ix_(indices, indices)] += transform.T @ k @ transform
        elements[member.id] = indices, k, transform

    # A disconnected rigid body can return spurious finite displacements
    # when roundoff masks a singular stiffness matrix.
    reached = set(supports)
    pending = list(supports)
    while pending:
        adjacent = neighbors[pending.pop()] - reached
        reached.update(adjacent)
        pending.extend(adjacent)
    if len(reached) != len(dofs):
        raise ValueError(
            f"Frame has unrestrained nodes {sorted(dofs.keys() - reached)}"
        )

    free = np.ones(force.size, dtype=bool)
    for node in supports:
        free[dofs[node]] = False
    u = np.zeros_like(force)
    u[free] = np.linalg.solve(stiffness[np.ix_(free, free)], force[free])
    residual = stiffness @ u - force
    if not np.isfinite(residual).all() or np.max(
        np.abs(residual[free])
    ) > 1e-8 * np.max(np.abs(force)):
        raise ValueError("Frame solution does not satisfy joint equilibrium")
    ends = {}
    for key, (indices, k, transform) in elements.items():
        actions = k @ (transform @ u[indices])
        ends[key] = actions[:6], actions[6:]
    return FrameResult3D(
        displacements={n: u[d] for n, d in dofs.items()},
        reactions={n: residual[dofs[n]] for n in supports},
        ends=ends,
    )
