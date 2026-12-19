# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Independent balance and elastic response checks for circular beam members."""

import numpy as np
import pytest

from digitalmodel.structural.parachute.frame_geometry_3d import (
    Connection,
    FrameGeometry3D,
    Member3D,
    Node3D,
    build_gt1r_frame_3d,
)
from digitalmodel.structural.parachute.frame_solver_3d import solve_frame_3d


def test_cantilever_axial_biaxial_bending_and_torsion():
    length, area, inertia = 12.0, 2.0, 0.5
    young, shear = 30e6, 12e6
    frame = FrameGeometry3D(
        nodes={
            8: Node3D(8, 0, 0, 0, "root", "test"),
            3: Node3D(3, length, 0, 0, "tip", "test"),
        },
        members=[Member3D(19, 8, 3, "beam", "test", {"A": area, "I": inertia})],
        connections=[Connection(8, "root", "fixed", "")],
        material={"E_psi": young, "G_psi": shear},
    )
    result = solve_frame_3d(frame, 3, (50, -100, 200, 30, 0, 0))
    flex = length**3 / (3 * young * inertia)
    slope = length**2 / (2 * young * inertia)
    assert result.displacements[3] == pytest.approx(
        (
            50 * length / (young * area),
            -100 * flex,
            200 * flex,
            30 * length / (shear * 2 * inertia),
            -200 * slope,
            -100 * slope,
        )
    )
    root = (-50, 100, -200, -30, 2400, 1200)
    assert result.reactions[8] == pytest.approx(root)
    assert result.ends[19][0] == pytest.approx(root)
    assert result.ends[19][1] == pytest.approx((50, -100, 200, 30, 0, 0))


def test_bracket_load_reaches_each_mount_and_balances_at_every_joint():
    frame = build_gt1r_frame_3d()
    applied = np.array([0, -37966, 0, 0, 0, 0])
    result = solve_frame_3d(frame, 1, applied)
    # Rounded reactions from the existing single-canopy example, WRK-1364.
    for node, xyz in {
        7: (4790, 16544, 1513),
        10: (-4790, 16544, 1513),
        12: (6427, 2439, -1513),
        14: (-6427, 2439, -1513),
    }.items():
        assert result.reactions[node][:3] == pytest.approx(xyz, abs=0.5)

    points = {n.id: np.array([n.x, n.y, n.z]) for n in frame.nodes.values()}
    external = {1: applied, **result.reactions}
    forces, moments = np.zeros(3), np.zeros(3)
    for n, action in external.items():
        forces += action[:3]
        moments += action[3:] + np.cross(points[n], action[:3])
    np.testing.assert_allclose([forces, moments], 0, atol=1e-6)

    joints = {n: np.zeros((2, 3)) for n in points}
    for m in frame.members:
        span = points[m.end_node] - points[m.start_node]
        x = span / np.linalg.norm(span)
        y = np.array([-x[1], x[0], 0]) / np.hypot(x[0], x[1])
        axes = np.stack([x, y, np.cross(x, y)])
        a, b = (end.reshape(2, 3) @ axes for end in result.ends[m.id])
        joints[m.start_node] += a
        joints[m.end_node] += b
        np.testing.assert_allclose(a[0] + b[0], 0, atol=1e-7)
        np.testing.assert_allclose(a[1] + b[1] + np.cross(span, b[0]), 0, atol=1e-7)
    for node, action in joints.items():
        np.testing.assert_allclose(action.ravel(), external.get(node, 0), atol=1e-7)


def test_duplicate_member_cannot_drop_forces_from_report():
    frame = build_gt1r_frame_3d()
    frame.members[1].id = frame.members[0].id
    with pytest.raises(ValueError, match="Duplicate member"):
        solve_frame_3d(frame, 1, (0, -1, 0, 0, 0, 0))


def test_unrestrained_component_is_rejected():
    frame = build_gt1r_frame_3d()
    frame.nodes[90] = Node3D(90, 0, 0, 5, "orphan", "test")
    frame.nodes[91] = Node3D(91, 0, 0, 9, "vertical", "test")
    frame.members.append(
        Member3D(90, 90, 91, "orphan", "test", frame.members[0].section)
    )
    with pytest.raises(ValueError, match="unrestrained"):
        solve_frame_3d(frame, 1, (0, -1, 0, 0, 0, 0))
