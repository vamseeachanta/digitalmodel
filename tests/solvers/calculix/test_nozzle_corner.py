"""Analytic checks of the corner and ring diagnostics."""

import shutil

import numpy as np
import pytest

from examples.calculix.nozzle_corner import (
    convergence,
    pressure_metrics,
    ring_torque,
)
from examples.calculix.nozzle_vessel import Vessel, mesh, solve


def test_halving_distinguishes_a_singular_field_from_a_finite_limit():
    h = np.array([2, 1, 0.5])
    # f = 100 + 4h^2. Richardson correction is -1 on the fine grid.
    p, gci, limit = convergence(h, 100 + 4 * h**2)
    assert (p, gci, limit) == pytest.approx((2, 125 / 101, 100))
    # A divergent inverse square root has no finite Richardson limit.
    p, gci, limit = convergence(h, 10 + 1 / np.sqrt(h))
    assert p == pytest.approx(-0.5)
    assert gci is None and limit is None
    assert convergence(h, [1, 3, 2]) == (None, None, None)
    with pytest.raises(ValueError, match="ratio two"):
        convergence([3, 2, 1], [2, 4, 5])


def test_point_residual_and_linearized_tensor_are_distinct():
    # Linear interpolation between uniaxial stresses (0, 0, 120) MPa.
    # Triangle area = 300 N/mm, centroid 10/3 mm outside midwall,
    # bending = 6 * 1000 / 10^2 = 60 MPa at the OD.
    xyz = np.array([[50, 0, 500], [50, 0, 505], [50, 0, 510]], float)
    # The ring maximum can lie away from the classification line.
    xyz = np.vstack([xyz, [0, 50, np.sqrt(510**2 - 50**2)]])
    result = {
        "stresses": {
            i: dict(sxx=s, syy=0, szz=0, sxy=0, syz=0, szx=0)
            for i, s in enumerate([0, 0, 120, -150], 1)
        }
    }
    assert pressure_metrics(Vessel(), xyz, result) == pytest.approx(
        {"edge max": 150, "point": 120, "residual": 30, "membrane": 30, "combined": 90}
    )


def test_ring_integrates_signed_traction_with_the_actual_cut_height():
    # Three rays at 0, 45 and 90 degrees. At 45 degrees rotated shear
    # comes entirely from the difference between the two normal stresses.
    xyz, stresses = [], {}
    for angle, (xx, yy, xy) in zip(
        [0, np.pi / 4, np.pi / 2], [(0, 0, -1), (1, -1, 0), (0, 0, 1)]
    ):
        x, y = 50 * np.cos(angle), 50 * np.sin(angle)
        bottom, top = np.sqrt(np.array([500, 510]) ** 2 - y**2)
        for z in [bottom, top]:
            xyz.append([x, y, z])
            # Resultant = 20 N/mm at every angle.
            scale = 20 / (top - bottom)
            stresses[len(xyz)] = dict(
                sxx=xx * scale, syy=yy * scale, sxy=xy * scale, szz=0, syz=0, szx=0
            )
    result = {"stresses": stresses}
    torque = ring_torque(Vessel(), np.array(xyz), result, radius=50, sectors=2)
    assert torque == pytest.approx(20 * 2 * np.pi * 50**2)
    # Reverse every tensor: equilibrium must reverse, not take absolute shear.
    reverse = {"stresses": {i: {k: -s for k, s in row.items()}
                            for i, row in stresses.items()}}
    assert ring_torque(Vessel(), np.array(xyz), reverse, 50, 2) == pytest.approx(-torque)
    # Full moment = circumference * wall resultant * radius = 100000*pi N mm.
    assert torque == pytest.approx(100000 * np.pi)
    with pytest.raises(ValueError, match="cut"):
        ring_torque(Vessel(), np.array(xyz[:-1]), result, radius=50, sectors=2)


native = pytest.mark.skipif(
    not (shutil.which("ccx") and shutil.which("gmsh")),
    reason="Requires Gmsh and CalculiX",
)


@native
def test_shell_cut_recovers_applied_torque(tmp_path):
    v = Vessel()
    xyz, cells = mesh(tmp_path, v, 2, splits=1)
    result = solve(tmp_path, v, xyz, cells, external=("MT", -1e6))
    # Moment equilibrium on a cut one thickness into the shell.
    torque = ring_torque(v, xyz, result, radius=60, sectors=8)
    assert torque == pytest.approx(-1e6, rel=0.02)


@native
@pytest.mark.slow
def test_pressure_refinement_distinguishes_edge_and_wall(tmp_path):
    # A sharp 270-degree elastic wedge admits an unbounded stress with
    # finite force and first moment. See the worked example for the source.
    v = Vessel()
    rows = []
    for splits in (2, 3, 4):
        folder = tmp_path / str(splits)
        xyz, cells = mesh(folder, v, 2, splits=splits)
        rows.append(pressure_metrics(v, xyz, solve(folder, v, xyz, cells, pressure=2)))
    for key in ("edge max", "point", "residual", "membrane", "combined"):
        values = [row[key] for row in rows]
        p, gci, limit = convergence([1.25, 0.625, 0.3125], values)
        if key in ("membrane", "combined"):
            assert p > 0 and gci > 0 and np.isfinite(limit)
        else:
            assert values[2] > values[1] > values[0]
            assert p < 0 and gci is None and limit is None
