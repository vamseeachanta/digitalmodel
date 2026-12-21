"""Independent balance, pressure, refinement and thermal checks for #4703."""

import shutil

import numpy as np
import pytest

from examples.calculix.nozzle_vessel import (
    ODD,
    Vessel,
    mesh,
    near,
    nominal_shear,
    pressure_cards,
    pressure_study,
    scl,
    solve,
    tip_forces,
)

native = pytest.mark.skipif(
    not (shutil.which("ccx") and shutil.which("gmsh")),
    reason="Requires both Gmsh and CalculiX executables",
)


@pytest.mark.parametrize("component", ["VL", "Vc", "P", "ML", "Mc", "MT"])
def test_reflected_tip_resultants(component):
    # Tip centre at z=610. The reflected loads must deliver exactly one
    # force or moment and zero parasitic components about that centre.
    xyz = np.array([[40, 0, 610], [30, 40, 610], [0, 40, 610]], dtype=float)
    ids, f = tip_forces(Vessel(), xyz, component, 100)
    arm = xyz[ids] - [0, 0, 610]
    total = np.zeros(6)
    for sx, sy in [(1, 1), (1, -1), (-1, 1), (-1, -1)]:
        reflect = np.array([sx, sy, 1])
        sign = np.prod([reflect[i] for i in ODD[component]])
        forces = sign * f * reflect
        total[:3] += forces.sum(axis=0)
        total[3:] += np.cross(arm * reflect, forces).sum(axis=0)
    index = ["VL", "Vc", "P", "ML", "Mc", "MT"].index(component)
    np.testing.assert_allclose(total, 100 * np.eye(6)[index], atol=1e-10)


@pytest.mark.skipif(not shutil.which("gmsh"), reason="Requires Gmsh")
def test_pressure_coverage_and_end_thrust(tmp_path):
    v = Vessel(diameter=800, t=8, nozzle_diameter=60, tn=6, projection=90)
    xyz, cells = mesh(tmp_path, v, 2)
    loads = list(pressure_cards(v, xyz, cells, pressure=3))[1:]
    # n=2. 4n bore sectors times (n shell + 4n neck) elements, 4n*n
    # nozzle end faces, (10n+2n)*n vessel end faces. Shell plan area
    # has 4n*5n patch cells and (7*10 + 7*2 + 10*2)*n^2 outer cells.
    for face, count, traction in [
        ("P1", 496, 3),
        ("P6", 80, 3),
        ("P2", 16, -3 * 30**2 / (36**2 - 30**2)),
        ("P4", 48, -3 * 400**2 / (408**2 - 400**2)),
    ]:
        applied = [float(row.split(",")[2]) for row in loads if f",{face}," in row]
        assert len(applied) == count
        np.testing.assert_allclose(applied, traction)


def check_far(line):
    # Closed ends, p=2, ri=500, ro=510. Axial force balance gives A.
    # The integral of A+B/r^2 over the wall gives mean p*ri/t.
    a = 2 * 500**2 / (510**2 - 500**2)
    r = 500 + line.distance
    stress = line.membrane_bending + line.peak
    np.testing.assert_allclose(stress[:, 0], a, rtol=0.02)
    np.testing.assert_allclose(stress[:, 1], a * (1 + 510**2 / r**2), rtol=0.02)
    axial, hoop = line.membrane[:2]
    assert axial == pytest.approx(a, rel=0.02)
    # Bore diameter thin-wall balance, pD/(2t) and pD/(4t).
    assert (hoop, axial) == pytest.approx((100, 50), rel=0.02)
    # Barlow with outside diameter, 2*1020/(2*10).
    assert hoop == pytest.approx(102, rel=0.02)


@native
def test_remote_pressure_with_both_closed_ends(tmp_path):
    v = Vessel()
    xyz, cells = mesh(tmp_path, v, 2)
    pressure = solve(tmp_path, v, xyz, cells, pressure=2)
    check_far(scl(v, xyz, pressure, "far"))


@native
@pytest.mark.slow
def test_crown_membrane_mesh_independence(tmp_path):
    cases, study = pressure_study(tmp_path, Vessel(), pressure=2)
    for case in cases:
        check_far(case.far)
        assert len(case.crown.distance) == 2 * case.layers + 1
    hoop = [c.crown.membrane[1] for c in cases]
    # Study criterion, independent of the solver values. The helper also
    # rejects oscillatory or divergent sequences.
    assert abs(hoop[-1] / hoop[-2] - 1) < 0.01
    assert study.gci_pct[0] < 1
    assert study.recommended_h is not None


@native
def test_uniform_temperature_expands_freely(tmp_path):
    v = Vessel()
    xyz, cells = mesh(tmp_path, v, 2)
    uniform = solve(tmp_path, v, xyz, cells, delta_t=60)
    end = np.flatnonzero(near(xyz[:, 0], 1200))
    motion = [uniform["displacements"][i + 1]["dx"] for i in end]
    np.testing.assert_allclose(motion, 12e-6 * 60 * 1200, rtol=1e-5)
    line = scl(v, xyz, uniform, "crown")
    np.testing.assert_allclose(line.membrane_bending + line.peak, 0, atol=1e-5)


@native
def test_hot_bore_bends_colder_face_into_tension(tmp_path):
    v = Vessel()
    xyz, cells = mesh(tmp_path, v, 2)
    result = solve(tmp_path, v, xyz, cells, delta_t=60, gradient=-20)
    hoop = scl(v, xyz, result, "crown").membrane_bending[:, 1]
    assert hoop[0] < 0 < hoop[-1]


def test_round_attachment_torque_balance():
    # Circumference 100*pi times thickness 10 times lever arm 50.
    assert nominal_shear(Vessel(), -1e6) == pytest.approx(20 / np.pi)


@native
@pytest.mark.parametrize("component", ["VL", "Vc", "P", "ML", "Mc", "MT"])
def test_external_load_does_positive_work(tmp_path, component):
    v = Vessel()
    xyz, cells = mesh(tmp_path, v, 2)
    magnitude = 1e6 if component.startswith("M") else 1000
    result = solve(tmp_path, v, xyz, cells, external=(component, magnitude))
    ids, forces = tip_forces(v, xyz, component, magnitude)
    displacements = np.array(
        [[result["displacements"][i + 1][k] for k in ("dx", "dy", "dz")] for i in ids]
    )
    assert np.sum(forces * displacements) > 0
    if component == "MT":
        # Positive torque acts along +y on the -x face at the crown.
        assert scl(v, xyz, result, "junction").membrane[3] < 0
