"""Independent balance, pressure, refinement and thermal checks for #4703."""

import shutil

import numpy as np
import pytest

from examples.calculix.nozzle_vessel import (
    ODD,
    Vessel,
    deck,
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


@pytest.mark.skipif(not shutil.which("gmsh"), reason="Requires Gmsh")
def test_corner_bisection_preserves_bores_and_refines_both_legs(tmp_path):
    xyz, cells = mesh(tmp_path, Vessel(), 2, splits=2)
    # Bisect the adjacent 5 mm interval twice on both sides of the OD.
    # Check brick vertices separately from quadratic midside nodes.
    x, y, z = xyz[np.unique(cells[:, :8])].T
    at_od = near(x, 50) & near(y, 0) & (z >= 500) & (z <= 520)
    offsets = np.array([-10, -5, -2.5, -1.25, 0, 1.25, 2.5, 5, 10])
    np.testing.assert_allclose(np.sort(z[at_od]), 510 + offsets)
    at_roof = near(z, 510) & near(y, 0) & (x <= 60 + 1e-6)
    np.testing.assert_allclose(np.sort(x[at_roof]), 50 + offsets)
    # Interior angular midsides of the first annulus lie on the new
    # circle, even when the input mesh put them on straight chords.
    r = np.hypot(*xyz[:, :2].T)
    assert np.count_nonzero(near(r, 51.25) & near(np.hypot(*xyz[:, 1:].T), 510)) == 17


def test_torque_variants_change_only_the_requested_inputs():
    xyz = np.array([[40, 0, 610], [30, 40, 610], [0, 50, 610], [1200, 100, 500]], float)
    v = Vessel()
    ids, loads = tip_forces(v, xyz, "MT", 1000, rim=True)
    # Both loaded radii are 50. A quarter of 1000 N mm needs 5 N total
    # tangential load, split 2:1 by the symmetry-plane half weight.
    np.testing.assert_array_equal(ids, [1, 2])
    np.testing.assert_allclose(loads, [[-8 / 3, 2, 0], [-5 / 3, 0, 0]])
    cells = np.empty((0, 20), int)
    base = list(deck(v, xyz, cells, external=("MT", 1000)))
    sliding = list(deck(v, xyz, cells, external=("MT", 1000), slide=True))
    assert set(base) - set(sliding) == {"4,1,1"}
    assert {"4,2,2", "4,3,3", "1,1,1", "1,3,3", "3,2,2", "3,3,3"} <= set(sliding)
    assert "1,2,2" not in sliding and "3,1,1" not in sliding


def test_closed_end_hand_balance_without_native_solver():
    # Lame: A=p*a^2/(b^2-a^2), B=A*b^2. Integrating hoop
    # A+B/r^2 over [a,b] gives A+B/(a*b)=p*a/t=100 MPa.
    # Axial force is A*pi*(b^2-a^2)=p*pi*a^2=500000*pi N.
    from digitalmodel.solvers.calculix.stress_linearization import linearize

    a, b, p = 500, 510, 2
    axial = p * a**2 / (b**2 - a**2)
    assert axial == pytest.approx(5000 / 101)
    assert axial * np.pi * (b**2 - a**2) == pytest.approx(500000 * np.pi)
    r = np.linspace(a, b, 4097)
    stress = np.zeros((len(r), 6))
    stress[:, 0] = axial
    stress[:, 1] = axial * (1 + b**2 / r**2)
    stress[:, 2] = axial * (1 - b**2 / r**2)
    line = linearize(r - a, stress)
    assert line.membrane[:2] == pytest.approx([5000 / 101, 100], abs=1e-8)
    check_far(line)


@pytest.fixture
def pressure_mesh():
    # Two curved brick corner sets cover shell bore/end and neck bore/end.
    # Only corners are used by face selection; midsides are unnecessary here.
    shell = [(x, r*np.sin(t), -r*np.cos(t))
             for x, r, t in [(1190,500,0),(1200,500,0),(1200,500,.1),(1190,500,.1),
                             (1190,510,0),(1200,510,0),(1200,510,.1),(1190,510,.1)]]
    neck = [(r*np.cos(t), r*np.sin(t), z)
            for r,t,z in [(40,0,600),(50,0,600),(50,.1,600),(40,.1,600),
                          (40,0,610),(50,0,610),(50,.1,610),(40,.1,610)]]
    return np.array(shell + neck), np.arange(16).reshape(2, 8)


@pytest.mark.parametrize("pressure", [2, np.uint16(2)])
def test_pressure_cards_balance_both_cap_thrusts_without_mesher(pressure_mesh, pressure):
    cards = list(pressure_cards(Vessel(), *pressure_mesh, pressure))[1:]
    loads = {row.split(',')[1]: float(row.split(',')[2]) for row in cards}
    assert loads['P1'] == loads['P6'] == 2
    # Shell half-end and neck quarter-end reflect to these full thrusts.
    # Negative pressure is tensile end traction in CalculiX.
    assert -loads['P4'] * np.pi*(510**2-500**2) == pytest.approx(500000*np.pi)
    assert -loads['P2'] * np.pi*(50**2-40**2) == pytest.approx(3200*np.pi)


@pytest.mark.parametrize("pressure", [True, np.bool_(True), np.nan, np.inf])
def test_invalid_pressure_refused(pressure_mesh, pressure):
    with pytest.raises((ValueError, TypeError), match="pressure"):
        list(pressure_cards(Vessel(), *pressure_mesh, pressure))


@pytest.mark.parametrize("field,value", [("nozzle_diameter", True), ("t", 0), ("tn", 0),
                                         ("projection", np.inf), ("diameter", -1)])
def test_invalid_vessel_dimension(field, value):
    with pytest.raises((ValueError, TypeError), match=field):
        Vessel(**{field: value})


@pytest.mark.parametrize("bad_index", [None, -1, 16])
def test_bad_geometry_cannot_silently_drop_a_face(pressure_mesh, bad_index):
    xyz, cells = pressure_mesh
    # A second intact shell cell still supplies P1 and P4.
    cells = np.vstack([cells, cells[0]])
    if bad_index is None:
        xyz = np.vstack([xyz, xyz[0]])
        cells[2, 0] = 16
        xyz[0, 2] = np.nan
    else:
        cells[0, 0] = bad_index
    with pytest.raises(ValueError):
        list(pressure_cards(Vessel(), xyz, cells, 2))
