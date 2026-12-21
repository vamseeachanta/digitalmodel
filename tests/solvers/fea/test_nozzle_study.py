"""Step 8 mechanics and deck regressions. Only the last test invokes ccx."""

import hashlib
import shutil
from dataclasses import replace
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.fea.mesh_machine.components import nozzle
from digitalmodel.fea.mesh_machine.components.nozzle import QuarterNozzle, Vessel
from digitalmodel.fea.mesh_machine.interpret import Recovery, interpret_scl
from digitalmodel.fea.mesh_machine.nozzle_study import (
    Balance,
    PressureLevel,
    _assess_pressure,
    reaction_balance,
    run_pressure_study,
    thin_cylinder,
)
from digitalmodel.fea.mesh_machine.schema import Pressure
from digitalmodel.solvers.calculix.nozzle import nodal_forces
from examples.calculix.nozzle_vessel import deck


def test_remote_closed_cylinder_hand_solution():
    # A longitudinal cut gives 2*t*hoop = p*2*r per mm.
    # An end cut gives 2*pi*r*t*axial = p*pi*r^2. VM^2 = 2500+625-1250.
    assert thin_cylinder(1, 500, 10) == pytest.approx((50, 25, 43.3013))
    # The original bore radius is 500 mm. The mean radius is 505 mm.
    assert thin_cylinder(2, 505, 10)[:2] == (101, 50.5)


@pytest.mark.parametrize(
    "args", [(0, 500, 10), (1, np.inf, 10), (1, 500, -10), (1, 500, np.nan)]
)
def test_no_comparison_without_positive_finite_inputs(args):
    with pytest.raises(ValueError):
        thin_cylinder(*args)


def test_pressure_deck_and_topology_are_unchanged():
    # Serialization fixture only. One face per load type, in original node order.
    xyz = np.tile([100.0, 100.0, 100.0], (80, 1))
    xyz[:4] = [[0, 0, -500], [1200, 0, -500], [1200, 300, -400], [0, 300, -400]]
    xyz[[23, 20, 24, 27]] = [[40, 0, 500], [0, 40, 500], [0, 40, 600], [40, 0, 600]]
    xyz[[41, 42, 46, 45], 0] = 1200
    xyz[64:68, 2] = 610
    cells = np.arange(80).reshape(4, 20)
    case = QuarterNozzle(Vessel(), Pressure(value=2000, unit="kPa"), 2, 0, xyz, cells)
    cards = list(case.deck())
    assert cards == list(deck(Vessel(), xyz, cells, pressure=2))
    assert list(case.deck(balance=True)) == [
        *cards[:-1],
        "*NODE PRINT,NSET=ALL\nRF",
        cards[-1],
    ]
    # Digests of the example at main 1a114c47b, before extraction.
    data = "\n".join(cards) + "\n"
    assert (
        hashlib.sha256(data.encode()).hexdigest()
        == "368e13fbf8d58d97035fd28c5113655b3a09f4b90e07392f94abfac6590e27c4"
    )
    geometry = Path(nozzle.__file__).with_suffix(".geo").read_bytes()
    assert (
        hashlib.sha256(geometry).hexdigest()
        == "7370d6341839981d7aeb028d9599ba1a4a7474465afcb3f09e2d76656da8a420"
    )
    with pytest.raises(ValueError):
        replace(case, pressure=Pressure(value=-1, unit="MPa"))
    with pytest.raises(TypeError):
        case.deck(external=("P", 100))


def test_nodal_forces_and_reactions(tmp_path):
    # Equal opposing x and y pairs are collinear. The shell end scale is
    # 2*pi*500^2/2 N. RF already includes the applied forces.
    xyz = np.array([[0, 0, -500], [1200, 0, -500], [0, 100, -500]], float)
    model = QuarterNozzle(
        Vessel(), Pressure(value=2, unit="MPa"), 2, 0, xyz, np.empty((0, 20), int)
    )
    header = " forces (fx,fy,fz) for set ALL and time 1.0D+00\n\n"
    rows = "2 8D5 0 0\n1 -800000 -2400000 0\n3 0 2400000 0\n"
    path = tmp_path / "vessel.dat"
    path.write_text(header + rows)
    rf = nodal_forces(tmp_path, 3)
    balance = reaction_balance(model, rf)
    assert balance.force_scale_n == pytest.approx(785398.1634)
    assert balance.moment_scale_n_mm == pytest.approx(942477796.1)
    assert balance.balanced
    rf[1, 0] += 8000
    assert not reaction_balance(model, rf).balanced
    rf[1, 0] -= 8000
    rf[1, 1] += 8000
    rf[0, 1] -= 8000
    couple = reaction_balance(model, rf)
    assert couple.moment_n_mm.tolist() == [0, 0, 9600000]
    assert not couple.balanced
    with pytest.raises(ValueError, match="opposing"):
        reaction_balance(model, rf * 0)
    for bad in (
        header + rows * 2,
        header + rows + header + rows,
        header + rows[:-15],
        header + rows.replace("8D5", "nan"),
        header.replace("1.0", "0.5") + rows,
    ):
        path.write_text(bad)
        with pytest.raises(ValueError):
            nodal_forces(tmp_path, 3)


def test_wrapping_roundoff_preserves_deck_and_rejects_off_line_nodes():
    # One ulp of angular roundoff at pi gives a transverse offset of
    # order radius times machine epsilon on the back of the cylinder.
    r = np.linspace(500, 510, 5)
    y = r * np.sin(np.nextafter(np.pi, 0))
    xyz = np.column_stack((np.zeros(5), y, -r))
    model = QuarterNozzle(
        Vessel(), Pressure(value=2, unit="MPa"), 2, 0, xyz, np.empty((0, 20), int)
    )
    path, ids, points = model.station("far")
    np.testing.assert_array_equal(model.nodes_mm[ids, 1], y)
    assert path.distances_mm(points).tolist() == [0, 2.5, 5, 7.5, 10]
    xyz[1, 1] = 1e-7
    with pytest.raises(ValueError, match="off the declared wall"):
        model.station("far")


def analytical_levels():
    # An analytical membrane field only. For q=100+h²/10 the global
    # errors at h=5, 10/3, 2.5 scale with the squared spacing.
    levels = []
    for n, splits in ((2, 0), (3, 0), (4, 0), (4, 1), (4, 2)):
        z = np.linspace(500, 510, 2 * (n + splits) + 1)
        xyz = np.array(
            [(x, 0, sign * r) for x, sign in [(0, -1), (60, 1), (50, 1)] for r in z]
        )
        model = QuarterNozzle(
            Vessel(),
            Pressure(value=2, unit="MPa"),
            n,
            splits,
            xyz,
            np.empty((0, 20), int),
        )

        def membrane(name, axial, hoop):
            path, ids, points = model.station(name)
            return interpret_scl(
                path,
                points,
                np.tile([axial, hoop, 0, 0, 0, 0], (len(ids), 1)),
                recovery=Recovery.ANALYTICAL,
                source="uniform hand field",
            )

        h = 10 / (n * 2**splits)
        levels.append(
            PressureLevel(
                n,
                splits,
                0,
                membrane("far", 50.5, 101),
                membrane("crown", 0, 100 + 10 / n**2),
                membrane("junction", 0, 100 + h**2),
                100 + 1 / h,
                Balance(np.zeros(3), np.zeros(3), 100, 100),
            )
        )
    return levels


def test_reference_needs_balance_and_both_scl_studies():
    rows = analytical_levels()

    def assess(levels):
        return _assess_pressure(Vessel(), Pressure(value=2, unit="MPa"), levels)

    study = assess(rows)
    assert study.status == "REFERENCE_MATCH"
    assert (
        replace(study, remote_error_pct=np.full((5, 3), 5.0)).status
        == "REFERENCE_MATCH"
    )
    assert (
        replace(study, remote_error_pct=np.full((5, 3), 5.001)).status
        == "NOT_ESTABLISHED"
    )
    assert Balance(np.array([1, 0, 0]), np.array([0, 1, 0]), 100, 100).balanced
    assert study.corner_order == pytest.approx(-1)  # h^-1 grows without a limit
    assert study.global_scl.quantities["crown_hoop"].estimate.p == pytest.approx(2)
    assert study.local_scl.quantities["combined"].estimate.f_ext == pytest.approx(100)
    assert study.remote_error_pct == pytest.approx(np.zeros((5, 3)))
    assert rows[0].far.path.axes[2] == (0, 0, -1)
    assert rows[-1].junction.path.inner_mm == (50, 0, 500)
    for change in (
        dict(far=rows[0].crown),
        dict(crown=rows[1].crown),
        dict(balance=Balance(np.array([2, 0, 0]), np.zeros(3), 100, 100)),
    ):
        assert (
            assess([replace(rows[0], **change), *rows[1:]]).status == "NOT_ESTABLISHED"
        )
    assert (
        assess([*rows[:-1], replace(rows[-1], junction=rows[0].junction)]).status
        == "NOT_ESTABLISHED"
    )
    with pytest.raises(ValueError):
        assess(rows[:-1])


@pytest.mark.skipif(
    not shutil.which("gmsh"), reason="Gmsh mesh topology not established"
)
def test_quarter_mesh_faces_and_paths(tmp_path):
    model = QuarterNozzle.build(tmp_path, Vessel(), Pressure(value=2, unit="MPa"), 2)
    # 124*n³ shell and 16*n³ neck bricks, 4*n sectors along the nozzle.
    assert model.elements.shape == (1120, 20)
    assert {face: len(ids) for face, ids, _ in model.faces} == {
        1: 496,
        6: 80,
        4: 48,
        2: 16,
    }
    assert len(model.edge_nodes) == 17
    for name in ("far", "crown", "junction"):
        path, ids, points = model.station(name)
        assert path.distances_mm(points) == pytest.approx(
            [0, 2.5, 5, 7.5, 10], abs=1e-6
        )


@pytest.mark.slow
@pytest.mark.skipif(
    not (shutil.which("gmsh") and shutil.which("ccx")),
    reason="Native nozzle not established without Gmsh and ccx",
)
def test_native_quarter_nozzle(tmp_path):
    study = run_pressure_study(tmp_path, Vessel(), Pressure(value=2, unit="MPa"))
    assert study.reference[:2] == (101, 50.5)
    assert np.max(study.remote_error_pct) <= 5
    assert all(row.balance.balanced for row in study.levels)
    assert study.global_scl.status == study.local_scl.status == "NUMERICALLY_CONVERGED"
    assert study.status == "REFERENCE_MATCH"
    a, b, c = [row.edge_max_mpa for row in study.levels[2:]]
    assert a < b < c and study.corner_order < 0
