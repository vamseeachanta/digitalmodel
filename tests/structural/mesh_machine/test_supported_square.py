"""PR #5585 steps 5 and 6. Run python -m pytest -rs tests/structural/mesh_machine."""

from dataclasses import replace
import os
import re
import shutil
import subprocess

import numpy as np
import pytest

from digitalmodel.fea.mesh_machine.components.plate import MESH_LADDER, square_mesh
from digitalmodel.fea.mesh_machine.plate_benchmark import (
    PlateResult,
    _center_moments,
    _energies,
    _node_moments,
    _reactions,
    check_ladder,
    read_plate_result,
)
from digitalmodel.fea.mesh_machine.plate_comparison import comparison_table
from digitalmodel.fea.mesh_machine.schema import PlateCase
from digitalmodel.solvers.calculix.result_parser import DAT_STRESS_VERSIONS
from digitalmodel.structural.plate_capacity.elastic_bending import (
    clamped_square,
    simply_supported_square,
)


@pytest.fixture
def case():
    return PlateCase(
        length={"value": 1000, "unit": "mm"},
        width={"value": 1000, "unit": "mm"},
        design_thickness={"value": 10.000, "unit": "mm"},
        youngs_modulus={"value": 200000, "unit": "MPa"},
        poissons_ratio=0.3,
        support="simply_supported",
        pressure={"value": 0.001, "unit": "MPa"},
    )


def test_hand_solution(case):
    ref = simply_supported_square(case)
    # D = 200000 * 1000 / 10.92. q*a^4 = 10^9, q*a^2 = 1000.
    assert ref.rigidity_n_mm == pytest.approx(18_315_018.315, rel=0, abs=0.0005)
    assert ref.w_mm == pytest.approx(0.221676)
    assert ref.mx_n_mm_per_mm == ref.my_n_mm_per_mm == pytest.approx(47.9)
    # At z=+5 mm, 6 * 47.9 / 100 = 2.874. Opposite face in compression.
    assert ref.sigma_x_mpa == ref.sigma_y_mpa == pytest.approx(2.874)
    assert ref.a_over_t == 100 and ref.w_over_t == pytest.approx(0.0221676)
    assert ref.support == "simply_supported"
    assert case.resultant_n == 1000


@pytest.mark.parametrize(
    "change",
    [
        {"support": "clamped"},
        {"poissons_ratio": 0.2},
        {"width": {"value": 900, "unit": "mm"}},
    ],
)
def test_coefficient_scope(case, change):
    other = PlateCase.model_validate(case.model_dump() | change)
    with pytest.raises(ValueError):
        simply_supported_square(other)
    if "support" in change:
        assert square_mesh(other, 8).case.support == "clamped"
    else:
        with pytest.raises(ValueError):
            clamped_square(other.model_copy(update={"support": "clamped"}))
    if "width" in change:
        with pytest.raises(ValueError):
            square_mesh(other, 8)


@pytest.mark.parametrize("n", [0, -2, 3, 4.5, True])
def test_center_node_required(case, n):
    with pytest.raises(ValueError, match="even"):
        square_mesh(case, n)


@pytest.mark.parametrize(
    "n, h, count", [(8, 125, 225), (16, 62.5, 833), (32, 31.25, 3201)]
)
def test_ladder_geometry_support_freedom_and_pressure(case, n, h, count, tmp_path):
    assert MESH_LADDER == (8, 16, 32)
    mesh = square_mesh(case, n)
    assert mesh.h_mm == h
    assert mesh.nodes.shape == (count, 3)  # (n+1)^2 corners + 2n(n+1) midsides
    assert mesh.elements.shape == (n * n, 8)
    assert len(np.unique(mesh.nodes, axis=0)) == count
    assert set(mesh.elements.flat) == set(range(count))
    assert tuple(mesh.nodes[mesh.center]) == (500, 500, 0)
    assert tuple(mesh.nodes[0]) == (0, 0, 0)
    assert tuple(mesh.nodes[mesh.roller]) == (1000, 0, 0)
    expected_edge = {
        i for i, (x, y, _) in enumerate(mesh.nodes) if x in (0, 1000) or y in (0, 1000)
    }
    assert len(mesh.edge) == len(expected_edge) == 8 * n
    assert set(mesh.edge) == expected_edge

    # Every element is a square with straight sides and positive constant Jacobian.
    corners = mesh.nodes[mesh.elements[:, :4]]
    assert np.all(corners[:, 1] - corners[:, 0] == [h, 0, 0])
    assert np.all(corners[:, 3] - corners[:, 0] == [0, h, 0])
    assert np.all(corners[:, 2] - corners[:, 0] == [h, h, 0])
    assert np.all(
        mesh.nodes[mesh.elements[:, 4:]] == (corners + np.roll(corners, -1, axis=1)) / 2
    )
    normals = np.cross(corners[:, 1] - corners[:, 0], corners[:, 3] - corners[:, 0])
    assert np.all(normals == [0, 0, h**2])
    assert tuple(normals.sum(axis=0) * case.pressure.mpa) == (0, 0, 1000)

    deck = mesh.write_deck(tmp_path / "plate.inp").read_text()
    assert deck.count("*STEP") == deck.count("*STATIC") == deck.count("*DLOAD") == 1
    assert "*ELEMENT, TYPE=S8R, ELSET=ESHELL_S8R" in deck
    assert "*SHELL SECTION, ELSET=ESHELL_S8R, MATERIAL=PLATE\n10.0\n" in deck
    assert "*ELASTIC\n200000.0, 0.3\n" in deck
    assert "*DLOAD\nESHELL_S8R, P, 0.001\n" in deck
    assert "*NODE FILE, OUTPUT=2D\nU\n" in deck
    assert "*EL PRINT, ELSET=ESHELL_S8R, GLOBAL=YES\nS\n" in deck
    assert deck.count("*BOUNDARY") == 1
    assert deck.split("*BOUNDARY\n")[1].split("*")[0].splitlines() == [
        "EDGE, 3, 3, 0.0",
        "ORIGIN, 1, 1, 0.0",
        "ORIGIN, 2, 2, 0.0",
        "ROLLER, 2, 2, 0.0",
    ]
    edge_ids = deck.split("*NSET, NSET=EDGE\n")[1].split("*")[0]
    assert {int(i) - 1 for i in re.findall(r"\d+", edge_ids)} == expected_edge


def test_reversing_pressure(case, tmp_path):
    reverse = case.model_copy(
        update={"pressure": case.pressure.model_copy(update={"value": -0.001})}
    )
    ref = simply_supported_square(reverse)
    assert ref.w_mm == pytest.approx(-0.221676)
    assert ref.mx_n_mm_per_mm == pytest.approx(-47.9)
    assert ref.sigma_y_mpa == pytest.approx(-2.874)
    deck = square_mesh(reverse, 8).write_deck(tmp_path / "reverse.inp").read_text()
    assert "*DLOAD\nESHELL_S8R, P, -0.001\n" in deck


def test_integrate_signed_linear_bending_and_recover_center(case):
    mesh = square_mesh(case, 8)
    stress = np.zeros((64, 8, 6))
    # Hand field at the center: sigma_x=30+1.2z, sigma_y=-0.6z.
    # Integral z² dz = 1000/12. The membrane term contributes no moment.
    z = np.repeat([-2.886751345948129, 2.886751345948129], 4)
    # Add a symmetric piecewise linear perturbation zero at the center.
    # In each adjacent cell the two x distances are (125/2)*(1 +/- 1/sqrt(3)).
    for column, d in [
        (3, [98.58439182435, 26.41560817565]),
        (4, [26.41560817565, 98.58439182435]),
    ]:
        stress[column::8, :, 0] = 30 + (1.2 + np.tile(d, 4)) * z
    stress[:, :, 1] = -0.6 * z
    assert _center_moments(mesh, stress) == pytest.approx((100, -50))


def test_energy_and_pressure_work_integrals(case):
    # Independent integrands, unrelated to solver output. Uniform tension
    # gives 2²/(2*200000) N/mm² times 10^7 mm³ = 100 N mm.
    # A ramp to 1000 N through a uniform 0.2 mm gives 100 N mm.
    mesh = square_mesh(case, 8)
    stress = np.zeros((64, 8, 6))
    stress[:, :, 0] = 2
    w = np.full(225, 0.2)
    assert _energies(mesh, stress, w) == pytest.approx((100, 100))


@pytest.mark.parametrize("support", ["simply_supported", "clamped"])
def test_reaction_virtual_work(case, support):
    mesh = square_mesh(case.model_copy(update={"support": support}), 8)
    stress = np.zeros((64, 8, 6))
    # tau_xz=-q*x/t balances q. The x=1000 edge carries -0.1*10*1000 N.
    # Its 500 mm arm gives +500000 N mm about y, zero about x.
    for i in range(8):
        x = 125 * i + np.tile([26.41560817565, 98.58439182435], 4)
        stress[i::8, :, 5] = -0.0001 * x
    assert _reactions(mesh, stress) == pytest.approx((-1000, 0, 500000), abs=1e-7)
    # A symmetric split between opposite edges cancels that couple.
    stress[:, :, 5] += 0.05
    assert _reactions(mesh, stress) == pytest.approx((-1000, 0, 0), abs=1e-7)


def test_screen_requires_both_changes_and_independent_balance(case):
    # Arithmetic inputs to the policy only. Changes 0.002/0.220 and 0.001/0.221
    # are below 2%. Moment changes 1/47 and 0.5/47.5 are below 5%.
    rows = [
        PlateResult(case, n, w, m, m, -1000, 0, 0, 1, 1)
        for n, w, m in ((8, 0.218, 46), (16, 0.220, 47), (32, 0.221, 47.5))
    ]
    assert check_ladder(case, rows).status == "NUMERICALLY_CONVERGED"
    # 6 * 47.5 / 100 = 2.85 MPa on the finest mesh in this policy example.
    table = comparison_table(case, simply_supported=rows)
    assert "| Center σx (MPa) | 2.874 | 2.85 |" in table
    # Absolute differences from the hand value are 0.003676, 0.001676, 0.000676 mm.
    assert "| simply supported | 8 | 0.218 | — | 1.6583 |" in table
    assert "| simply supported | 16 | 0.22 | 0.9091 | 0.7561 |" in table
    assert "| simply supported | 32 | 0.221 | 0.4525 | 0.3049 |" in table
    for change in ({"w_mm": 0.210}, {"mx": 44}, {"my": 44}):
        assert (
            check_ladder(case, [replace(rows[0], **change), *rows[1:]]).status
            == "NOT_ESTABLISHED"
        )
    for change in (
        {"case": case.model_copy(update={"support": "clamped"})},
        {"reaction_n": -989},
        {"reaction_mx_n_mm": 10001},
        {"reaction_my_n_mm": -10001},
        {"reaction_my_n_mm": np.nan},
        {"strain_energy_n_mm": 0},
        {"strain_energy_n_mm": 100, "load_work_n_mm": 50},
        {"load_work_n_mm": -1},
    ):
        with pytest.raises(ValueError):
            check_ladder(case, [replace(rows[0], **change), *rows[1:]])
    for change in ({"w_mm": 0.227}, {"mx": 50.3}, {"my": -47.9}):
        with pytest.raises(ValueError, match="reference"):
            check_ladder(case, [*rows[:2], replace(rows[-1], **change)])
    with pytest.raises(ValueError, match="complete"):
        check_ladder(case, rows[1:])


@pytest.mark.slow
def test_native_supported_square(case, tmp_path):
    _check_native_square(case, tmp_path)


@pytest.mark.slow
def test_native_clamped_square(clamp, tmp_path):
    _check_native_square(clamp, tmp_path)


def _check_native_square(case, tmp_path):
    ccx = shutil.which("ccx")
    if not ccx:
        pytest.skip("native plate not established: ccx absent")
    version = subprocess.run(
        [ccx, "-v"], cwd=tmp_path, capture_output=True, text=True, timeout=10
    )
    assert version.returncode in (0, 201)
    match = re.search(
        r"\bVersion (\S+)[ \t\r]*$", version.stdout + version.stderr, re.MULTILINE
    )
    if not match or match[1] not in DAT_STRESS_VERSIONS:
        pytest.skip("native plate not established: unsupported CalculiX DAT version")
    solver_version = match[1]
    results = []
    for n in MESH_LADDER:
        mesh = square_mesh(case, n)
        deck = mesh.write_deck(tmp_path / f"plate{n}.inp")
        run = subprocess.run(
            [ccx, "-i", deck.stem],
            cwd=tmp_path,
            capture_output=True,
            text=True,
            timeout=60,
            env={**os.environ, "OMP_NUM_THREADS": "1"},
        )
        log = run.stdout + run.stderr
        assert run.returncode == 0 and "Job finished" in log and "*ERROR" not in log, (
            log
        )
        assert f"CalculiX Version {solver_version}," in log
        results.append(read_plate_result(mesh, deck, solver_version))
    screen = check_ladder(case, results)
    table = comparison_table(case, **{case.support: results})
    print(f"CalculiX {solver_version}\n{table}")
    assert screen.status in table
    # Independently check the deflection screen against the hand solution.
    hand = 0.221676 if case.support == "simply_supported" else 0.068796
    w = np.array([row.w_mm for row in results])
    assert w[-1] == pytest.approx(hand, rel=0.02)
    changes = np.abs(np.diff(w) / w[1:]) * 100
    history = screen.quantities["w"].history
    assert [row.change_pct for row in history[1:]] == pytest.approx(changes)
    assert [row.within_tolerance for row in history[1:]] == list(changes <= 2)
    if solver_version == "2.22":
        # Retain the original 2.22 qualification criterion.
        assert screen.status == "NUMERICALLY_CONVERGED", (results, screen)
    if np.diff(w).prod() < 0 or max(changes) > 2:
        assert screen.status == "NOT_ESTABLISHED"


@pytest.fixture
def clamp(case):
    return case.model_copy(update={"support": "clamped"})


@pytest.mark.parametrize("sign", [1, -1])
def test_hand_clamped_square(clamp, sign):
    pressure = clamp.pressure.model_copy(update={"value": sign * 0.001})
    plate = clamp.model_copy(update={"pressure": pressure})
    ref = clamped_square(plate)
    # Plan section 3 step 6. D = 200000*1000/10.92, w = 0.00126*10^9/D.
    assert ref.support == "clamped" and "A.25" in ref.source
    assert ref.rigidity_n_mm == pytest.approx(18_315_018.315, rel=0, abs=0.0005)
    assert ref.w_mm == pytest.approx(sign * 0.068796)
    assert ref.a_over_t == 100 and ref.w_over_t == pytest.approx(sign * 0.0068796)
    # q*a^2 = +/-1000. Multiply by 0.0231 at center and -0.0513 at x=0.
    assert ref.mx_n_mm_per_mm == ref.my_n_mm_per_mm == pytest.approx(sign * 23.1)
    assert ref.edge_mx_n_mm_per_mm == pytest.approx(-sign * 51.3)
    # On +z, 6M/t^2 gives 138.6/100 and -307.8/100 MPa.
    assert ref.sigma_x_mpa == ref.sigma_y_mpa == pytest.approx(sign * 1.386)
    assert ref.edge_sigma_x_mpa == pytest.approx(-sign * 3.078)
    assert -plate.resultant_n == -sign * 1000


@pytest.mark.parametrize("n", MESH_LADDER)
def test_clamp_changes_only_bending_rotations(case, clamp, n, tmp_path):
    mesh = square_mesh(clamp, n)
    assert tuple(mesh.nodes[mesh.edge_midpoint]) == (0, 500, 0)
    simple = square_mesh(case, n).write_deck(tmp_path / "simple.inp").read_text()
    fixed = mesh.write_deck(tmp_path / "fixed.inp").read_text()
    assert fixed == simple.replace(
        "EDGE, 3, 3, 0.0", "EDGE, 3, 3, 0.0\nEDGE, 4, 4, 0.0\nEDGE, 5, 5, 0.0"
    )


def test_edge_midpoint_recovery_excludes_corner_and_center(clamp):
    mesh = square_mesh(clamp, 8)
    stress = np.zeros((64, 8, 6))
    z = np.repeat([-2.886751345948129, 2.886751345948129], 4)
    # Two cells meet at (0,500). After extrapolation the slopes are -0.6
    # and -1.8 MPa/mm. Mean moment = -1.2 * integral(z^2 dz) = -100.
    x = np.tile([26.41560817565, 98.58439182435], 4)
    dy = np.tile([98.58439182435] * 2 + [26.41560817565] * 2, 2)
    stress[24, :, 0] = 20 + (-0.6 + x + dy) * z
    stress[32, :, 0] = 20 + (-1.8 + x + dy[::-1]) * z
    stress[0, :, 0] = 1e6 * z  # large corner diagnostic
    assert _node_moments(mesh, stress, mesh.edge_midpoint) == pytest.approx((-100, 0))
    assert _center_moments(mesh, stress) == (0, 0)


def test_clamp_screen_and_table_arithmetic(clamp):
    # Policy arithmetic only. Successive edge changes 1/51 and 0.25/51.25.
    rows = [
        PlateResult(clamp, n, w, m, m, -1000, 0, 0, 1, 1, edge)
        for n, w, m, edge in (
            (8, 0.068, 22.5, -50),
            (16, 0.0686, 23, -51),
            (32, 0.0688, 23.1, -51.25),
        )
    ]
    screen = check_ladder(clamp, rows)
    assert screen.status == "NUMERICALLY_CONVERGED"
    assert screen.quantities["edge_mx"].history[-1].change_pct == pytest.approx(
        100 / 205
    )
    table = comparison_table(clamp, clamped=rows)
    assert "| Edge σx (MPa) | — | — | -3.078 | -3.075 |" in table
    # 100 × 0.0002 / 0.0688 change and 100 × 0.000004 / 0.068796 hand error.
    assert "| clamped | 32 | 0.0688 | 0.2907 | 0.0058 |" in table
    # 0.0036 / 0.0686 > 2% and the edge reverses from -52 to -51 to -51.25.
    missed = [replace(rows[0], w_mm=0.065, edge_mx=-52), *rows[1:]]
    report = comparison_table(clamp, clamped=missed)
    assert "NOT_ESTABLISHED" in report
    assert "w (tolerance_exceeded)" in report
    assert "edge_mx (oscillation)" in report
    for change in ({"edge_mx": -48}, {"mx": 21}, {"my": 21}, {"w_mm": 0.067}):
        assert (
            check_ladder(clamp, [replace(rows[0], **change), *rows[1:]]).status
            == "NOT_ESTABLISHED"
        )
    for change in (
        {"edge_mx": None},
        {"edge_mx": 50},
        {"reaction_n": -989},
        {"reaction_n": 1000},
    ):
        with pytest.raises(ValueError):
            check_ladder(clamp, [replace(rows[0], **change), *rows[1:]])
    for change in ({"edge_mx": -54}, {"mx": 24.3}, {"my": 24.3}, {"w_mm": 0.0702}):
        with pytest.raises(ValueError, match="reference"):
            check_ladder(clamp, [*rows[:2], replace(rows[-1], **change)])
    with pytest.raises(ValueError, match="same plate case"):
        comparison_table(clamp, simply_supported=rows)


def test_clamped_reference_requires_clamped_edges(case):
    with pytest.raises(ValueError, match="clamped"):
        clamped_square(case)


def test_comparison_without_native_results(case):
    table = comparison_table(case)
    assert (
        "| Center w (mm) | 0.221676 | not established | 0.068796 | not established |"
        in table
    )
    assert "| Edge Mx (N mm/mm) | — | — | -51.3 | not established |" in table
    assert (
        "| Reaction (N) | -1000 | not established | -1000 | not established |" in table
    )
