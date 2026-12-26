"""Mesh machine step 9. Hand checks use the affine field in #5585, section 3."""

import os
import re
import shutil
import subprocess
from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.fea.mesh_machine.tension_patch import (
    GLOBAL,
    map_cuts,
    write_global,
)
from digitalmodel.solvers.calculix import CalculiXResultParser
from digitalmodel.solvers.calculix.result_parser import DAT_STRESS_VERSIONS
from digitalmodel.solvers.calculix.inp_writer import _ccx_field


# 100/200000 = 0.0005, -0.3 times that = -0.00015.
STRAIN = np.array([0.0005, -0.00015, -0.00015])
CUTS = (100, 200)
WIDER = (70, 230)


@pytest.mark.parametrize("cuts, parents", [(CUTS, (4, 7)), (WIDER, (3, 8))])
def test_all_cut_nodes_interpolate_the_hand_field(cuts, parents):
    transfer = map_cuts(GLOBAL.nodes * STRAIN, cuts)
    assert transfer.cut_x_mm == cuts
    assert transfer.coverage == 1
    # Two cuts, each a 3 by 3 grid. Source and target IDs are one-based.
    assert len(transfer.mapped) == 18
    assert {row.parent_element for row in transfer.mapped} == set(parents)
    points = {}
    for row in transfer.mapped:
        x, y, z = transfer.mesh.nodes[row.node_id - 1]
        assert row.parent_element == parents[cuts.index(x)]
        points[x, y, z] = row.u_mm
        assert row.u_mm == pytest.approx((0.0005 * x, -0.00015 * y, -0.00015 * z))
    assert len(points) == 18
    if cuts == CUTS:
        assert points[200, 5, 10] == pytest.approx((0.1, -0.00075, -0.0015))


def test_transfer_uses_source_values_and_preserves_translation():
    u = np.tile([1.0, -2.0, 3.0], (len(GLOBAL.nodes), 1))
    # At (100,5,5) the (120,10,10) corner contributes 1/3 * 1/2 * 1/2.
    u[(GLOBAL.nodes == [120, 10, 10]).all(axis=1), 1] += 12
    transfer = map_cuts(u, CUTS)
    by_point = {
        tuple(transfer.mesh.nodes[row.node_id - 1]): row.u_mm for row in transfer.mapped
    }
    assert by_point[100, 5, 5] == pytest.approx((1, -1, 3))
    assert by_point[200, 5, 5] == pytest.approx((1, -2, 3))


def test_incomplete_or_invalid_field_and_unsupported_cuts_fail():
    u = GLOBAL.nodes * STRAIN
    for cuts in ((-5, 200), (100, 310), (200, 100), (100, 100)):
        with pytest.raises(ValueError, match="cut"):
            map_cuts(u, cuts)
    for field in (u[:-1], u[:, :2], np.full_like(u, np.nan)):
        with pytest.raises(ValueError, match="displacement"):
            map_cuts(field, CUTS)


def test_missing_duplicate_and_incomplete_cut_rows_block_export(tmp_path):
    transfer = map_cuts(GLOBAL.nodes * STRAIN, CUTS)
    rows = transfer.mapped
    incomplete = replace(transfer, mapped=rows[1:])
    assert incomplete.coverage == pytest.approx(17 / 18)
    for invalid in (
        incomplete,
        replace(transfer, mapped=rows + rows[:1]),
        replace(transfer, mapped=(replace(rows[0], u_mm=(0, 0)), *rows[1:])),
    ):
        with pytest.raises(ValueError, match="coverage"):
            invalid.write_deck(tmp_path / "invalid.inp")


def test_load_transfer_and_output_requests(tmp_path):
    # 100 MPa * (10 mm)^2 = 10000 N, split among four end nodes.
    deck = write_global(tmp_path / "global.inp").read_text()
    assert "*ELASTIC\n200000.0, 0.3" in deck
    assert "*CLOAD\nRIGHT, 1, 2500.0" in deck
    assert "*NSET, NSET=RIGHT\n41, 42, 43, 44\n" in deck
    assert 4 * float(deck.split("*CLOAD\nRIGHT, 1, ")[1].splitlines()[0]) == 10000
    assert "LEFT, 1, 1, 0.0" in deck
    assert "YMIN, 2, 2, 0.0" in deck
    assert "ZMIN, 3, 3, 0.0" in deck
    assert deck.count("*NODE PRINT") == 1

    transfer = map_cuts(GLOBAL.nodes * STRAIN, CUTS)
    local = transfer.write_deck(tmp_path / "local.inp").read_text()
    for text in (deck, local):
        assert "*ELEMENT, TYPE=C3D8, ELSET=EALL" in text
        assert "*EL PRINT, ELSET=EALL, GLOBAL=YES\nS" in text
        assert "*NODE PRINT, NSET=LEFT, TOTALS=ONLY\nRF" in text
    assert "*NODE PRINT, NSET=RIGHT, TOTALS=ONLY\nRF" in local
    assert "*CLOAD" not in local and "*DLOAD" not in local
    bc = local.split("*BOUNDARY\n")[1].split("*")[0].splitlines()
    assert len(bc) == 54
    for row in transfer.mapped:
        assert f"*NSET, NSET=CUT{row.node_id}\n{row.node_id}\n" in local
        for dof, value in enumerate(row.u_mm, 1):
            assert f"CUT{row.node_id}, {dof}, {dof}, {_ccx_field(value)}" in bc  # <= 20 chars
    for mesh in (GLOBAL, transfer.mesh):
        # Right-handed rectangular bricks spanning the full cross-section.
        corners = mesh.nodes[mesh.elements]
        jac = corners[:, [1, 3, 4]] - corners[:, :1]
        volumes = np.linalg.det(jac)
        assert np.all(volumes > 0)
        assert volumes.sum() == pytest.approx(100 * np.ptp(mesh.nodes[:, 0]))


def _solve(ccx, deck, mesh, expected_forces, solver_version):
    run = subprocess.run(
        [ccx, "-i", deck.stem],
        cwd=deck.parent,
        timeout=60,
        text=True,
        capture_output=True,
        env={**os.environ, "OMP_NUM_THREADS": "1"},
    )
    log = run.stdout + run.stderr
    assert run.returncode == 0 and "Job finished" in log and "*ERROR" not in log, log
    parser = CalculiXResultParser(deck.stem, deck.parent)
    points = [(e, i) for e in range(1, len(mesh.elements) + 1) for i in range(1, 9)]
    frame = parser.parse_dat_stresses(
        solver_version=solver_version, expected_points=set(points)
    )
    sta = parser.parse_sta_file()
    assert len(sta["increments"]) == 1 and not sta["has_unconverged_attempts"]
    assert (frame.element_set, frame.step, frame.increment, frame.total_time) == (
        "EALL",
        1,
        1,
        1.0,
    )
    # Signed axial and parasitic components at every point. Scale is 100 MPa.
    stress = np.array([frame.stresses[p] for p in points]).reshape(-1, 8, 6)
    assert np.all(np.abs(stress - [100, 0, 0, 0, 0, 0]) <= 1)
    forces = parser.parse_dat_file()["reactions"]
    assert sorted(r["set"] for r in forces) == sorted(expected_forces)
    for row in forces:
        assert (row["fx"], row["fy"], row["fz"]) == pytest.approx(
            (expected_forces[row["set"]], 0, 0), abs=100
        )
    assert (
        abs(sum(row["fx"] for row in forces) + (10000 if mesh is GLOBAL else 0)) <= 100
    )

    disp = parser.parse_frd_file()["displacements"]
    ids = range(1, len(mesh.nodes) + 1)
    assert disp.keys() == set(ids)
    u = np.array([[disp[i][k] for k in ("dx", "dy", "dz")] for i in ids])
    np.testing.assert_allclose(u, mesh.nodes * STRAIN, rtol=0.01, atol=1e-9)
    ux = u[mesh.nodes[:, 0] == mesh.nodes[:, 0].max(), 0]
    print(
        f"native patch: u_x(x max) {ux.min():.6f}..{ux.max():.6f} mm, "
        f"sxx {stress[..., 0].min():.4f}..{stress[..., 0].max():.4f} MPa, "
        f"reactions {[(r['set'], round(r['fx'], 3)) for r in forces]}"
    )
    return u, stress


@pytest.mark.slow
def test_native_transfer_and_moved_cuts(tmp_path):
    ccx = shutil.which("ccx")
    if not ccx:
        pytest.skip("native tension patch not established: ccx absent")
    version = subprocess.run(
        [ccx, "-v"], cwd=tmp_path, timeout=10, capture_output=True, text=True
    )
    assert version.returncode in (0, 201)
    match = re.search(
        r"\bVersion (\S+)[ \t\r]*$", version.stdout + version.stderr, re.M
    )
    if not match or match[1] not in DAT_STRESS_VERSIONS:
        pytest.skip("native tension patch not established: unsupported DAT version")
    solver_version = match[1]

    u, _ = _solve(ccx, write_global(tmp_path / "global.inp"), GLOBAL, {"LEFT": -10000}, solver_version)
    overlap = []
    for cuts in (CUTS, WIDER):
        transfer = map_cuts(u, cuts)
        deck = transfer.write_deck(tmp_path / f"local{cuts[0]}.inp")
        mesh = transfer.mesh
        _, stress = _solve(ccx, deck, mesh, {"LEFT": -10000, "RIGHT": 10000}, solver_version)
        # Identical brick origins and integration-point ordering in the overlap.
        origins = mesh.nodes[mesh.elements[:, 0]]
        inside = (origins[:, 0] >= 100) & (origins[:, 0] < 200)
        overlap.append((origins[inside], stress[inside]))
    assert len(overlap[0][0]) == 80
    np.testing.assert_array_equal(overlap[0][0], overlap[1][0])
    assert np.max(np.abs(overlap[0][1] - overlap[1][1])) <= 1
