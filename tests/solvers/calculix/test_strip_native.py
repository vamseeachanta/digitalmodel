"""Independent solid comparison for #5585 step 7 with CalculiX 2.21, 2.22 or 2.23."""

import os
import re
import shutil
import subprocess
from math import sqrt

import numpy as np
import pytest

from digitalmodel.solvers.calculix import CalculiXResultParser, INPWriter
from digitalmodel.solvers.calculix.result_parser import DAT_STRESS_VERSIONS

# A 1 mm slice of the infinite plate, nu=0. Use 1 mm along x to limit
# shear locking, with four equal C3D8 layers through the 10.000 mm wall.
LAYERS = 4
DZ = 10 / LAYERS


def write_strip(path, bays, clamped):
    nx = 1000 // bays
    # Duplicate the complete section at x=500 for two independent bays.
    nodes = [
        (bay * nx + x, y, layer * DZ - 5)
        for bay in range(bays)
        for x in range(nx + 1)
        for layer in range(LAYERS + 1)
        for y in (0, 1)
    ]
    ids = np.arange(len(nodes)).reshape(bays, nx + 1, LAYERS + 1, 2)
    # Standard brick ordering. P1 is the bottom face, acting inward (+z).
    stride = 2 * (LAYERS + 1)
    bottom = np.array([0, stride, stride + 1, 1])
    cells = ids[:, :-1, :-1, 0].reshape(-1, 1) + np.r_[bottom, bottom + 2]
    writer = INPWriter(np.array(nodes), {"Hexahedron 8": {"connectivity": cells}})
    writer.add_material("STRIP", 200000.0, 0.0)
    writer.add_element_set("BASE", list(range(0, len(cells), LAYERS)))
    writer.add_node_set("SLICE", list(range(len(nodes))))
    writer.add_boundary_condition("SLICE", 2)
    ends = ids[:, [0, -1]]
    if clamped:
        # Block longitudinal displacement through the full depth at both ends.
        support = anchor = ends
    else:
        # Only the midplane rests on the support. One axial datum per bay
        # prevents translation while leaving the faces free to rotate.
        support = ends[:, :, LAYERS // 2]
        anchor = support[:, 0]
    writer.add_node_set("SUPPORT", support.ravel().tolist())
    writer.add_node_set("ANCHOR", anchor.ravel().tolist())
    writer.add_boundary_condition("SUPPORT", 3)
    writer.add_boundary_condition("ANCHOR", 1)
    writer.add_pressure("BASE", 0.001, face="P1")
    writer.add_step(dat_force_sets=("SUPPORT",), dat_stress_set="EALL")
    writer.write(path)
    return ids, cells


def section_moment(sxx):
    """Average over one x cell and unit width, integrate z*sxx through depth."""
    # CalculiX gauss.f, gauss3d2. Points 1..4 below each layer center,
    # 5..8 above it. Every Gauss point has equal weight in these bricks.
    centers = (np.arange(LAYERS) + 0.5) * DZ - 5
    z = centers[:, None] + np.repeat([-1, 1], 4) * DZ / (2 * sqrt(3))
    return np.sum(sxx * z) * DZ / 8


def test_moment_quadrature():
    # Independent hand field sigma_x = 100 + 12z MPa. Constant stress
    # contributes zero. The slope gives 12 * (10^3/12) = 1000 N mm/mm.
    assert section_moment(np.full((4, 8), 100.0)) == pytest.approx(0, abs=1e-12)
    faces = np.array([55, 85, 115, 145])[:, None] + np.array([-1, 1]) * 5 * sqrt(3)
    assert section_moment(np.repeat(faces, 4, axis=1)) == pytest.approx(1000)


@pytest.mark.parametrize("clamped", [False, True])
def test_independent_support_deck(tmp_path, clamped):
    path = tmp_path / "strip.inp"
    ids, cells = write_strip(path, 2, clamped)
    text = path.read_text()
    assert "*ELEMENT, TYPE=C3D8, ELSET=EALL" in text
    assert "*DLOAD\nBASE, P1, 0.001" in text
    assert "*NODE PRINT, NSET=SUPPORT, TOTALS=ONLY\nRF" in text
    assert "*EL PRINT, ELSET=EALL, GLOBAL=YES\nS" in text
    assert len(cells) == 4000
    assert cells[0].tolist() == [0, 10, 11, 1, 2, 12, 13, 3]
    assert not np.intersect1d(cells[:2000], cells[2000:]).size
    nodes = text.split("*NODE\n", 1)[1].split("*", 1)[0].splitlines()
    assert sum(float(row.split(",")[1]) == 500 for row in nodes) == 20
    assert "SUPPORT, 3, 3, 0.0" in text
    assert "ANCHOR, 1, 1, 0.0" in text
    for name, expected in (
        ("SUPPORT", ids[:, [0, -1]] if clamped else ids[:, [0, -1], 2]),
        ("ANCHOR", ids[:, [0, -1]] if clamped else ids[:, 0, 2]),
    ):
        rows = text.split(f"*NSET, NSET={name}\n")[1].split("*")[0]
        assert (
            list(map(int, rows.replace(",", " ").split()))
            == (expected.ravel() + 1).tolist()
        )


@pytest.mark.skipif(not shutil.which("ccx"), reason="Native gap: ccx unavailable")
@pytest.mark.parametrize("bays", [1, 2])
@pytest.mark.parametrize("clamped", [False, True], ids=["simple", "fixed"])
def test_native_strip(tmp_path, bays, clamped):
    path = tmp_path / "strip.inp"
    ids, cells = write_strip(path, bays, clamped)
    run = subprocess.run(
        ["ccx", "-i", path.stem],
        cwd=tmp_path,
        capture_output=True,
        text=True,
        timeout=60,
        env={**os.environ, "OMP_NUM_THREADS": "1"},
    )
    log = run.stdout + run.stderr
    assert run.returncode == 0 and "*ERROR" not in log.upper(), log[-2000:]
    version = re.search(r"\bCalculiX Version ([^,\s]+)", log)
    assert version and version[1] in DAT_STRESS_VERSIONS, "Unsupported DAT stress format"
    parser = CalculiXResultParser(path.stem, tmp_path)
    frame = parser.parse_dat_stresses(
        solver_version=version[1],
        expected_points={(e, p) for e in range(1, len(cells) + 1) for p in range(1, 9)},
    )
    assert (frame.step, frame.increment, frame.total_time, frame.element_set) == (
        1,
        1,
        1,
        "EALL",
    )
    reactions = parser.parse_dat_file()["reactions"]
    assert len(reactions) == 1 and reactions[0]["set"] == "SUPPORT"
    assert reactions[0]["fz"] == pytest.approx(-1, rel=0.01)
    u = parser.parse_frd_file()["displacements"]
    nx = 1000 // bays
    sxx = np.array([frame.stresses[key][0] for key in sorted(frame.stresses)])
    stresses = sxx.reshape(bays, nx, LAYERS, 8)
    # Hand oracles use qL^4/(384EI) and qL^2. No solver-derived targets.
    w = (0.15625 if clamped else 0.78125) / bays**4
    mid = (1000 / 24 if clamped else 125) / bays**2
    for bay, stress in zip(ids, stresses, strict=True):
        print(
            f"native strip bays={bays} clamped={clamped}: hand w {w}, native "
            f"{u[bay[nx // 2, LAYERS // 2][0] + 1]['dz']:.6f}; hand M {mid:.4f}, native "
            f"{section_moment(stress[nx // 2]):.4f}"
        )
        for node in bay[nx // 2, LAYERS // 2]:
            assert u[node + 1]["dz"] == pytest.approx(w, rel=0.02)
        for cell in (stress[nx // 2 - 1], stress[nx // 2]):
            assert section_moment(cell) == pytest.approx(mid, rel=0.05)
        if clamped:
            for cell in (stress[0], stress[-1]):
                assert section_moment(cell) == pytest.approx(
                    -1000 / (12 * bays**2), rel=0.05
                )
