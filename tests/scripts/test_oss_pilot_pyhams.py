"""pyHAMS OSS pilot (scripts/oss_pilots/pyhams_cylinder_pilot.py, #5779).

Comparator: the repository eigenfunction solution for a truncated floating
cylinder (``hydrodynamics.diffraction.analytical_cylinder``), radius 1 m,
draft 0.5 m, depth 10 m, density 1000 kg/m3. Mesh checks need no solver:
the wetted area of the 384-panel mesh is the inscribed-polygon area,
n_z*n_theta wall quads of width 2 r sin(pi/n) plus the polygon base,
n/2 r^2 sin(2 pi/n). The solver test skips when pyhams is absent.
"""

import importlib.util
import math
import sys
from pathlib import Path

import pytest

PILOT = Path(__file__).resolve().parents[2] / "scripts/oss_pilots/pyhams_cylinder_pilot.py"


@pytest.fixture(scope="module")
def pilot():
    spec = importlib.util.spec_from_file_location("_pyhams_pilot", PILOT)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    yield module
    sys.modules.pop(spec.name, None)


def test_mesh_area_and_outward_normals(pilot):
    nodes, panels = pilot.cylinder_panels(1.0, 0.5, 32, 6, 6)
    assert len(panels) == 32 * 6 + 32 * 5 + 32
    geometry = pilot.panel_normals_and_areas(nodes, panels)
    wall = 32 * 2 * math.sin(math.pi / 32) * 0.5
    base = 32 / 2 * math.sin(2 * math.pi / 32)
    assert sum(a for _, a in geometry) == pytest.approx(wall + base, rel=1e-9)
    for p, (n, _) in zip(panels, geometry):
        centre = [sum(nodes[v - 1][i] for v in p) / len(p) for i in range(3)]
        if all(abs(nodes[v - 1][2] + 0.5) < 1e-12 for v in p):
            assert n[2] == pytest.approx(-1.0)  # base faces down, into the water
        else:
            assert n[0] * centre[0] + n[1] * centre[1] > 0  # wall faces outward


def test_pnl_header_counts(pilot, tmp_path):
    nodes, panels = pilot.cylinder_panels(1.0, 0.5, 8, 2, 2)
    pilot.write_pnl(tmp_path / "HullMesh.pnl", nodes, panels)
    lines = (tmp_path / "HullMesh.pnl").read_text().splitlines()
    assert lines[3].split() == [str(len(panels)), str(len(nodes)), "0", "0"]


def test_missing_pyhams_raises_import_error(pilot, monkeypatch):
    monkeypatch.setitem(sys.modules, "pyhams", None)
    with pytest.raises(ImportError):
        pilot.run_pyhams(10.0, (1.0,), (8, 2, 2))


def test_heave_matches_analytical_finite_depth(pilot):
    pytest.importorskip("pyhams")
    # 192 panels (about 10 s). Recorded: A33 +1.7 %, B33 -2.7 % and -3.0 %.
    out = pilot.compare(10.0, (0.5, 1.0), (24, 4, 4))
    assert pilot.limit_failures(out, {"A33_rel": 0.04, "B33_rel": 0.04}, 2) == []


def test_missing_capytaine_raises_import_error(pilot, monkeypatch):
    monkeypatch.setitem(sys.modules, "capytaine", None)
    with pytest.raises(ImportError):
        pilot.run_capytaine(10.0, (1.0,), (8, 2, 2))


def test_capytaine_cross_check_same_mesh(pilot):
    """pyHAMS against Capytaine on the same 192 panels, depth 10 m.

    Representation check only (two solvers, one mesh). Recorded on aarch64,
    pyHAMS 1.3.1 and Capytaine 3.1.0, omega 0.5 and 1 rad/s: A33 +4.9 to
    +5.0 %, B33 +3.8 to +4.2 %, A11 -3.3 %, B11 -7.0 to -7.1 %, X3 -0.4 to
    -0.7 %, X1 +0.2 %. Limits: 8 % on radiation, 2 % on excitation.
    """
    pytest.importorskip("pyhams")
    pytest.importorskip("capytaine")
    out = pilot.cross_check(10.0, (0.5, 1.0), (24, 4, 4))
    assert pilot.limit_failures(out["rel"], CROSS_CHECK_LIMITS, 2) == []


# Radiation 8 %, excitation 2 % (test_capytaine_cross_check_same_mesh).
CROSS_CHECK_LIMITS = {"A33_kg": 0.08, "B33_Ns_m": 0.08, "A11_kg": 0.08, "B11_Ns_m": 0.08,
                      "X3_N_m": 0.02, "X1_N_m": 0.02}


def test_limit_check_fails_a_trailing_nan(pilot):
    # Before: max(abs(v) for v in [-0.004, nan]) < 0.02 passed.
    rel = {key: [0.0, 0.0] for key in CROSS_CHECK_LIMITS}
    rel["X3_N_m"] = [-0.004, float("nan")]
    assert pilot.limit_failures(rel, CROSS_CHECK_LIMITS, 2) == ["X3_N_m"]
    rel["X3_N_m"] = [-0.004, 0.019]
    assert pilot.limit_failures(rel, CROSS_CHECK_LIMITS, 2) == []


def test_limit_check_fails_a_short_or_missing_series(pilot):
    rel = {key: [0.0, 0.0] for key in CROSS_CHECK_LIMITS}
    rel["A33_kg"] = [0.0]
    del rel["X1_N_m"]
    assert pilot.limit_failures(rel, CROSS_CHECK_LIMITS, 2) == ["A33_kg", "X1_N_m"]


def test_cross_check_rejects_a_short_series(pilot, monkeypatch):
    # Before: zip paired [1, 1] with [1] and reported one passing comparison.
    keys = tuple(CROSS_CHECK_LIMITS)
    hams = {key: [1.0, 1.0] for key in keys}
    capy = {key: [1.0, 1.0] for key in keys}
    capy["X3_N_m"] = [1.0]
    monkeypatch.setattr(pilot, "run_pyhams", lambda *a, **k: hams)
    monkeypatch.setattr(pilot, "run_capytaine", lambda *a, **k: capy)
    with pytest.raises(ValueError, match="X3_N_m"):
        pilot.cross_check(10.0, (0.5, 1.0), (8, 2, 2))
    capy["X3_N_m"] = [1.0, 1.0]
    out = pilot.cross_check(10.0, (0.5, 1.0), (8, 2, 2))
    assert pilot.limit_failures(out["rel"], CROSS_CHECK_LIMITS, 2) == []
