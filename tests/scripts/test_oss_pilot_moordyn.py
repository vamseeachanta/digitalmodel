"""MoorDyn OSS pilot (scripts/oss_pilots/moordyn_catenary_pilot.py).

Comparator for the grounded case is the closed-form inextensible grounded
catenary (Irvine, *Cable Structures*, 1981), as used in
tests/marine_ops/marine_engineering/catenary/test_solver_seabed_contact.py:
a = z = 100 m and w = 100 N/m give H = w a = 10 kN and T_top = H + w z = 20 kN.
MoorDyn needs a finite EA (1e9 N; strain about 2e-5), so a 0.5 % band covers
elasticity, lumped-mass discretisation and the dynamic-relaxation residual.
The MoorDyn tests skip cleanly when the optional package is absent.
"""

import importlib.util
import sys
from pathlib import Path

import numpy as np
import pytest

PILOT = Path(__file__).resolve().parents[2] / "scripts/oss_pilots/moordyn_catenary_pilot.py"
# Published to 0.1 N in docs/oss-landscape/hydro-mooring.md, Table 2.
SURGE_PEAKS_N = {20: 46_809.5, 40: 45_555.0, 80: 45_692.5}


@pytest.fixture(scope="module")
def pilot():
    spec = importlib.util.spec_from_file_location("_moordyn_pilot", PILOT)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    yield module
    sys.modules.pop(spec.name, None)


def test_case_weights_match_worked_examples(pilot):
    grounded = pilot.CASES["grounded"]
    # Submerged weight recovered from MoorDyn's mass and diameter inputs.
    buoyancy = pilot.RHO * 3.141592653589793 * grounded.diameter**2 / 4.0
    assert (grounded.mass_per_length - buoyancy) * pilot.G == pytest.approx(100.0, rel=1e-12)
    assert grounded.length == pytest.approx(373.205, abs=5e-4)
    assert pilot.CASES["suspended"].weight == 1962.0


def test_repo_solver_runs_without_moordyn(pilot):
    # Fixture value: tests/fixtures/test_vectors/mooring_risers/mooring_catenary_solver.yaml
    ours = pilot.repo_catenary(pilot.CASES["suspended"])
    assert ours["converged"]
    assert ours["H"] == pytest.approx(671447.442408, abs=5e-7)


def test_missing_moordyn_raises_import_error(pilot, monkeypatch):
    monkeypatch.setitem(sys.modules, "moordyn", None)
    with pytest.raises(ImportError):
        pilot.run_moordyn_line(pilot.CASES["grounded"], segments=10)


def test_pilot_coupling_intervals(pilot, tmp_path):
    import math
    from unittest.mock import Mock

    solver = Mock()
    solver.Init.return_value = 0
    solver.Step.return_value = [0, 0, 0]
    case = pilot.CASES["grounded_surge"]
    start = [case.span_x, 0, 0]
    pilot._simulate(solver, case, tmp_path / "pilot.txt", start, 2e-4, 1, 2)
    first = solver.Step.call_args_list[40]
    assert first.args[1] == start
    assert first.args[2][0] * first.args[4] == pytest.approx(5 * math.sin(2 * math.pi / 200))


def test_moordyn_grounded_line_matches_closed_form(pilot):
    pytest.importorskip("moordyn")
    md = pilot.run_moordyn_line(pilot.CASES["grounded"], segments=20)
    assert md["H"] == pytest.approx(10_000.0, rel=5e-3)
    assert md["T"] == pytest.approx(20_000.0, rel=5e-3)


def test_recorded_surge_peaks_and_amplification(pilot):
    """Recompute the synthetic third-cycle peaks without the optional solver."""
    # MoorDyn 2.7.2 Step returns from run_moordyn_line with the default
    # 2 s hold and 0.0002 s internal step. Time starts at the end of the hold.
    path = Path(__file__).resolve().parents[1] / "fixtures/moordyn/grounded_surge.csv"
    forces = np.genfromtxt(path, delimiter=",", names=True)
    np.testing.assert_array_equal(forces["surge_s"], np.arange(400, 601) / 20)
    case = pilot.CASES["grounded_surge"]
    assert (case.surge_amp, case.surge_period) == (5.0, 10.0)
    static = pilot.repo_catenary(case, offset=case.surge_amp)
    assert static["converged"]
    assert round(static["T"], 3) == 23_744.929
    for segments, expected in SURGE_PEAKS_N.items():
        peak = np.hypot(forces[f"fx{segments}_N"], forces[f"fz{segments}_N"]).max()
        assert round(peak, 1) == expected
        if segments == 40:
            assert round(peak / static["T"], 2) == 1.92


@pytest.mark.slow
@pytest.mark.parametrize("segments", SURGE_PEAKS_N)
def test_moordyn_surge_peaks(pilot, monkeypatch, segments):
    """Repeat the published surge comparison at each mesh resolution."""
    pytest.importorskip("moordyn")
    monkeypatch.setattr(pilot, "CASES", {"grounded_surge": pilot.CASES["grounded_surge"]})
    row, = pilot.compare(segments=segments)
    assert round(row["moordyn"]["T_max_dynamic"], 1) == SURGE_PEAKS_N[segments]
    if segments == 40:
        assert round(row["dynamic_amplification"], 2) == 1.92
