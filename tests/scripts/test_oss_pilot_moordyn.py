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

import pytest

PILOT = Path(__file__).resolve().parents[2] / "scripts/oss_pilots/moordyn_catenary_pilot.py"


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
