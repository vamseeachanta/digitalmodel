"""Optional MoorDyn adapter (#5778).

Comparator: grounded inextensible catenary (Irvine, *Cable Structures*,
1981) as in tests/marine_ops/marine_engineering/catenary/
test_solver_seabed_contact.py: anchor on the bed, fairlead 100 m above it,
w = 100 N/m, 200 m on the bed, horizontal touchdown. H = w a with a = z =
100 m gives H = 10 kN and T_top = H + w z = 20 kN. EA = 1e6 kN (strain about
2e-5). Dynamic reference: the pilot run recorded in
docs/oss-landscape/hydro-mooring.md Table 2 (5 m, 10 s surge, 20 segments,
peak over the third cycle 46 809.5 N). Drag and added-mass coefficients are
the pilot's test assumptions, not design values.
MoorDyn tests skip when the optional package is absent.
"""

from __future__ import annotations

import math
import sys

import pytest

from digitalmodel.subsea.mooring_analysis import moordyn_adapter as md
from digitalmodel.subsea.mooring_analysis.models import LineType, MooringLineProperties

S = math.sqrt(100.0**2 + 2 * 100.0 * 100.0)  # suspended arc, 173.205 m
XS = 100.0 * math.acosh(2.0)  # suspended span, 131.696 m
HYDRO = md.HydroCoefficients(1.2, 1.0, 0.2, 0.0, "test assumption (pilot), not a design value")


def grounded_line(**changes) -> md.MoorDynLine:
    props = MooringLineProperties(LineType.CHAIN, 200.0 + S, 50.0, 1.0e4, 100.0 / md.G, 1.0e6)
    args = dict(properties=props, horizontal_span_m=200.0 + XS, rise_m=100.0, water_depth_m=100.0,
                hydrodynamic_diameter_m=0.05, hydro=HYDRO, water_density_kg_m3=1025.0)
    args.update(changes)
    return md.MoorDynLine(**args)


def test_mass_per_length_recovers_submerged_weight():
    line = grounded_line()
    buoyancy = 1025.0 * math.pi * 0.05**2 / 4.0
    assert (line.mass_per_length_kg_m - buoyancy) * md.G == pytest.approx(100.0, rel=1e-12)
    assert line.fairlead_m == [200.0 + XS, 0.0, 0.0]
    text = md._input_file(line, 20, 2e-4)
    assert f"{line.mass_per_length_kg_m!r}" in text and "1000000000.0" in text


def test_repository_comparator_is_the_closed_form():
    ours = md._repository_catenary(grounded_line())
    assert ours["H_kn"] == pytest.approx(10.0, rel=5e-4)
    assert ours["T_kn"] == pytest.approx(20.0, rel=5e-4)


def test_inputs_are_refused():
    with pytest.raises(ValueError, match="basis"):
        md.HydroCoefficients(1.2, 1.0, 0.2, 0.0, " ")
    with pytest.raises(ValueError):
        md.HydroCoefficients(-1.2, 1.0, 0.2, 0.0, "x")
    with pytest.raises(ValueError):
        grounded_line(rise_m=120.0)
    with pytest.raises(ValueError, match="chord"):
        grounded_line(horizontal_span_m=400.0)
    with pytest.raises(ValueError):
        grounded_line(water_density_kg_m3=float("nan"))
    line = grounded_line()
    with pytest.raises(ValueError, match="start"):
        md.fairlead_tension_history(line, [0.0, 0.1], [1.0, 1.1])
    with pytest.raises(ValueError, match="increase"):
        md.fairlead_tension_history(line, [0.0, 0.0], [0.0, 0.1])
    with pytest.raises(ValueError):
        md.segment_convergence_check(line, segments=(40, 20))


def test_missing_moordyn_raises_import_error(monkeypatch):
    monkeypatch.setitem(sys.modules, "moordyn", None)
    with pytest.raises(ImportError):
        md.static_fairlead_load(grounded_line(), segments=10)


def test_static_residual_against_closed_form():
    pytest.importorskip("moordyn")
    check = md.static_residual_check(grounded_line(), segments=20, tolerance=0.005)
    assert check["passed"], check
    assert check["moordyn"]["T_kn"] == pytest.approx(20.0, rel=5e-3)


def test_surge_history_reproduces_the_pilot_peak():
    pytest.importorskip("moordyn")
    times = [0.05 * i for i in range(601)]
    surge = [5.0 * math.sin(2 * math.pi * t / 10.0) for t in times]
    hist = md.fairlead_tension_history(grounded_line(), times, surge, segments=20)
    assert hist["tension_kn"][0] == hist["T_kn"]
    third_cycle = hist["tension_kn"][401:]
    assert max(third_cycle) == pytest.approx(46.8095, rel=0.01)


def test_prescribed_intervals(monkeypatch):
    # MoorDyn 2.7.2 Point.cpp advances x_start + v * dt.
    from unittest.mock import Mock

    solver = Mock()
    solver.Init.return_value = 0
    solver.GetLineN.return_value = 0
    solver.GetLineNodePos.return_value = [0, 0, 0]
    solver.Step.return_value = [0, 0, 0]
    monkeypatch.setitem(sys.modules, "moordyn", solver)
    line = grounded_line()
    md.fairlead_tension_history(line, [0, 0.5, 1], [0, 0.5, 0], [0, 0, 1])
    first, last = solver.Step.call_args_list[-2:]
    assert first.args[1:3] == (line.fairlead_m, [1, 0, 0])
    assert last.args[1][0] == line.horizontal_span_m + 0.5
    assert last.args[2] == [-1, 0, 2]
