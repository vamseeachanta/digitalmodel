import math
from pathlib import Path
from runpy import run_path

import pytest


SCRIPTS = Path(__file__).resolve().parents[2] / "scripts/python/digitalmodel/analysis"


@pytest.mark.parametrize("ends", [(0, 100), (100, 0)])
def test_arc_length_between_endpoints(ends):
    arc_length = run_path(str(SCRIPTS / "catenary_solver.py"))["arc_length"]
    # For y = 100 cosh(x/100), the arc-length integrand is cosh(x/100).
    assert arc_length(*ends, 100, 0, 0) == pytest.approx(100 * math.sinh(1))


@pytest.mark.parametrize("rise", [10, 0])
def test_horizontal_force_from_vertex(rise):
    calculate = run_path(str(SCRIPTS / "catenary_equation.py"))["catenaryEquation"]
    result = calculate({"F": 1000, "w": 50, "d": rise})
    # With a = H/w = 20 m, the endpoint is at x/a = acosh(1 + rise/a).
    x_over_a = math.acosh(1 + rise / 20)
    arc = 20 * math.sinh(x_over_a)
    assert result["S"] == pytest.approx(arc)
    assert result["X"] == pytest.approx(20 * x_over_a)
    assert result["W"] == pytest.approx(50 * arc)
    assert result["THorizontal"] == 1000
    assert result["b"] == pytest.approx(1 / 20)


@pytest.mark.parametrize("force, weight, rise", [(0, 50, 10), (1000, 0, 10), (1000, 50, -0.01)])
def test_horizontal_force_rejects_invalid_geometry(force, weight, rise):
    calculate = run_path(str(SCRIPTS / "catenary_equation.py"))["catenaryEquation"]
    with pytest.raises(ValueError):
        calculate({"F": force, "w": weight, "d": rise})
