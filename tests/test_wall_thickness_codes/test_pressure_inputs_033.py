"""Direct pressure checks on synthetic pipe and collapse inputs."""

import pytest

from digitalmodel.structural.analysis.wall_thickness import (
    DesignFactors, DesignLoads, PipeGeometry, PipeMaterial,
)
from digitalmodel.structural.analysis.wall_thickness_codes import (
    Iso13623Strategy, Pd80102Strategy,
)


@pytest.fixture(params=[Iso13623Strategy, Pd80102Strategy])
def strategy(request):
    return request.param()


def test_pressure_and_zero_ovality(strategy):
    # Net 9 MPa, remaining wall 0.018 m, hoop = 9 * 0.5 / 0.036 = 125 MPa.
    checks = strategy.run_checks(PipeGeometry(.5, .02, .002),
                                 PipeMaterial("synthetic", 400e6, 500e6),
                                 DesignLoads(10e6, 1e6), DesignFactors())
    if isinstance(strategy, Iso13623Strategy):
        assert checks["pressure_containment"][0] == pytest.approx(125 * 1.39 / 400)
    else:
        assert checks["hoop_stress"][0] == pytest.approx(125 / (400 * .72))
    # With zero imperfection the lower characteristic pressure is the root.
    assert strategy._solve_collapse_pressure(20e6, 30e6, 0, .5, .02) == 20e6


def test_recheck_absolute_pressure_after_load_change(strategy):
    loads = DesignLoads(1e6)
    loads.external_pressure = -1e6
    with pytest.raises(ValueError, match="external_pressure"):
        strategy.run_checks(PipeGeometry(.5, .02), PipeMaterial("synthetic", 400e6, 500e6),
                            loads, DesignFactors())


@pytest.mark.parametrize("diameter,nu", [(True, .3), (.5, False)])
def test_boolean_pipe_properties(strategy, diameter, nu):
    with pytest.raises((TypeError, ValueError)):
        strategy.run_checks(PipeGeometry(diameter, .02),
                            PipeMaterial("synthetic", 400e6, 500e6, poissons_ratio=nu),
                            DesignLoads(1e6), DesignFactors())


@pytest.mark.parametrize("field,value", [
    ("p_p", float("nan")), ("p_el", float("nan")), ("f_0", float("nan")),
    ("f_0", -.005), ("t", 0), ("D", True),
])
def test_collapse_domain_before_zero_ovality_shortcut(strategy, field, value):
    args = dict(p_el=20e6, p_p=30e6, f_0=0, D=.5, t=.02)
    args[field] = value
    with pytest.raises((TypeError, ValueError), match=field):
        strategy._solve_collapse_pressure(**args)
