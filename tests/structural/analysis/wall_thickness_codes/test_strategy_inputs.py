"""Synthetic SI cases for the public wall-thickness strategies."""

from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.structural.analysis.wall_thickness import (
    DesignFactors, DesignLoads, PipeGeometry, PipeMaterial,
)
from digitalmodel.structural.analysis.wall_thickness_codes import (
    ApiRp1111Strategy, ApiRp2rdStrategy, ApiStd2rdStrategy,
    AsmeB314Strategy, AsmeB318Strategy, DnvStF101Strategy, DnvStF201Strategy,
)

PIPE = PipeGeometry(0.5, 0.02)
STEEL = PipeMaterial("synthetic", 450e6, 530e6)
DNV = (DnvStF101Strategy, DnvStF201Strategy)
NET = (*DNV, ApiRp1111Strategy, ApiRp2rdStrategy, ApiStd2rdStrategy, AsmeB318Strategy)


@pytest.mark.parametrize("strategy", NET)
def test_unsigned_pressure_difference(strategy):
    # 0 - 1 MPa = -1 MPa, including in the hoop and interaction checks.
    loads = DesignLoads(np.uint32(0), np.uint32(1_000_000))
    checks = strategy().run_checks(PIPE, STEEL, loads, DesignFactors())
    pressure = "pressure_containment" if strategy in DNV else "burst"
    assert checks[pressure][1]["p_net"] == -1e6
    assert max(u for u, _ in checks.values()) < 1
    if strategy is DnvStF101Strategy:
        # Smaller positive root of the collapse cubic at 20.000 mm.
        assert checks["combined_loading"][0] == pytest.approx(1 / 24.147653)
    if strategy is AsmeB318Strategy:
        assert checks["burst"][0] == pytest.approx(-1 / (2 * 450 * 0.02 * 0.72 / 0.5))
    if strategy is ApiRp2rdStrategy:
        assert checks["hoop"][1]["sigma_h"] == pytest.approx(-1e6 * 0.46 / 0.04)


@pytest.mark.parametrize("strategy", (*NET, AsmeB314Strategy))
@pytest.mark.parametrize("field,value", [
    ("outer_diameter", True), ("fabrication_tolerance", np.bool_(False)),
    ("corrosion_allowance", False), ("smys", True),
    ("youngs_modulus", True), ("poissons_ratio", False),
])
def test_boolean_section_inputs(strategy, field, value):
    pipe, steel = PIPE, STEEL
    if hasattr(pipe, field):
        pipe = replace(pipe, **{field: value})
    else:
        steel = replace(steel, **{field: value})
    with pytest.raises(ValueError, match=field):
        strategy().run_checks(pipe, steel, DesignLoads(30e6), DesignFactors())


@pytest.mark.parametrize("strategy", DNV)
@pytest.mark.parametrize("value", [None, False, "", "unknown"])
def test_dnv_class_and_route(strategy, value):
    loads = DesignLoads(0, 1e6)
    with pytest.raises(ValueError, match="safety_class"):
        strategy().run_checks(PIPE, STEEL, loads, DesignFactors(value))
    with pytest.raises(ValueError, match="fabrication_type"):
        strategy().run_checks(PIPE, replace(STEEL, fabrication_type=value), loads, DesignFactors())


@pytest.mark.parametrize("field", ["t", "f_y"])
@pytest.mark.parametrize("value", [float("nan"), float("inf"), False, "", "1", 0, -1])
def test_collapse_requires_positive_scalars(field, value):
    args = {"t": 0.02, field: value}
    with pytest.raises(ValueError, match=field):
        DnvStF101Strategy().characteristic_collapse(PIPE, STEEL, **args)


@pytest.mark.parametrize("wall", [None, 0.25, 0.3])
def test_collapse_requires_a_wall_and_open_bore(wall):
    with pytest.raises(ValueError, match="wall"):
        DnvStF101Strategy().characteristic_collapse(PIPE, STEEL, wall)


def test_small_collapse_pressure_resolves_physical_root():
    # Arithmetic only. F101 cubic at D=1 m, t=0.0001 m, E=207 GPa,
    # nu=0.3, fy=432 MPa. The root is below both component pressures.
    result = DnvStF101Strategy().characteristic_collapse(PipeGeometry(1, 0.01), STEEL, 1e-4)
    elastic = 2 * 207e9 * 1e-12 / 0.91
    plastic = 2 * 432e6 * 1e-4
    roots = np.roots([1, -elastic, -plastic**2 - elastic * plastic * 50, elastic * plastic**2])
    expected, = [r.real for r in roots if r.imag == 0 and 0 < r.real < elastic]
    assert result["p_c"] == pytest.approx(expected, rel=1e-5)


def test_f201_pressure_limit():
    # Hand balance on 17.500 mm wall, 432 MPa governing strength.
    resistance = (2 * 0.0175 / 0.4825) * (2 / 3**0.5) * 432e6 / (1.15 * 1.138)
    strategy = DnvStF201Strategy(gamma_SC={"medium": 1.138})
    checks = strategy.run_checks(PIPE, STEEL, DesignLoads(30e6), DesignFactors())
    assert checks["pressure_containment"][0] == pytest.approx(30e6 / resistance)
    assert checks["pressure_containment"][0] > 1


@pytest.mark.parametrize("field", ["alpha_U", "gamma_dyn", "gamma_m", "gamma_SC"])
@pytest.mark.parametrize("value", [float("nan"), float("inf"), True, "", "1", 0, -1])
def test_f201_refuses_invalid_factors(field, value):
    override = {"medium": value} if field == "gamma_SC" else value
    with pytest.raises(ValueError, match=field):
        DnvStF201Strategy(**{field: override}).run_checks(PIPE, STEEL, DesignLoads(30e6), DesignFactors())


@pytest.mark.parametrize("table", [{}, {"low": 1.046}, {"medium": None}, False, ""])
def test_f201_requires_selected_factor(table):
    with pytest.raises(ValueError, match="gamma_SC"):
        DnvStF201Strategy(gamma_SC=table).run_checks(PIPE, STEEL, DesignLoads(30e6), DesignFactors())


def test_strength_factor_cannot_raise_specified_strength():
    with pytest.raises(ValueError, match="alpha_U"):
        DnvStF201Strategy(alpha_U=1.2).run_checks(PIPE, STEEL, DesignLoads(30e6), DesignFactors())
