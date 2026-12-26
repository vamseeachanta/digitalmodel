"""The phases T-M grid uses the analyser's DNV-ST-F101 combined check (#7264).

The grid kept its own copy of the combined check, with gamma_SC from the
pressure-containment row (1.138, medium) and its own pressure term. Each grid
cell shall equal ``WallThicknessAnalyzer.check_combined_loading`` at the same
loads, so a later fix to the analyser reaches the plot too.
"""

import math

import numpy as np
import pytest

from digitalmodel.structural.analysis import wall_thickness_phases as phases
from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    DesignFactors,
    DesignLoads,
    FabricationType,
    SafetyClass,
    WallThicknessAnalyzer,
)
from digitalmodel.structural.analysis.wall_thickness_phases import PipeDefinition


def _pipe(**kw):
    """D 0.6 m, t 20 mm, X65 seamless: the example in #7264."""
    base = dict(outer_diameter=0.6, wall_thickness=0.020, grade="X65",
                smys=448e6, smts=531e6)
    base.update(kw)
    return PipeDefinition(**base)


def _analyser_util(pipe, p_i, p_e, T, M, sc=SafetyClass.MEDIUM):
    analyzer = WallThicknessAnalyzer(
        geometry=pipe.to_geometry(),
        material=pipe.to_material(),
        loads=DesignLoads(internal_pressure=p_i, external_pressure=p_e,
                          bending_moment=M, effective_tension=T),
        factors=DesignFactors(safety_class=sc),
        code=DesignCode.DNV_ST_F101,
    )
    return analyzer.check_combined_loading()[0]


CASES = [
    # (pipe kwargs, p_i, p_e, safety class)
    ({}, 0.0, 10e6, SafetyClass.MEDIUM),             # empty pipe, #7264 example
    ({}, 20e6, 10e6, SafetyClass.MEDIUM),            # internal overpressure
    ({"corrosion_allowance": 0.003}, 15e6, 2e6, SafetyClass.HIGH),
    ({"fabrication_type": FabricationType.UOE}, 0.0, 0.0, SafetyClass.LOW),
]


@pytest.mark.parametrize("pipe_kw,p_i,p_e,sc", CASES)
def test_every_grid_cell_matches_check_combined_loading(pipe_kw, p_i, p_e, sc):
    pipe = _pipe(**pipe_kw)
    # First, last and middle samples of a grid built as the plot builds it.
    T_1d = np.linspace(-4.0e6, 4.0e6, 5)
    M_1d = np.linspace(-1.5e6, 1.5e6, 3)
    T_grid, M_grid = np.meshgrid(T_1d, M_1d)
    grid = phases._dnv_combined_utilisation_grid(T_grid, M_grid, pipe, p_i, p_e, sc)
    for idx in np.ndindex(T_grid.shape):
        expected = _analyser_util(pipe, p_i, p_e, T_grid[idx], M_grid[idx], sc)
        assert math.isclose(grid[idx], expected, rel_tol=1e-12), idx


def test_moment_term_uses_other_limit_state_gamma_sc():
    """No pressure: u = gamma_m gamma_SC M / M_p with gamma_SC 1.14 (medium)."""
    pipe = _pipe()
    M = np.array([[1.0e6]])
    u = phases._dnv_combined_utilisation_grid(np.zeros((1, 1)), M, pipe, 0.0, 0.0)
    t2, D = 0.020, 0.6
    M_p = 448e6 * 1.0 * (D - t2) ** 2 * t2          # alpha_fab 1.00, seamless
    assert math.isclose(u[0, 0], 1.15 * 1.14 * 1.0e6 / M_p, rel_tol=1e-12)


def test_pressure_term_comes_from_the_analyser(monkeypatch):
    """The grid takes the pressure term the analyser reports, not its own copy.

    The #5984 term (gamma_m gamma_SC p_e / p_c for external overpressure) is
    added to the analyser separately; the grid shall then follow without edit.
    """
    real_check = WallThicknessAnalyzer.check_combined_loading

    def patched(self):
        util, details = real_check(self)
        return util, {**details, "pressure_ratio": -0.872}

    monkeypatch.setattr(WallThicknessAnalyzer, "check_combined_loading", patched)
    u = phases._dnv_combined_utilisation_grid(
        np.zeros((1, 1)), np.zeros((1, 1)), _pipe(), 0.0, 10e6
    )
    assert math.isclose(u[0, 0], 0.872, rel_tol=1e-12)


def test_numpy_integer_grid_and_pressures_accepted():
    pipe = _pipe()
    T = np.array([[0, 1_000_000]], dtype=np.int32)
    M = np.array([[0, 0]], dtype=np.int32)
    u = phases._dnv_combined_utilisation_grid(T, M, pipe, np.int32(0), np.int64(10_000_000))
    assert math.isclose(u[0, 1], _analyser_util(pipe, 0.0, 10e6, 1e6, 0.0), rel_tol=1e-12)


@pytest.mark.parametrize("bad", [
    np.array([[np.nan]]), np.array([[np.inf]]), np.array([[True]]),
    np.array([[1 + 0j]]), np.ma.masked_array([[1.0]], mask=[[True]]),
    np.array([[np.timedelta64(1, "s")]]), np.array([["1.0"]]),
])
def test_bad_grid_entries_refused(bad):
    good = np.zeros((1, 1))
    with pytest.raises((TypeError, ValueError)):
        phases._dnv_combined_utilisation_grid(bad, good, _pipe(), 0.0, 0.0)
    with pytest.raises((TypeError, ValueError)):
        phases._dnv_combined_utilisation_grid(good, bad, _pipe(), 0.0, 0.0)


@pytest.mark.parametrize("bad", [
    float("nan"), float("inf"), -1.0, True, np.bool_(False), None, 1 + 0j, "10",
])
def test_bad_pressures_refused(bad):
    g = np.zeros((1, 1))
    with pytest.raises((TypeError, ValueError)):
        phases._dnv_combined_utilisation_grid(g, g, _pipe(), bad, 0.0)
    with pytest.raises((TypeError, ValueError)):
        phases._dnv_combined_utilisation_grid(g, g, _pipe(), 0.0, bad)


def test_grid_shapes_must_match():
    with pytest.raises(ValueError):
        phases._dnv_combined_utilisation_grid(
            np.zeros((2, 2)), np.zeros((2, 3)), _pipe(), 0.0, 0.0
        )


@pytest.mark.parametrize("bad", ["medium", None, 1, True])
def test_safety_class_must_be_enum(bad):
    g = np.zeros((1, 1))
    with pytest.raises(TypeError):
        phases._dnv_combined_utilisation_grid(g, g, _pipe(), 0.0, 0.0, bad)
