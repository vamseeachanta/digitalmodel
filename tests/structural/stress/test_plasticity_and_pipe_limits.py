"""Closed-form proportional loading, principal strain and bore traction checks."""

import math

import numpy as np
import pytest

from digitalmodel.structural.stress.nonlinear import (
    LinearHardening, NonlinearSolution, NonlinearStressAnalyzer, TrescaYield,
    VonMisesYield, calculate_nonlinear_response, solve_nonlinear_stress,
)
from digitalmodel.structural.stress.pipe_wall_stress import (
    PipeWallStressInput, pipe_wall_stress_at_fraction,
)

E, FY, H = 200e9, 250e6, 10e9


def test_integer_uniaxial_yield():
    stress = np.array([260000000, 0, 0, 0, 0, 0], dtype=np.int32)
    vm = VonMisesYield(FY)
    assert vm.evaluate(stress) == pytest.approx(10e6)
    assert vm.derivative(stress) == pytest.approx([1, -.5, -.5, 0, 0, 0])


@pytest.mark.parametrize("steps", [0, -1, True, 1.5])
def test_increment_count(steps):
    with pytest.raises(ValueError, match="num_increments"):
        solve_nonlinear_stress(.005, E, FY, num_increments=steps)
    assert solve_nonlinear_stress(.005, E, FY, num_increments=1)["final_stress"] == FY


@pytest.mark.parametrize("steps", [1, 10])
def test_radial_return(steps):
    # J2 consistency for pure shear, G = 80 GPa.
    analyzer = NonlinearStressAnalyzer(E, .25, VonMisesYield(FY), LinearHardening(H))
    result = analyzer.solve_incremental_plasticity(np.array([0, 0, 0, .01, 0, 0]), steps)
    dp = (math.sqrt(3) * 800e6 - FY) / (240e9 + H)
    assert all(step.converged for step in result.load_steps)
    assert math.sqrt(3) * result.final_stress[3] == pytest.approx(FY + H * dp)


@pytest.mark.parametrize("sign", [-1, 1])
def test_tresca_shear(sign):
    analyzer = NonlinearStressAnalyzer(E, .25, TrescaYield(FY))
    result = analyzer.solve_incremental_plasticity(np.array([0, 0, 0, sign*.0017, 0, 0]), 1)
    assert result.load_steps[0].converged
    assert result.final_stress == pytest.approx([0, 0, 0, sign*FY/2, 0, 0], abs=1e-6)


def test_stress_controlled_coupon():
    stress = [np.array([300e6, 0, 0, 0, 0, 0])]
    result = calculate_nonlinear_response(stress, E, FY, H)
    assert result["plastic_strains"] == pytest.approx([50e6 / H])
    assert result["strains"] == pytest.approx([300e6 / E + 50e6 / H])
    with pytest.raises(ValueError, match="yield"):
        calculate_nonlinear_response(stress, E, FY)


@pytest.mark.parametrize("steps", [1, 3, 10])
@pytest.mark.parametrize("h", [0, H])
def test_coupon_work(steps, h):
    analyzer = NonlinearStressAnalyzer(E, .25, VonMisesYield(FY), LinearHardening(h))
    result = analyzer.solve_incremental_plasticity(np.array([.005, 0, 0, 0, 0, 0]), steps)
    dp = (.005*E - FY) / (E + h)
    assert analyzer.calculate_plastic_work(result) == pytest.approx((FY + .5*h*dp)*dp)


def test_rotated_principal_strain():
    analyzer = NonlinearStressAnalyzer(E, .25, VonMisesYield(FY))
    history = [np.array([.001, 0, 0, 0, 0, 0]), np.array([.0005, .0005, 0, .001, 0, 0])]
    for strain in history:
        result = NonlinearSolution(strain_history=[strain])
        assert analyzer.predict_failure(result, .0011) is None
        assert analyzer.predict_failure(result, .00099) == 0


def test_bore_traction_for_unsigned_pressure():
    pipe = PipeWallStressInput(.2, .1, .1, np.uint32(30000000), 0, 0, 0, 0)
    assert pipe_wall_stress_at_fraction(pipe, 0).radial_pa == pytest.approx(-30e6)
