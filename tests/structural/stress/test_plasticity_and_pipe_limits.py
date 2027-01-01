"""Closed-form proportional loading, principal strain and bore traction checks."""

import math

import numpy as np
import pytest

from digitalmodel.structural.stress.nonlinear import (
    LinearHardening, LoadStep, NonlinearSolution, NonlinearStressAnalyzer, TrescaYield,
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


# Round 2 (the second reader): Tresca corners, missing inputs, power-law work
# and incomplete histories. E = 200 GPa and nu = 0.25 give 2G = 160 GPa.
from digitalmodel.structural.stress.nonlinear import IsotropicHardening  # noqa: E402

CORNER_STRAIN = np.array([.0019, .0014, -.0011, 0, 0, 0])


def _tresca_faces(stress):
    x, y, z, xy, yz, zx = stress
    return np.linalg.eigvalsh([[x, xy, zx], [xy, y, yz], [zx, yz, z]])[::-1]


@pytest.mark.parametrize("sign", [1, -1])
def test_tresca_corner_return(sign):
    # Trial (480, 400, 0) MPa; the main-face return gives sigma1 = 365 < 400,
    # so both faces sigma1 - sigma3 and sigma2 - sigma3 are active:
    # 2ga + gb = 230/160e3 and ga + 2gb = 150/160e3 give 376.667/126.667 MPa.
    # The negated strain exercises the opposite corner (sigma2 = sigma3).
    analyzer = NonlinearStressAnalyzer(E, .25, TrescaYield(FY))
    result = analyzer.solve_incremental_plasticity(sign * CORNER_STRAIN, 1)
    assert result.load_steps[0].converged
    expected = sign * np.array([1130 / 3, 1130 / 3, 380 / 3, 0, 0, 0]) * 1e6
    assert result.final_stress == pytest.approx(expected, abs=1e-3)
    assert sum(result.final_stress[:3]) == pytest.approx(880e6 * sign)
    s1, s2, s3 = _tresca_faces(result.final_stress)
    assert (s1 - s3, max(s1 - s2, s2 - s3)) == pytest.approx((FY, FY))
    assert result.equivalent_plastic_strain_history == pytest.approx([2.375e-3 / 3])


def test_tresca_corner_with_hardening_and_rotation():
    # Linear H = 10 GPa: p = 380e6/(480e9 + 20e9) = 7.6e-4, ga - gb = 5e-4,
    # so ga = 6.3e-4, gb = 1.3e-4 and the principal stresses are
    # (379.2, 379.2, 121.6) MPa with sigma_y = 257.6 MPa. A 30 degree rotation
    # about z must give the rotated stress.
    analyzer = NonlinearStressAnalyzer(E, .25, TrescaYield(FY), LinearHardening(H))
    c, s = math.cos(math.pi / 6), math.sin(math.pi / 6)
    rot = np.array([[c, -s, 0], [s, c, 0], [0, 0, 1]])

    def voigt(tensor, shear):
        return np.array([tensor[0, 0], tensor[1, 1], tensor[2, 2],
                         shear * tensor[0, 1], shear * tensor[1, 2], shear * tensor[0, 2]])

    strain = voigt(rot @ np.diag(CORNER_STRAIN[:3]) @ rot.T, 2)
    result = analyzer.solve_incremental_plasticity(strain, 1)
    assert result.load_steps[0].converged
    expected = voigt(rot @ np.diag([379.2e6, 379.2e6, 121.6e6]) @ rot.T, 1)
    assert result.final_stress == pytest.approx(expected, abs=1e-3)
    assert result.equivalent_plastic_strain_history == pytest.approx([7.6e-4])


BAD_ENTRIES = [np.nan, np.inf, None, True, np.timedelta64(1, "s"), 1j, "1"]


@pytest.mark.parametrize("bad", BAD_ENTRIES)
def test_tresca_and_principal_strain_refuse_bad_entries(bad):
    stress = np.array([0, 300e6, 0, 0, 0, 0], dtype=object)
    stress[0] = bad
    with pytest.raises(ValueError, match="stress"):
        TrescaYield(FY).evaluate(stress)
    with pytest.raises(ValueError, match="stress"):
        TrescaYield(FY).derivative(stress)
    strain = np.array([0, .001, 0, 0, 0, 0], dtype=object)
    strain[5] = bad
    analyzer = NonlinearStressAnalyzer(E, .25, VonMisesYield(FY))
    with pytest.raises(ValueError, match="strain"):
        analyzer.predict_failure(NonlinearSolution(strain_history=[strain]), .002)


def test_tresca_refuses_masked_and_short_stress():
    masked = np.ma.array([np.nan, 300e6, 0, 0, 0, 0], mask=[1, 0, 0, 0, 0, 0])
    with pytest.raises(ValueError):
        TrescaYield(FY).evaluate(masked)
    with pytest.raises(ValueError, match="6-component"):
        TrescaYield(FY).evaluate(np.array([300e6, 0, 0]))
    assert TrescaYield(FY).evaluate(np.array([300e6, 0, 0, 0, 0, 0], dtype=np.int32)) == (
        pytest.approx(25e6))


@pytest.mark.parametrize("bad", [np.nan, None, True, np.timedelta64(1, "s"), 1j, "250e6", -1.0])
def test_response_refuses_missing_strength(bad):
    stress = [np.array([300e6, 0, 0, 0, 0, 0])]
    with pytest.raises((TypeError, ValueError), match="yield_stress"):
        calculate_nonlinear_response(stress, E, bad, H)
    with pytest.raises((TypeError, ValueError), match="elastic_modulus"):
        calculate_nonlinear_response(stress, bad, FY, H)
    with pytest.raises(ValueError, match="stress_history"):
        calculate_nonlinear_response([np.array([np.nan, 0, 0, 0, 0, 0])], E, FY, H)
    result = calculate_nonlinear_response(stress, np.int32(200000), np.int32(250), H / 1e6)
    assert result["strains"] == pytest.approx([300e6 / 200000 + (300e6 - 250) / 10e3])


@pytest.mark.parametrize("steps", [1, 10])
def test_power_law_work(steps):
    # p solves E(0.005 - p) = 250e6 + 2e9 p**0.5: p = 0.003185589714.
    # Work = 250e6 p + (2e9/1.5) p**1.5 = 1,036,128.04 J/m3.
    analyzer = NonlinearStressAnalyzer(E, .25, VonMisesYield(FY), IsotropicHardening(2e9, .5))
    result = analyzer.solve_incremental_plasticity(np.array([.005, 0, 0, 0, 0, 0]), steps)
    p = result.plastic_strain_history[-1][0]
    assert p == pytest.approx(0.003185589714, rel=1e-9)
    assert analyzer.calculate_plastic_work(result) == pytest.approx(1036128.04, abs=0.01)


def test_incomplete_history_refused():
    analyzer = NonlinearStressAnalyzer(E, .25, VonMisesYield(FY))
    stresses = [np.array([250e6, 0, 0, 0, 0, 0]), np.array([300e6, 0, 0, 0, 0, 0])]
    with pytest.raises(ValueError, match="plastic_strain_history"):
        analyzer.calculate_plastic_work(
            NonlinearSolution(stress_history=stresses, plastic_strain_history=[np.zeros(6)]))
    with pytest.raises(ValueError, match="equivalent_plastic_strain_history"):
        analyzer.calculate_plastic_work(NonlinearSolution(
            stress_history=stresses, plastic_strain_history=[np.zeros(6)] * 2,
            equivalent_plastic_strain_history=[0.0]))


@pytest.mark.parametrize("steps", [np.timedelta64(3, "s"), np.float64(2.0), None])
def test_increment_count_refuses_time_and_float(steps):
    with pytest.raises(ValueError, match="num_increments"):
        solve_nonlinear_stress(.005, E, FY, num_increments=steps)
    assert solve_nonlinear_stress(.005, E, FY, num_increments=np.int32(2))["final_stress"] == FY


def test_positional_solution_preserves_convergence_and_work():
    analyzer = NonlinearStressAnalyzer(E, .25, VonMisesYield(FY))
    z = analyzer.solve_incremental_plasticity(np.array([.0025, 0, 0, 0, 0, 0]), np.int32(2))
    copy = NonlinearSolution(z.load_steps, z.stress_history, z.strain_history,
                             z.plastic_strain_history, z.convergence_history)
    assert analyzer.calculate_plastic_work(copy) == pytest.approx(FY * (.0025 - FY/E))
    assert copy.convergence_history is z.convergence_history
    assert copy.equivalent_plastic_strain_history == []


def test_tresca_work_without_equivalent_history_at_face_change():
    analyzer = NonlinearStressAnalyzer(E, .25, TrescaYield(FY))
    z = analyzer.solve_incremental_plasticity(np.array([.002, .0015625, -.0011875, 0, 0, 0]), 2)
    # Both active faces shorten axis 3. At the corner, sigma3 = 150 MPa
    # and the elastic strain is (150 - .25*(400 + 400))/200000.
    work = FY * (.0011875 - .00025)
    assert analyzer.calculate_plastic_work(z) == pytest.approx(work)
    z.equivalent_plastic_strain_history = []
    assert analyzer.calculate_plastic_work(z) == pytest.approx(work)


@pytest.mark.parametrize("h", [0, H])
def test_work_without_equivalent_history_on_reload(h):
    analyzer = NonlinearStressAnalyzer(E, .25, VonMisesYield(FY), LinearHardening(h))
    axial = np.array([1, 0, 0, 0, 0, 0], dtype=np.int32)
    z = NonlinearSolution(
        stress_history=[np.int32(s) * axial for s in (FY + h*.001, 0, FY + h*.002)],
        plastic_strain_history=[p * axial for p in (.001, .001, .002)],
    )
    assert analyzer.calculate_plastic_work(z) == pytest.approx(FY*.002 + h*.002**2/2)


def test_equivalent_strain_preserves_work_across_an_unsampled_reversal():
    analyzer = NonlinearStressAnalyzer(E, .25, VonMisesYield(FY))
    axial = np.array([1, 0, 0, 0, 0, 0], dtype=np.int32)
    full = NonlinearSolution(
        load_steps=[LoadStep(i, (i + 1) / 3, True) for i in range(3)],
        stress_history=[np.int32(s) * axial for s in (FY, -FY, FY)],
        plastic_strain_history=[p * axial for p in (.001, 0, .002)],
    )
    # Compression reverses both stress and plastic flow, so its work is positive.
    work = FY * .001 + (-FY) * (-.001) + FY * .002
    assert analyzer.calculate_plastic_work(full) == pytest.approx(work)

    sampled = NonlinearSolution(
        load_steps=full.load_steps[::2],
        stress_history=full.stress_history[::2],
        plastic_strain_history=full.plastic_strain_history[::2],
        equivalent_plastic_strain_history=[.001, .004],
    )
    assert analyzer.calculate_plastic_work(sampled) == pytest.approx(work)


def test_work_refuses_plastic_increment_at_elastic_endpoint():
    analyzer = NonlinearStressAnalyzer(E, .25, VonMisesYield(FY))
    z = NonlinearSolution(stress_history=[np.zeros(6)],
                          plastic_strain_history=[[.001, 0, 0, 0, 0, 0]])
    with pytest.raises(ValueError, match="yield"):
        analyzer.calculate_plastic_work(z)


def test_work_requires_a_vector_of_equivalent_strains():
    analyzer = NonlinearStressAnalyzer(E, .25, VonMisesYield(FY))
    z = NonlinearSolution(stress_history=[np.zeros(6)], plastic_strain_history=[np.zeros(6)],
                          equivalent_plastic_strain_history=np.empty((0, 1)))
    with pytest.raises(ValueError, match="equivalent_plastic_strain_history"):
        analyzer.calculate_plastic_work(z)
