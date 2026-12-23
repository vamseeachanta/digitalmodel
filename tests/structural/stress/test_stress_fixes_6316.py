"""Issue #6316: structural/stress maximum tension, 0.2 % offset, strain history.

Comparators are hand calculations from general methods; no standard value is
involved.

1. Pipe wall under tension T and moment M, no pressure: the axial stress at
   the outer fibre is T/A + M*ro/I and von Mises equals |axial|, so the
   maximum tension is T = A*(sigma_allow - M*ro/I). Pipe OD 0.24765 m,
   WT 0.034925 m: A = pi/4*(OD^2 - ID^2) = 0.0233400 m^2,
   I = pi/64*(OD^4 - ID^4) = 1.35582e-4 m^4; sigma_allow = 0.666*552 MPa.
2. Bilinear curve E 200 GPa, f_y 400 MPa, hardening 2 GPa. The 0.2 % offset
   line sigma = E*(eps - 0.002) meets 400 + 2000*(eps - 0.002) MPa at
   eps - 0.002 = 400/198000, so the proof stress is 400 + 2000*400/198000
   = 404.040 MPa.
3. Strain-driven uniaxial loading to 0.005 with E 200 GPa, yield 250 MPa,
   linear hardening H 2 GPa: total strain stays 0.005; plastic strain
   (0.005 - 250/200000)/(1 + 2/200) = 0.0037129; stress 250 + 2000*0.0037129
   = 257.426 MPa.
"""

import math

import numpy as np
import pytest

from digitalmodel.structural.stress.nonlinear import solve_nonlinear_stress
from digitalmodel.structural.stress.nonlinear import (
    LinearHardening,
    NonlinearStressAnalyzer,
    VonMisesYield,
)
from digitalmodel.structural.stress.stress_strain import (
    StressStrainAnalyzer,
    StressStrainCurve,
)
from digitalmodel.structural.stress.vm_stress import (
    LoadingCondition,
    MaterialProperties,
    PipeGeometry,
    PipeStressAnalyzer,
)

OD, WT = 0.24765, 0.034925
ID = OD - 2 * WT
AREA = math.pi / 4 * (OD**2 - ID**2)
INERTIA = math.pi / 64 * (OD**4 - ID**4)
SIGMA_ALLOW = 0.666 * 552e6


@pytest.fixture
def analyzer():
    material = MaterialProperties(
        yield_strength=5.52e8, ultimate_strength=6.20e8,
        elastic_modulus=2.1e11, poisson_ratio=0.3,
    )
    return PipeStressAnalyzer(PipeGeometry(OD, WT), material)


def test_hand_section_properties():
    assert AREA == pytest.approx(0.023340, rel=1e-4)
    assert INERTIA == pytest.approx(1.35582e-4, rel=1e-5)


@pytest.mark.parametrize(
    ("moment", "tension_hand"),
    [(0.0, 8.58061e6), (1.0e5, 6.44899e6), (4.6e5, -1.22485e6)],
)
def test_maximum_tension_uses_full_bending_stress(analyzer, moment, tension_hand):
    t_pos, t_neg = analyzer.calculate_maximum_tension(moment)
    sigma_b = moment * (OD / 2) / INERTIA
    assert AREA * (SIGMA_ALLOW - sigma_b) == pytest.approx(tension_hand, rel=1e-5)
    assert t_pos == pytest.approx(tension_hand, rel=1e-5)
    assert t_pos == pytest.approx(AREA * (SIGMA_ALLOW - sigma_b), rel=1e-9)
    assert t_neg == pytest.approx(-AREA * (SIGMA_ALLOW + sigma_b), rel=1e-9)


@pytest.mark.parametrize("moment", [0.0, 1.0e5, 4.6e5])
def test_maximum_tension_round_trip_reaches_allowable(analyzer, moment):
    t_pos, _ = analyzer.calculate_maximum_tension(moment)
    result = analyzer.calculate_combined_stress(
        LoadingCondition(axial_force=t_pos, bending_moment=moment)
    )
    assert result["von_mises"] / SIGMA_ALLOW == pytest.approx(1.0, rel=1e-9)


def _bilinear_curve():
    e, fy, h = 200e9, 400e6, 2e9
    strains = np.linspace(0.0, 0.02, 2001)
    stresses = np.where(strains <= fy / e, e * strains, fy + h * (strains - fy / e))
    return StressStrainCurve(list(strains), list(stresses))


def test_offset_yield_on_bilinear_curve():
    props = StressStrainAnalyzer().calculate_engineering_properties(_bilinear_curve())
    assert props["yield_strength_02"] / 1e6 == pytest.approx(404.040, abs=1e-3)


def test_ramberg_osgood_start_uses_offset_yield():
    fitted = StressStrainAnalyzer().fit_ramberg_osgood(_bilinear_curve())
    assert fitted["yield_strength"] / 1e6 == pytest.approx(404.040, abs=1e-3)


def test_strain_driven_solution_does_not_exceed_applied_strain():
    result = solve_nonlinear_stress(0.005, 200e9, 250e6, hardening_modulus=2e9)
    assert result["final_strain"] == pytest.approx(0.005, rel=1e-12)
    assert result["plastic_strain"] == pytest.approx(0.00375 / 1.01, rel=1e-6)
    assert result["final_stress"] / 1e6 == pytest.approx(257.426, abs=1e-3)


def test_failure_strain_above_applied_strain_is_not_reached():
    analyzer = NonlinearStressAnalyzer(
        elastic_modulus=200e9, poisson_ratio=0.3,
        yield_criterion=VonMisesYield(250e6),
        hardening_model=LinearHardening(2e9),
    )
    solution = analyzer.solve_incremental_plasticity(
        np.array([0.005, 0, 0, 0, 0, 0]), 10
    )
    assert max(s[0] for s in solution.strain_history) == pytest.approx(0.005)
    assert analyzer.predict_failure(solution, 0.006) is None
    assert analyzer.predict_failure(solution, 0.005) == 9
