"""Hand-worked checks of the fibre rope / sling stiffness and creep helpers."""
import math

import pytest

from digitalmodel.marine_ops.installation import fibre_sling as F


def test_stiffness_and_elongation():
    assert F.line_stiffness(600000.0, 60.0) == pytest.approx(10000.0)
    assert F.elastic_elongation(6000.0, 60.0, 600000.0) == pytest.approx(0.6)
    assert F.axial_strain(6000.0, 600000.0) == pytest.approx(0.01)
    assert F.axial_stiffness_from_strain(6000.0, 0.01) == pytest.approx(600000.0)
    # 20 % of a 10 MN break load at 1 % strain
    assert F.axial_stiffness_from_break_fraction(10000.0, 0.2, 0.01) == pytest.approx(200000.0)
    assert F.secant_axial_stiffness(1000.0, 3000.0, 0.01, 0.02) == pytest.approx(200000.0)
    assert F.load_fraction(2000.0, 10000.0) == pytest.approx(0.2)
    assert F.non_dimensional_stiffness(200000.0, 10000.0) == pytest.approx(20.0)
    assert F.springs_in_series(100.0, 100.0) == pytest.approx(50.0)


def test_areas_and_densities():
    assert F.rope_nominal_area(100.0) == pytest.approx(2500 * math.pi)
    assert F.rope_effective_area(100.0, 4, 0.63) == pytest.approx(0.63 * 4 * 2500 * math.pi)
    assert F.apparent_modulus(1000.0, 4.0) == 250.0
    assert F.linear_density_to_density(5.0, 0.005) == pytest.approx(1000.0)


def test_dynamic_stiffness_tenacity_and_creep():
    assert F.dynamic_stiffness_linear_mean_load(20.0, 30.0, 25.0) == pytest.approx(25.0)
    # #5743 review: ABS (2011, upd. 2014) Section 3 Eqs. 3.1-3.2 define EA and Kr; Eq. 3.3 adds
    # amplitude and period, so the mean-load-only form and its 50 % reference are assumptions.
    assert "Eq. 3.2" in F.non_dimensional_stiffness.__doc__
    doc = F.dynamic_stiffness_linear_mean_load.__doc__
    assert "Eq. 3.3" in doc and "Assumption" in doc and "50 % MBS reference" in doc
    assert "Sec. 2" not in F.__doc__ and "Eqs. 3.1 and 3.2" in F.__doc__
    assert "delta F / delta eps" in F.__doc__
    # 1 N/tex at specific gravity 0.97 is 970 MPa
    assert F.tenacity_to_break_stress_mpa(1.0, 0.97) == pytest.approx(970.0)
    rate = F.power_law_creep_rate(30.0, 2.0e-6, 2.0)
    assert rate == pytest.approx(1.8e-3)
    assert F.creep_strain_constant_rate(rate, 10.0) == pytest.approx(1.8e-2)
