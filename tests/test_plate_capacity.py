"""Plate buckling calculators: hand values (migrated for #2674, #949).

This file tested ``digitalmodel.analysis.plate_capacity``,
``digitalmodel.analysis.multi_plate_analyzer`` and
``digitalmodel.calculations.plate_buckling``. The package reorganisation removed
all three paths, so the module skipped itself at collection and ran nothing.

The calculators now live in ``digitalmodel.infrastructure.calculations.plate_buckling``.
The tests of ``ElasticBucklingCalculator``, ``SlendernessCalculator``,
``UltimateStrengthCalculator`` and ``UsageFactorCalculator`` are migrated there,
each with a hand value in place of the old "greater than zero" checks. The
tests of ``PlateProperties``, ``AppliedLoads``, ``PlateBucklingAnalyzer``,
``MultiPlateAnalyzer`` and the legacy plate builders are deleted: their API is
gone. (``structural.structural_analysis`` has a different ``PlateBucklingAnalyzer``
with its own tests under ``tests/structural/structural_analysis``.)

Plate: E = 210 GPa, nu = 0.3, t = 12 mm, b = 0.8 m, l = 3.0 m.
Elastic base: pi^2 E / (12 (1 - nu^2)) (t / b)^2
  = 9.869604 x 210e9 / 10.92 x 0.015^2 = 4.270502e7 Pa.
Buckling coefficients as coded in ``BucklingCoefficients`` for simply supported
edges: k = 4 for uniaxial compression, k = 5.34 + 4 (b / l)^2 for shear with
l > b. These tests check the arithmetic of the module against these
coefficients; they do not re-establish the coefficients from a source.
"""

import math

import pytest

from digitalmodel.infrastructure.calculations.plate_buckling import (
    ElasticBucklingCalculator,
    PlateEdgeCondition,
    SlendernessCalculator,
    UltimateStrengthCalculator,
    UsageFactorCalculator,
)

E, NU, T, B, L = 210e9, 0.3, 0.012, 0.8, 3.0
BASE = 4.270502e7  # Pa, hand value above


@pytest.fixture
def calc():
    return ElasticBucklingCalculator()


def test_base_factor_hand_value(calc):
    assert calc.calculate_base_factor(E, NU, T, B) == pytest.approx(BASE, rel=1e-6)


@pytest.mark.parametrize(
    "youngs_modulus, poisson_ratio, thickness",
    [(0.0, NU, T), (E, 0.6, T), (E, NU, 0.0)],
)
def test_base_factor_refuses_invalid_inputs(
    calc, youngs_modulus, poisson_ratio, thickness
):
    with pytest.raises(ValueError):
        calc.calculate_base_factor(youngs_modulus, poisson_ratio, thickness, B)


def test_longitudinal_elastic_stress_hand_values(calc):
    # Simply supported: 4 x 4.270502e7 = 1.708201e8 Pa
    simple = calc.calculate_longitudinal_buckling_stress(E, NU, T, B, L)
    assert simple == pytest.approx(1.708201e8, rel=1e-6)
    # Clamped, coefficient 7.0 as coded: 7 x 4.270502e7 = 2.989351e8 Pa
    clamped = calc.calculate_longitudinal_buckling_stress(
        E, NU, T, B, L, PlateEdgeCondition.CLAMPED
    )
    assert clamped == pytest.approx(2.989351e8, rel=1e-6)


def test_shear_elastic_stress_hand_value(calc):
    # k = 5.34 + 4 (0.8 / 3.0)^2 = 5.624444; 5.624444 x 4.270502e7 = 2.401920e8 Pa
    shear = calc.calculate_shear_buckling_stress(E, NU, T, B, L)
    assert shear == pytest.approx(2.401920e8, rel=1e-6)


def test_all_elastic_stresses_repeat_the_single_results(calc):
    stresses = calc.calculate_all_elastic_buckling_stresses(E, NU, T, B, L)
    assert stresses["longitudinal"] == pytest.approx(1.708201e8, rel=1e-6)
    assert stresses["shear"] == pytest.approx(2.401920e8, rel=1e-6)
    assert stresses["transverse"] == pytest.approx(
        calc.calculate_transverse_buckling_stress(E, NU, T, B, L), rel=1e-12
    )


def test_slenderness_hand_values():
    # sqrt(355 / 500) = 0.842615
    assert SlendernessCalculator.calculate_slenderness_ratio(
        355e6, 500e6
    ) == pytest.approx(0.842615, rel=1e-6)
    assert SlendernessCalculator.calculate_slenderness_ratio(355e6, 0.0) == 0.0


def test_characteristic_resistance_hand_values():
    fy = 355e6
    # Serviceability, lambda 0.8: 355e6 / sqrt(1 + 0.8^4) = 2.990063e8 Pa
    assert (
        UltimateStrengthCalculator.calculate_characteristic_resistance_serviceability(
            fy, 0.8
        )
        == pytest.approx(2.990063e8, rel=1e-6)
    )
    # Ultimate, lambda 0.5 (< 1): 355e6 / sqrt(1 + 0.5^4) = 3.444006e8 Pa
    assert UltimateStrengthCalculator.calculate_characteristic_resistance_ultimate(
        fy, 0.5
    ) == pytest.approx(3.444006e8, rel=1e-6)
    # Ultimate, lambda 1.5 (>= 1): 355e6 / (sqrt(2) x 1.5) = 1.673486e8 Pa
    assert UltimateStrengthCalculator.calculate_characteristic_resistance_ultimate(
        fy, 1.5
    ) == pytest.approx(1.673486e8, rel=1e-6)


def test_usage_factor_hand_values():
    assert UsageFactorCalculator.calculate_usage_factor(100e6, 200e6) == pytest.approx(
        0.5
    )
    assert UsageFactorCalculator.calculate_usage_factor(100e6, 0.0) == math.inf
