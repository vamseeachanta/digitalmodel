# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Value checks for the two defects fixed during the #3326 module review.

PS-09 and PS-11 are the #4979 audit identifiers.
"""

import pytest

from digitalmodel.hydrodynamics.passing_ship import (
    EnvironmentalConfig,
    PassingShipCalculator,
    UnitConverter,
    VesselConfig,
)


def _calculator():
    return PassingShipCalculator(
        VesselConfig(length=160, beam=20, draft=8, block_coefficient=2 * 0.8 / 3, midship_coefficient=0.8),
        VesselConfig(length=120, beam=15, draft=6, block_coefficient=2 * 0.8 / 3, midship_coefficient=0.8),
        EnvironmentalConfig(water_density=1025.0),
    )


def test_cache_key_follows_mutated_beam_and_density():
    """PS-09: every force is (2/3) rho U^2 A1 A2 times a geometry integral.

    The integral depends on lengths, separation and stagger only. Doubling
    the passing beam doubles A2 = B T Cm, so the sway force doubles exactly.
    Then density 1025 -> 1000 kg/m3 scales it by 1000/1025. Before the fix
    the cache, keyed on lengths and depth only, returned the first value.
    """
    calc = _calculator()
    first = calc.calculate_forces(48.0, 40.0, 4.0)["sway"]
    calc.passing_vessel.beam = 30.0
    doubled = calc.calculate_forces(48.0, 40.0, 4.0)["sway"]
    assert doubled == pytest.approx(2 * first, rel=1e-12)
    calc.environment.water_density = 1000.0
    lighter = calc.calculate_forces(48.0, 40.0, 4.0)["sway"]
    assert lighter == pytest.approx(2 * first * 1000 / 1025, rel=1e-12)
    # An unchanged repeat is still served from the cache.
    hits = calc.get_cache_stats()["hits"]
    assert calc.calculate_forces(48.0, 40.0, 4.0)["sway"] == lighter
    assert calc.get_cache_stats()["hits"] == hits + 1


def test_moment_converts_to_lbf_ft():
    """PS-11: 1 lbf ft = 4.44822 N x 0.3048 m, the class's own factors.

    So 1000 lbf ft = 1355.817456 N m. Before the fix the 'lbf.ft' target was
    unknown and the SI value was returned unchanged under the Imperial label.
    """
    converter = UnitConverter()
    n_m = 1000 * 4.44822 * 0.3048
    assert n_m == pytest.approx(1355.817456, rel=1e-12)
    converted = converter.convert_config({"moment": n_m}, "SI", "Imperial")
    assert converted["moment"] == pytest.approx(1000.0, rel=1e-12)
    back = converter.convert_config({"moment": 1000.0}, "Imperial", "SI")
    assert back["moment"] == pytest.approx(1355.817456, rel=1e-12)
    assert converter.convert(1.0, "lbf*ft", "N.m") == pytest.approx(1.355817456, rel=1e-12)
