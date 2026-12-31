# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Section properties by hand and float-overflow refusals (#7102, revision C).

Hand values: OD 0.5 m, ID 0.45 m, E 207 GPa, nu 0.3 (synthetic inputs).
A = pi/4 (0.25 - 0.2025) = pi/4 x 0.0475; I = pi/64 (0.0625 - 0.04100625)
= pi/64 x 0.02149375; G = 207e9 / 2.6.
"""

import math

import pytest

from digitalmodel.drilling_riser import section as s


def test_section_properties_match_hand_values():
    p = s.section_properties(0.5, 0.45, 207.0e9, 0.3)
    area = math.pi / 4 * 0.0475
    inertia = math.pi / 64 * 0.02149375
    g = 207.0e9 / 2.6
    assert p.area == pytest.approx(area, rel=1e-12)
    assert p.moment_of_inertia == pytest.approx(inertia, rel=1e-12)
    assert p.polar_moment == pytest.approx(2 * inertia, rel=1e-12)
    assert p.shear_modulus == pytest.approx(g, rel=1e-12)
    assert p.axial_stiffness == pytest.approx(207.0e9 * area, rel=1e-12)
    assert p.bending_stiffness == pytest.approx(207.0e9 * inertia, rel=1e-12)
    assert p.torsional_stiffness == pytest.approx(g * 2 * inertia, rel=1e-12)
    assert round(p.area, 6) == 0.037306
    assert round(p.moment_of_inertia, 9) == 0.001055072


def test_imperial_layer_converts_inches_and_ksi():
    p = s.section_properties_imperial(21.0, 19.25, 30000.0, 0.3)
    q = s.section_properties(21.0 * 0.0254, 19.25 * 0.0254, 30000.0 * 6_894_757.293178, 0.3)
    assert p == q


@pytest.mark.parametrize("call", [
    lambda: s.moment_of_inertia(1.0e100, 0.0),
    lambda: s.cross_sectional_area(1.0e200, 0.0),
    lambda: s.section_properties(1.0e100, 0.0, 207.0e9, 0.3),
    lambda: s.section_properties(1.0e70, 0.0, 1.0e300, 0.3),
    lambda: s.section_properties_imperial(10**300, 0, 30000.0, 0.3),
])
def test_float_overflow_is_refused_with_value_error(call):
    with pytest.raises(ValueError, match="float"):
        call()
