"""Issue #4265 item 5: ANSYS thickness exponent selected by DNV class.

DNV-RP-C203 (October 2011) section 2.4.1 with Tables 2-1 to 2-3, as held in
``digitalmodel.fatigue.c203_sn_tables``: t_ref = 25 mm for welded details
other than tubular joints, no credit below it, and class-specific k.
Hand calculation: S_corr = S * max(1, (t / 25)**k); N = 10**(log a1 - m1 log10 S)
above the 1e7 knee, N = 10**(log a2 - m2 log10 S) below it.
"""

from math import log10

import pytest

from digitalmodel.ansys.fatigue_postprocessor import (
    FatigueConfig,
    FatigueLoadCase,
    FatiguePostprocessor,
    SNcurve,
)
from digitalmodel.fatigue import c203_sn_tables as c203


def hand_life(curve_class, stress):
    p = c203.BILINEAR[curve_class]
    first = 10 ** (p.log_a1_air - p.m1 * log10(stress))
    return first if first <= c203.N_KNEE_AIR else 10 ** (p.log_a2 - p.m2 * log10(stress))


def damage(curve_class, thickness_mm, **extra):
    config = FatigueConfig(
        sn_curve=SNcurve.from_dnv(curve_class),
        load_cases=[FatigueLoadCase(stress_range_mpa=100.0, num_cycles=1e5)],
        actual_thickness_mm=thickness_mm,
        design_fatigue_factor=1.0,
        **extra,
    )
    return FatiguePostprocessor().calculate_fatigue_damage(config).total_damage


@pytest.mark.parametrize("curve_class", ["B1", "C", "D", "F", "W3"])
def test_class_exponent_at_40_mm(curve_class):
    stress = 100.0 * (40.0 / 25.0) ** c203.BILINEAR[curve_class].k
    life = hand_life(curve_class, stress)
    assert damage(curve_class, 40.0) == pytest.approx(1e5 / life, rel=1e-9)


@pytest.mark.parametrize("curve_class", ["C", "D", "F"])
def test_no_credit_below_reference(curve_class):
    assert damage(curve_class, 20.0) == pytest.approx(damage(curve_class, 25.0), rel=1e-12)


def test_explicit_exponent_still_applies():
    p = c203.BILINEAR["C"]
    stress = 100.0 * (40.0 / 25.0) ** 0.3
    life = 10 ** (p.log_a1_air - p.m1 * log10(stress))
    assert damage("C", 40.0, thickness_exponent=0.3) == pytest.approx(1e5 / life, rel=1e-9)


def test_tabulated_class_rejects_other_reference_thickness():
    with pytest.raises(ValueError, match="25 mm"):
        damage("C", 40.0, reference_thickness_mm=32.0)


def test_untabulated_curve_requires_explicit_exponent():
    config = FatigueConfig(
        sn_curve=SNcurve(name="custom", log_a1=12.0, m1=3.0, log_a2=16.0, m2=5.0,
                         N_transition=1e7, threshold_mpa=0.0, environment="custom"),
        load_cases=[FatigueLoadCase(stress_range_mpa=100.0, num_cycles=1e5)],
        actual_thickness_mm=40.0,
    )
    with pytest.raises(ValueError, match="thickness_exponent"):
        FatiguePostprocessor().calculate_fatigue_damage(config)
