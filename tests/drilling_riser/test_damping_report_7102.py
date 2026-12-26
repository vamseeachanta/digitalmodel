"""Report revision I, drilling_riser.damping, worked by hand (#7102)."""

import math

import pytest

from digitalmodel.drilling_riser import damping

F1_HZ, F2_HZ, ZETA = 0.05, 0.5, 0.01


def test_rayleigh_coefficients_by_hand():
    w1, w2 = 2.0 * math.pi * F1_HZ, 2.0 * math.pi * F2_HZ
    alpha, beta = damping.rayleigh_damping_coefficients(w1, w2, ZETA)
    # alpha = 2 zeta w1 w2 / (w1 + w2); beta = 2 zeta / (w1 + w2)
    assert alpha == pytest.approx(2 * 0.01 * 0.314159265 * 3.14159265 / 3.45575192, rel=1e-8)
    assert beta == pytest.approx(2 * 0.01 / 3.45575192, rel=1e-8)
    assert alpha == pytest.approx(0.00571198664, rel=1e-8)
    assert beta == pytest.approx(0.00578745, rel=1e-6)


def test_modal_damping_returns_target_at_both_frequencies():
    w1, w2 = 2.0 * math.pi * F1_HZ, 2.0 * math.pi * F2_HZ
    alpha, beta = damping.rayleigh_damping_coefficients(w1, w2, ZETA)
    assert damping.modal_damping_equivalent(alpha, beta, F1_HZ) == pytest.approx(ZETA, rel=1e-12)
    assert damping.modal_damping_equivalent(alpha, beta, F2_HZ) == pytest.approx(ZETA, rel=1e-12)
    # Minimum at sqrt(w1 w2): 2 zeta sqrt(w1 w2) / (w1 + w2) = 0.02 sqrt(10) / 11
    f_mid = math.sqrt(F1_HZ * F2_HZ)
    assert damping.modal_damping_equivalent(alpha, beta, f_mid) == pytest.approx(
        0.02 * math.sqrt(10.0) / 11.0, rel=1e-12)
    assert 0.02 * math.sqrt(10.0) / 11.0 == pytest.approx(0.00574960, abs=1e-8)


@pytest.mark.parametrize("material, joint", [("aluminium", "bare"), ("steel", "welded"), ("Steel", "bare")])
def test_f17_unknown_key_is_value_error_naming_choices(material, joint):
    with pytest.raises(ValueError, match="steel"):
        damping.structural_damping_ratio(material, joint)


def test_f18_coefficient_units_documented():
    doc = damping.rayleigh_damping_coefficients.__doc__
    assert "[1/s]" in doc and "[s]" in doc
    doc = damping.modal_damping_equivalent.__doc__
    assert "[1/s]" in doc and "[s]" in doc
