# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""rop_models findings of the drilling module report, revision N (#7856).

F11: WarrenROP.predict returned 0.0 ft/hr for a NaN input or a NaN
coefficient (max(0.0, nan) is 0.0) and took a boolean as a number.
F12: the finite-difference sensitivities divided by 2 delta after the lower
point was clamped at zero, so below delta the slope was understated.
Expected values are hand calculations, never module output.
"""
import math

import numpy as np
import pytest

from digitalmodel.well.drilling.rop_models import BourgoineYoungROP, WarrenROP

# Assumed coefficients; a5 = 1 makes ROP linear in WOB, so the exact slope
# is ROP / WOB and a central difference of any width reproduces it.
# Keep the revision N hand value below independent of the field-unit inputs.
BY = dict(
    a1=1.0 + math.log(4) / 2.303, a2=0.1 / (1000 * 2.303),
    a3=0.2 * 9e-6 / 2.303, a4=0.3 * 0.052 / (1000 * 2.303),
    a5=1.0, a6=0.6, a7=0.5, a8=0.0, pore_gradient_ppg=10.0,
)
CASE = dict(depth_ft=10000.0, rpm=120.0, bit_dia_in=8.5, overbalance_kpsi=0.5, bit_wear=0.2)


def by_rop_per_klb():
    """Hand value of ROP / WOB for the BY case, ft/hr per klb."""
    f1 = math.exp(2.303 * 1.0)
    f3 = math.exp(0.2 * 10000.0**0.69 * 9.0e-6)
    f4 = math.exp(-0.3 * 0.5)
    f6 = 1.2**0.6
    f7 = math.exp(-0.5 * 0.2)
    return f1 * f3 * f4 * f6 * f7 / 8.5


@pytest.mark.parametrize("name, bad", [
    ("wob_klb", math.nan), ("rpm", math.nan), ("bit_dia_in", math.nan),
    ("rpm", math.inf), ("wob_klb", math.inf),
])
def test_f11_warren_non_finite_input_raises(name, bad):
    inputs = {"wob_klb": 30.0, "rpm": 120.0, "bit_dia_in": 8.5, name: bad}
    with pytest.raises(ValueError, match=name):
        WarrenROP(10.0, 0.6, 0.4).predict(**inputs)


@pytest.mark.parametrize("name", ["wob_klb", "rpm", "bit_dia_in"])
@pytest.mark.parametrize("bad", [True, np.True_, "30", None])
def test_f11_warren_non_real_input_raises(name, bad):
    inputs = {"wob_klb": 30.0, "rpm": 120.0, "bit_dia_in": 8.5, name: bad}
    with pytest.raises(TypeError, match=name):
        WarrenROP(10.0, 0.6, 0.4).predict(**inputs)


def test_f11_warren_nan_coefficient_raises_instead_of_zero():
    with pytest.raises(ValueError, match="K must be finite"):
        WarrenROP(math.nan, 0.6, 0.4).predict(30.0, 120.0, 8.5)


def test_f11_warren_valid_case_unchanged():
    # 10 × (30 / 8.5)^0.6 × 120^0.4, assumed K, a, b.
    rop = WarrenROP(10.0, 0.6, 0.4).predict(30.0, 120.0, 8.5).rop_ft_hr
    assert rop == pytest.approx(10.0 * (30.0 / 8.5) ** 0.6 * 120.0**0.4, rel=1e-12)
    assert WarrenROP(10.0, 0.6, 0.4).predict(np.float64(30.0), 120, 8.5).rop_ft_hr == rop


def test_f12_wob_sensitivity_below_delta_is_exact_slope():
    model = BourgoineYoungROP(**BY)
    # WOB 0.2 klb with delta 0.5: the lower point clamps to 0 klb, a step of 0.7 klb.
    s = model.sensitivity_wob(wob_klb=0.2, **CASE)
    assert s == pytest.approx(by_rop_per_klb(), rel=1e-12)


def test_f12_wob_sensitivity_at_zero_wob_is_exact_slope():
    model = BourgoineYoungROP(**BY)
    assert model.sensitivity_wob(wob_klb=0.0, **CASE) == pytest.approx(by_rop_per_klb(), rel=1e-12)


def test_f12_wob_sensitivity_above_delta_unchanged():
    model = BourgoineYoungROP(**BY)
    assert model.sensitivity_wob(wob_klb=30.0, **CASE) == pytest.approx(by_rop_per_klb(), rel=1e-12)


def test_f12_rpm_sensitivity_below_delta_uses_actual_step():
    model = BourgoineYoungROP(**BY)
    # RPM 2 with delta 5: points at 7 and 0 RPM (ROP 0), a step of 7 RPM.
    # f6 = (N / 100)^0.6, so ROP(7) = ROP(120) × (7 / 120)^0.6.
    expected = (30.0 * by_rop_per_klb() * (7.0 / 120.0) ** 0.6 - 0.0) / 7.0
    s = model.sensitivity_rpm(wob_klb=30.0, **{**CASE, "rpm": 2.0})
    assert s == pytest.approx(expected, rel=1e-12)


@pytest.mark.parametrize("delta", [0.0, -1.0, math.nan])
def test_f12_non_positive_delta_raises(delta):
    model = BourgoineYoungROP(**BY)
    with pytest.raises(ValueError, match="delta"):
        model.sensitivity_wob(wob_klb=30.0, delta=delta, **CASE)
    with pytest.raises(ValueError, match="delta"):
        model.sensitivity_rpm(wob_klb=30.0, delta=delta, **CASE)
