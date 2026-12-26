"""Shear checks, API RP 2A-WSD 21st edition Sec. 3.2.4 (#1643).

Comparator class: closed-form, evaluated by hand below.

Section D = 24 in, t = 1 in, Fy = 36 ksi:
  A  = pi/4 (24^2 - 22^2)  = 23 pi        = 72.2566 in^2
  Ip = pi/32 (24^4 - 22^4) = 3047.5 pi    = 9574.0036 in^4
Beam shear, V = 200 kips (Eq. 3.2.4-1, -2):
  fv = V / (0.5 A) = 400 / (23 pi) = 5.53582 ksi; Fv = 0.4 Fy = 14.4 ksi
  UC = 0.384432
Torsional shear, Mt = 3000 kip-in (Eq. 3.2.4-3, -4):
  fvt = Mt (D/2) / Ip = 36000 / (3047.5 pi) = 3.76018 ksi; Fvt = 14.4 ksi
  UC = 0.261124
"""

import math
from decimal import Decimal
from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.structural.jacket_topside import (
    TubularSection,
    beam_shear_uc,
    torsional_shear_uc,
)


def _section(**overrides) -> TubularSection:
    values = dict(outer_diameter=24.0, wall_thickness=1.0, yield_strength=36.0)
    values.update(overrides)
    return TubularSection(**values)


def test_beam_shear_hand_value():
    r = beam_shear_uc(_section(), 200.0)
    assert r.check_type == "beam_shear"
    assert r.applied_stress == pytest.approx(400.0 / (23.0 * math.pi), rel=1e-12)
    assert r.applied_stress == pytest.approx(5.53582, abs=1e-5)
    assert r.allowable_stress == pytest.approx(14.4, rel=1e-12)
    assert r.unity_check == pytest.approx(0.384432, abs=1e-6)
    assert r.passes and r.status == "PASS"
    assert r.details["equation"] == "3.2.4-1, 3.2.4-2"


def test_torsional_shear_hand_value():
    r = torsional_shear_uc(_section(), 3000.0)
    assert r.check_type == "torsional_shear"
    assert r.applied_stress == pytest.approx(36000.0 / (3047.5 * math.pi), rel=1e-12)
    assert r.applied_stress == pytest.approx(3.76018, abs=1e-5)
    assert r.allowable_stress == pytest.approx(14.4, rel=1e-12)
    assert r.unity_check == pytest.approx(0.261124, abs=1e-6)
    assert r.details["Ip"] == pytest.approx(3047.5 * math.pi, rel=1e-12)
    assert r.passes


def test_shear_fails_above_allowable():
    # fv = Fv exactly at V = 0.4 Fy * 0.5 A; 10 % more must fail.
    v_limit = 14.4 * 0.5 * 23.0 * math.pi
    assert beam_shear_uc(_section(), v_limit).unity_check == pytest.approx(1.0)
    over = beam_shear_uc(_section(), 1.1 * v_limit)
    assert not over.passes and over.status == "FAIL"
    assert not torsional_shear_uc(_section(), 20000.0).passes


def test_zero_load_and_numpy_scalars():
    assert beam_shear_uc(_section(), 0.0).unity_check == 0.0
    r = torsional_shear_uc(
        _section(outer_diameter=np.int32(24), wall_thickness=np.float32(1.0),
                 yield_strength=np.int64(36)),
        np.int32(3000),
    )
    assert r.unity_check == pytest.approx(0.261124, abs=1e-6)
    assert beam_shear_uc(_section(), Decimal("200")).unity_check == pytest.approx(
        0.384432, abs=1e-6)


BAD_VALUES = [float("nan"), float("inf"), None, True, np.bool_(True), 1 + 0j,
              "200", np.ma.masked, np.timedelta64(1, "s"), np.datetime64("2026-01-01")]


@pytest.mark.parametrize("func", [beam_shear_uc, torsional_shear_uc])
@pytest.mark.parametrize("bad", BAD_VALUES, ids=repr)
def test_refuses_bad_load(func, bad):
    with pytest.raises((TypeError, ValueError)):
        func(_section(), bad)


@pytest.mark.parametrize("func", [beam_shear_uc, torsional_shear_uc])
def test_refuses_negative_load(func):
    with pytest.raises(ValueError):
        func(_section(), -1.0)


@pytest.mark.parametrize("func", [beam_shear_uc, torsional_shear_uc])
@pytest.mark.parametrize("field", ["outer_diameter", "wall_thickness",
                                   "yield_strength", "elastic_modulus",
                                   "effective_length"])
@pytest.mark.parametrize("bad", BAD_VALUES + [-1.0], ids=repr)
def test_refuses_bad_section(func, field, bad):
    with pytest.raises((TypeError, ValueError)):
        func(_section(**{field: bad}), 1.0)


@pytest.mark.parametrize("func", [beam_shear_uc, torsional_shear_uc])
def test_refuses_solid_or_inverted_wall(func):
    with pytest.raises(ValueError):
        func(_section(wall_thickness=12.0), 1.0)


# Small-integer section fields of D = 216 in.  216^4 = 2,176,782,336 > 2^31 - 1
# and 216^2 = 46,656 > 2^15 - 1.  An int32 scalar wraps D^4 under NumPy 2 and
# under NumPy 1 on Windows (32-bit C long); a 0-d int16 array wraps D^2 and
# D^4 on every platform and NumPy version.
SMALL_INT_216 = [
    pytest.param(lambda v: np.array([v, v], dtype=np.int32)[0], id="int32-scalar"),
    pytest.param(lambda v: np.array(v, dtype=np.int16), id="int16-0d"),
]


@pytest.mark.parametrize("cast", SMALL_INT_216)
def test_small_int_diameter_does_not_overflow_to_a_false_pass(cast):
    # D = 216 in, t = 1 in, Fy = 36 ksi.  By hand, in floats:
    #   Ip  = pi/32 (216^4 - 214^4) = pi/32 * 79,508,720 = 7,805,750.3 in^4
    #   Mt = 1.2e6 kip-in: fvt = 1.2e6 * 108 / Ip = 16.6031 ksi, UC 1.15300
    #   A   = pi/4 (216^2 - 214^2) = 215 pi = 675.442 in^2
    #   V = 5000 kips: fv = 10000 / (215 pi) = 14.8051 ksi, UC 1.02813
    sec = _section(outer_diameter=cast(216), wall_thickness=cast(1),
                   yield_strength=cast(36))
    r = torsional_shear_uc(sec, np.int32(1_200_000))
    ip = math.pi / 32.0 * 79_508_720.0
    assert r.details["Ip"] == pytest.approx(ip, rel=1e-12)
    assert r.details["Ip"] == pytest.approx(7_805_750.3, abs=0.1)
    assert r.unity_check == pytest.approx(1.2e6 * 108.0 / ip / 14.4, rel=1e-12)
    assert r.unity_check == pytest.approx(1.15300, abs=1e-5)
    assert not r.passes and r.status == "FAIL"
    b = beam_shear_uc(sec, np.int32(5000))
    assert b.details["A"] == pytest.approx(215.0 * math.pi, rel=1e-12)
    assert b.unity_check == pytest.approx(1.02813, abs=1e-5)
    assert not b.passes


def test_decimal_section_fields():
    sec = _section(outer_diameter=Decimal("24"), wall_thickness=Decimal("1"),
                   yield_strength=Decimal("36"))
    assert beam_shear_uc(sec, 200.0).unity_check == pytest.approx(0.384432, abs=1e-6)
    assert torsional_shear_uc(sec, Decimal("3000")).unity_check == pytest.approx(
        0.261124, abs=1e-6)


def test_thin_wall_has_no_cancellation():
    # D = 1e10 in, t = 1e-7 in: in floats D - 2t rounds to D, so the
    # difference forms D^2 - d^2 and D^4 - d^4 give 0.  The factored forms
    # give, exactly to float precision:
    #   A  = pi t (D - t)                    = pi * 1e-7 * 1e10 = 1000 pi
    #   Ip = (pi/8) t (D - t) (D^2 + d^2)    = (pi/8) * 1e3 * 2e20 = 2.5e22 pi
    # V = 1000 kips: fv = 2000 / (1000 pi) = 0.63662 ksi, UC 0.0442097
    # Mt = 1e12 kip-in: fvt = 1e12 * 5e9 / (2.5e22 pi) = 0.063662 ksi, UC 0.00442097
    sec = _section(outer_diameter=1e10, wall_thickness=1e-7)
    b = beam_shear_uc(sec, 1000.0)
    assert b.details["A"] == pytest.approx(1000.0 * math.pi, rel=1e-12)
    assert b.unity_check == pytest.approx(2.0 / math.pi / 14.4, rel=1e-12)
    assert b.unity_check == pytest.approx(0.0442097, abs=1e-7)
    r = torsional_shear_uc(sec, 1e12)
    assert r.details["Ip"] == pytest.approx(2.5e22 * math.pi, rel=1e-12)
    assert r.unity_check == pytest.approx(0.0442097 / 10.0, abs=1e-8)


def test_large_diameter_torsion_does_not_form_d4():
    # D = 1e80 in, t = 1 in: D^4 = 1e320 overflows a float.  Factored:
    #   Ip = (pi/8) * 1 * 1e80 * 2e160 = 2.5e239 pi
    #   Mt = 1e200 kip-in: fvt = 1e200 * 5e79 / (2.5e239 pi) = 2e40 / pi ksi
    sec = _section(outer_diameter=1e80)
    r = torsional_shear_uc(sec, 1e200)
    assert r.details["Ip"] == pytest.approx(2.5e239 * math.pi, rel=1e-12)
    assert r.applied_stress == pytest.approx(2e40 / math.pi, rel=1e-12)
    assert not r.passes


@pytest.mark.parametrize("func", [beam_shear_uc, torsional_shear_uc])
@pytest.mark.parametrize("fields", [
    pytest.param(dict(outer_diameter=1e300, wall_thickness=1e290), id="A-Ip-overflow"),
    pytest.param(dict(outer_diameter=1e-170, wall_thickness=1e-171), id="A-Ip-underflow"),
    pytest.param(dict(yield_strength=5e-324), id="allowable-underflow"),
])
def test_float_overflow_or_underflow_is_refused(func, fields):
    # An A or Ip of inf would give a zero stress and a false PASS; 0 or a
    # zero allowable would divide by zero.  Both are refused.
    with pytest.raises(ValueError):
        func(_section(**fields), 1.0)


@pytest.mark.parametrize("func", [beam_shear_uc, torsional_shear_uc])
def test_missing_section_names_the_input(func):
    with pytest.raises(ValueError, match="section"):
        func(None, 1.0)


@pytest.mark.parametrize("func", [beam_shear_uc, torsional_shear_uc])
@pytest.mark.parametrize("tiny", [Decimal("-1e-500"), Fraction(1, 10**500)])
def test_conversion_must_not_erase_nonzero_inputs(func, tiny):
    with pytest.raises(ValueError, match="shear_force|torsional_moment"):
        func(_section(), tiny)
    with pytest.raises(ValueError, match="effective_length"):
        func(_section(effective_length=tiny), 1.0)


@pytest.mark.parametrize("D,t,Fy,Mt,expected", [
    # Eq. 3.2.4-3 and -4. Ip = pi (1 - 0.8^4) 1e-300 / 32.
    # Mt times the radius rounds to zero, masking an overload.
    (1e-75, 1e-76, 1e-30, 1e-255, 21.56571044605628),
    # The same product overflows, but UC = 12 / (3047.5 pi x 0.4).
    (24.0, 1.0, 1e308, 1e308, 0.003133485343893),
    # Ip = pi (1.8^4 - 0.2^4) 1e308 / 32 fits after scaling.
    (1.8e77, 8e76, 36.0, 1e232, 0.606535606295333),
    # D squared overflows, but Ip tends to pi t D^3 / 4.
    (1e155, 1e-200, 36.0, 1e112, 200 / (14.4 * math.pi)),
])
def test_torsion_avoids_intermediate_range_errors(D, t, Fy, Mt, expected):
    result = torsional_shear_uc(TubularSection(D, t, Fy), Mt)
    assert result.unity_check == pytest.approx(expected, rel=1e-12)
    assert result.passes is (expected <= 1.0)


@pytest.mark.parametrize("func,D,t,Fy,load", [
    # A rounds to the smallest float, so halving it gives zero.
    (beam_shear_uc, 5e-162, 4e-163, 36.0, 1.0),
    # Eq. 3.2.4-1 and -2 give UC = 43 / (23 pi x 0.4) > 1.
    # Both stresses round to the smallest float, giving a spurious tie.
    (beam_shear_uc, 24.0, 1.0, 1e-323, 2.1e-322),
    (torsional_shear_uc, 1e-80, 1e-81, 36.0, 1e-240),
    (beam_shear_uc, 1e100, 1.0, 36.0, 1e-250),  # stress underflows
    (torsional_shear_uc, 24.0, 1.0, 1e308, 1e-100),  # UC underflows
    (beam_shear_uc, 1.0, 0.1, 36.0, 1e308),  # stress overflows
    (torsional_shear_uc, 24.0, 1.0, 1e-100, 1e308),  # UC overflows
])
def test_unrepresentable_shear_results_are_refused(func, D, t, Fy, load):
    with pytest.raises(ValueError):
        func(TubularSection(D, t, Fy), load)


def test_shear_result_does_not_convert_boolean_yield_to_an_allowable():
    from digitalmodel.structural.jacket_topside.member_checks import _shear_result

    with pytest.raises((TypeError, ValueError), match="yield_strength"):
        _shear_result("beam_shear", 0.1, True, {}, zero_load=False)
