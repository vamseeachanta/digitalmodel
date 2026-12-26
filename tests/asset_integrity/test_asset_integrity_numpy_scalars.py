"""NumPy scalar inputs to asset-integrity helpers (issue #6033).

Each NumPy result is compared with the same call made with Python scalars.
"""

import math
import subprocess
import sys
from decimal import Decimal, Inexact, localcontext
from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.asset_integrity.cylinder_pressure_limits import (
    CylinderPressureInputs,
    hoop_pressure_limits,
)
from digitalmodel.asset_integrity.metal_loss_flaw_geometry import (
    FlawFootprint,
    project_flaw_extents,
)
from digitalmodel.asset_integrity.pressure_vessel_metal_loss import (
    ShellInputs,
    evaluate_shell_loss,
)
from digitalmodel.asset_integrity.thickness_profile_statistics import (
    ThicknessReadings,
    sample_thickness_statistics,
)

INT_TYPES = (np.int64, np.int32, np.uint16)


def _cylinder(cast):
    return CylinderPressureInputs(
        inner_radius_m=cast(1), wall_thickness_m=0.025, pressure_pa=cast(2_000_000),
        allowable_stress_pa=cast(138_000_000), joint_efficiency_ratio=cast(1),
        supplemental_thickness_m=0.0, longitudinal_pressure_coefficient_ratio=0.4,
    )


@pytest.mark.parametrize("cast", (np.int64, np.int32))
def test_cylinder_hoop_limit_accepts_numpy_integers(cast):
    result = hoop_pressure_limits(_cylinder(cast))
    assert result.rational_pressure_limit_pa == pytest.approx(138e6 * 0.025 / 1.015, rel=1e-12)
    assert result == hoop_pressure_limits(_cylinder(int))


@pytest.mark.parametrize("cast", INT_TYPES)
def test_shell_loss_accepts_numpy_integers(cast):
    result = evaluate_shell_loss(ShellInputs(cast(2), cast(500), cast(12)), cast(2))
    assert result.hoop_stress_mpa == pytest.approx(100.0, rel=1e-12)
    assert result.longitudinal_stress_mpa == pytest.approx(50.0, rel=1e-12)
    assert result.remaining_thickness_mm == pytest.approx(10.0, rel=1e-12)


@pytest.mark.parametrize("cast", INT_TYPES)
def test_flaw_extents_accept_numpy_integers(cast):
    extents = project_flaw_extents(FlawFootprint(cast(1), 0.04, cast(0)))
    reference = project_flaw_extents(FlawFootprint(1, 0.04, 0.0))
    assert extents.longitudinal_m == pytest.approx(reference.longitudinal_m, rel=1e-12)
    assert extents.circumferential_m == pytest.approx(reference.circumferential_m, rel=1e-12)


def test_thickness_readings_accept_numpy_scalars():
    readings = np.array([10, 12, 11], dtype=np.int32)
    result = sample_thickness_statistics(ThicknessReadings(tuple(readings)))
    reference = sample_thickness_statistics(ThicknessReadings((10.0, 12.0, 11.0)))
    assert result.mean_m == pytest.approx(reference.mean_m, rel=1e-12)
    assert result.minimum_m == pytest.approx(reference.minimum_m, rel=1e-12)
    assert result.coefficient_of_variation_ratio == pytest.approx(
        reference.coefficient_of_variation_ratio, rel=1e-12)


@pytest.mark.parametrize("bad", (np.float64("nan"), np.float32("inf"), np.bool_(True), True, "1"))
def test_invalid_scalars_still_rejected(bad):
    with pytest.raises(ValueError):
        FlawFootprint(bad, 0.04, 0.0)
    with pytest.raises(ValueError):
        evaluate_shell_loss(ShellInputs(bad, 500, 12), 2)
    with pytest.raises(ValueError):
        CylinderPressureInputs(bad, 0.025, 2e6, 138e6, 1.0, 0.0, 0.4)
    with pytest.raises(ValueError):
        ThicknessReadings((bad, 0.01))


def test_numpy_float32_inputs_match_python_floats():
    result = project_flaw_extents(FlawFootprint(np.float32(0.5), np.float32(0.25), 0.0))
    assert math.isclose(result.longitudinal_m, 0.5) and math.isclose(result.circumferential_m, 0.25)


def test_unsigned_loss_beyond_wall_is_rejected_not_wrapped():
    # uint16(12) - uint16(13) wraps to 65535 unless inputs are converted to float.
    with pytest.raises(ValueError, match="consumes the whole wall"):
        evaluate_shell_loss(ShellInputs(np.uint16(2), np.uint16(500), np.uint16(12)), np.uint16(13))


def test_int32_products_do_not_overflow():
    big = np.int32(2_000_000_000)
    result = evaluate_shell_loss(ShellInputs(big, big, np.int32(10)), np.int32(0))
    assert result.hoop_stress_mpa == pytest.approx(4e17, rel=1e-12)
    assert type(result.hoop_stress_mpa) is float


# After-merge read of #6219, point 1. At 2**53 the float spacing is 2, so
# float(2**53 + 3) rounds to 2**53 + 4 while 2**53 + 2 is exact. The exact
# wall left is (2**53 + 3) - (2**53 + 2) = 1 mm: hoop 2 * 500 / 1 = 1000 MPa,
# axial 500 MPa. Rounding both walls first gives 2 mm, 500 and 250 MPa.
@pytest.mark.parametrize("cast", (int, np.int64, np.uint64))
def test_shell_loss_subtracts_integer_walls_exactly(cast):
    n = 2**53
    result = evaluate_shell_loss(ShellInputs(2, 500, cast(n + 3)), cast(n + 2))
    assert result.remaining_thickness_mm == 1.0
    assert result.hoop_stress_mpa == 1000.0
    assert result.longitudinal_stress_mpa == 500.0


def test_shell_loss_subtracts_decimal_walls_exactly():
    # 12.0000000000000003 - 12 = 3e-16 mm; float(12.0000000000000003) is 12.0.
    result = evaluate_shell_loss(
        ShellInputs(2, 500, Decimal("12.0000000000000003")), Decimal(12))
    assert result.remaining_thickness_mm == 3e-16
    assert result.hoop_stress_mpa == pytest.approx(1000 / 3e-16, rel=1e-15)


def test_shell_loss_refuses_consumed_wall_with_numpy_fraction():
    # 1/2 - (2**62 + 4)/3 = -(2**63 + 5)/6. An int64 cross product wraps.
    loss = Fraction(np.int64(2**62 + 4), np.int64(3))
    with pytest.raises(ValueError, match="consumes the whole wall"):
        evaluate_shell_loss(ShellInputs(2, 500, Fraction(1, 2)), loss)


@pytest.mark.parametrize(("pressure", "radius", "wall", "hoop"), (
    (1e-200, 1e-200, 1e-210, 1e-190),
    (Decimal("1e-400"), 1e200, 1, 1e-200),
    (1e200, 1e200, 1e190, 1e210),
    (Decimal("3e-324"), 100, Decimal("4e-324"), 75),
))
def test_shell_loss_keeps_representable_stress(pressure, radius, wall, hoop):
    # MIT Pressure Vessels (2001), eqs. (2)-(3). Balance p against t/r
    # before rounding. In the last case p/t = 3/4 even though both round alike.
    result = evaluate_shell_loss(ShellInputs(pressure, radius, wall), 0)
    assert result.hoop_stress_mpa == pytest.approx(hoop, rel=1e-14, abs=0)
    assert result.longitudinal_stress_mpa == pytest.approx(hoop / 2, rel=1e-14, abs=0)


def test_shell_loss_accepts_wall_that_rounds_away_but_exactly_remains():
    # Exact wall 2**53 + 1 - 2**53 = 1 mm; both round to 2**53, so the float
    # difference is 0 and was rejected as a consumed wall.
    n = 2**53
    result = evaluate_shell_loss(ShellInputs(2, 500, n + 1), n)
    assert result.remaining_thickness_mm == 1.0


def test_shell_loss_remaining_wall_below_float_range_is_rejected():
    # 5e-324 - 4e-324 = 1e-324 mm exactly, below half the least subnormal
    # (2.47e-324), so the wall rounds to 0 and the stress cannot be formed.
    with pytest.raises(ValueError, match="below the float range"):
        evaluate_shell_loss(ShellInputs(2, 500, Decimal("5e-324")), Decimal("4e-324"))


# Where long double is binary64 (Windows, macOS Arm), -1e-4000 is -0.0, which is accepted.
_LONGDOUBLE_TINY_NEGATIVE = pytest.param(
    np.longdouble("-1e-4000"), id="longdouble-1e-4000",
    marks=pytest.mark.skipif(np.finfo(np.longdouble).minexp >= -1022,
                             reason="long double is binary64 here"))


@pytest.mark.parametrize("bad", (Decimal("NaN"), Decimal("-Infinity"), np.longdouble("nan"),
                                 Decimal("-1e-400"), _LONGDOUBLE_TINY_NEGATIVE))
def test_shell_loss_rejects_nonfinite_or_negative_exact_inputs(bad):
    # Decimal("-1e-400") and longdouble -1e-4000 round to -0.0 in binary64 but are negative.
    with pytest.raises(ValueError):
        evaluate_shell_loss(ShellInputs(bad, 500, 12), 2)
    with pytest.raises(ValueError):
        evaluate_shell_loss(ShellInputs(2, 500, 12), bad)


# After-merge read of #6219, point 2. 1.0000000000000001 exceeds 1 by 1e-16,
# less than half the gap above 1.0 (2**-52 / 2 = 1.11e-16), so float() gives 1.0.
@pytest.mark.parametrize("efficiency", (Decimal("1.0000000000000001"),
                                        Fraction(10**16 + 1, 10**16)))
def test_cylinder_efficiency_above_one_rejected_before_rounding(efficiency):
    assert efficiency > 1 and float(efficiency) == 1.0
    with pytest.raises(ValueError, match="must not exceed 1"):
        CylinderPressureInputs(1, 0.025, 2e6, 138e6, efficiency, 0, 0.4)


@pytest.mark.skipif(np.finfo(np.longdouble).nmant <= 52, reason="long double is binary64 here")
def test_cylinder_longdouble_efficiency_above_one_rejected():
    efficiency = np.longdouble(1) + np.longdouble(2) ** -60
    assert efficiency > 1 and float(efficiency) == 1.0
    with pytest.raises(ValueError, match="must not exceed 1"):
        CylinderPressureInputs(1, 0.025, 2e6, 138e6, efficiency, 0, 0.4)


@pytest.mark.parametrize("cast", (int, np.int64, np.uint64, np.int32, Decimal, Fraction))
def test_cylinder_efficiency_of_exactly_one_still_accepted(cast):
    inputs = CylinderPressureInputs(1, 0.025, 2e6, 138e6, cast(1), 0, 0.4)
    assert inputs.joint_efficiency_ratio == 1.0 and type(inputs.joint_efficiency_ratio) is float
    # 138e6 * 0.025 / (1 + 0.6 * 0.025) = 3.45e6 / 1.015 = 3,399,014.778325 Pa.
    assert hoop_pressure_limits(inputs).rational_pressure_limit_pa == pytest.approx(
        3_399_014.778325, rel=1e-12)


@pytest.mark.parametrize("bad", (Decimal("-1e-400"), _LONGDOUBLE_TINY_NEGATIVE,
                                 Decimal("NaN"), np.longdouble("nan")))
def test_cylinder_rejects_negative_inputs_that_round_to_minus_zero(bad):
    with pytest.raises(ValueError):
        CylinderPressureInputs(1, 0.025, bad, 138e6, 1.0, 0, 0.4)
    with pytest.raises(ValueError):
        CylinderPressureInputs(1, 0.025, 2e6, 138e6, 1.0, bad, 0.4)


# Second reader r2, CHANGES 2. Fraction(Decimal) builds 10**|exponent|, so a
# Decimal with a huge exponent hung here. Since r3 such a Decimal (more than
# 20000 decimal places) is refused at once. Run in a child process so that a
# regression fails on the timeout instead of hanging the run.
_HUGE_EXPONENT_CHILD = """
from decimal import Decimal
from digitalmodel.asset_integrity.cylinder_pressure_limits import CylinderPressureInputs
from digitalmodel.asset_integrity.pressure_vessel_metal_loss import ShellInputs, evaluate_shell_loss
for call, args in ((evaluate_shell_loss, (ShellInputs(2, 500, 12), Decimal("1e-999999999999999999"))),
                   (CylinderPressureInputs, (1, 0.025, Decimal("1e999999999999999999"), 138e6, 1, 0, 0.4)),
                   (CylinderPressureInputs, (1, 0.025, 2e6, 138e6, Decimal("1e-999999999999999999"), 0, 0.4)),
                   (CylinderPressureInputs, (1, 0.025, 2e6, 138e6, 1, Decimal("1e-999999999999999999"), 0.4))):
    try:
        call(*args)
    except ValueError as exc:
        print("ValueError", exc)
"""


def test_huge_exponent_decimals_are_refused_quickly():
    done = subprocess.run([sys.executable, "-c", _HUGE_EXPONENT_CHILD], capture_output=True,
                          text=True, timeout=60, check=True)
    assert done.stdout.splitlines() == [
        "ValueError metal_loss_mm must have at most 20000 decimal places, "
        "got a Decimal with 999999999999999999",
        "ValueError pressure_pa must be finite and nonnegative",
        "ValueError joint_efficiency_ratio must be finite and positive",
        "ValueError supplemental_thickness_m must have at most 20000 decimal places, "
        "got a Decimal with 999999999999999999",
    ]


def test_shell_loss_tiny_decimal_keeps_the_exact_rounding_at_a_tie():
    # 1 + 3 * 2**-53 is a binary64 tie between 1 + 2**-52 and 1 + 2**-51 (even).
    # Less a positive 1e-20000 mm (the last decimal place exact() accepts) it
    # lies just below the tie and rounds down to 1 + 2**-52; dropping the tiny
    # loss, as float(1e-20000) = 0 does on main, rounds up to 1 + 2**-51.
    nominal = 1 + Fraction(3, 2**53)
    result = evaluate_shell_loss(ShellInputs(2, 500, nominal), Decimal("1e-20000"))
    assert result.remaining_thickness_mm == 1 + 2**-52
    assert evaluate_shell_loss(ShellInputs(2, 500, nominal), 0).remaining_thickness_mm == 1 + 2**-51


# Second reader r3, CHANGES 1. The r3 stand-in for a Decimal past 10**-20000
# rounded these remaining walls wrongly; they are now refused. TIE = 1 + 3 * 2**-53.
_TIE = 1 + Fraction(3, 2**53)


def _dec_tie(*addends):
    """Exact Decimal of TIE plus the addends (TIE has 53 decimal places; Inexact is trapped)."""
    with localcontext() as ctx:
        ctx.prec = 30_000
        ctx.traps[Inexact] = True
        return sum((Decimal(a) for a in addends), Decimal(_TIE.numerator) / Decimal(_TIE.denominator))


@pytest.mark.parametrize(("nominal", "loss"), (
    # A: exact remainder TIE + 2e-20001 rounds up to 1 + 2**-51; r3 gave 1 + 2**-52.
    (_dec_tie("5e-20001"), Fraction(3, 10**20001)),
    # B: exact remainder TIE - 2e-20001 rounds down to 1 + 2**-52; r3 and main gave 1 + 2**-51.
    (_TIE + Fraction(3, 10**20001), Decimal("5e-20001")),
    # C: exact remainder (2 + 3 * 2**-53 + 5e-20001) - (1 + 7e-20001) = TIE - 2e-20001.
    (_dec_tie(1, "5e-20001"), Decimal("1." + "0" * 20_000 + "7")),
), ids=["A", "B", "C"])
def test_shell_loss_refuses_decimals_past_20000_places(nominal, loss):
    with pytest.raises(ValueError, match="at most 20000 decimal places"):
        evaluate_shell_loss(ShellInputs(2, 500, nominal), loss)


def test_shell_loss_accepts_decimal_whose_extra_places_are_zeros():
    # 12.000...0 with 20001 zeros is exactly 12; less 2 mm leaves 10 mm, hoop 2 * 500 / 10 = 100.
    result = evaluate_shell_loss(ShellInputs(2, 500, Decimal("12." + "0" * 20001)), 2)
    assert (result.remaining_thickness_mm, result.hoop_stress_mpa) == (10.0, 100.0)


@pytest.mark.parametrize(("offset", "expected"), ((2, 1 + 2**-51), (-2, 1 + 2**-52)),
                         ids=["A-above-tie", "B-below-tie"])
def test_shell_loss_fractions_past_20000_places_round_once(offset, expected):
    # The same remainders as A and B given as Fractions, which exact() keeps exactly:
    # TIE + 2e-20001 rounds up to 1 + 2**-51, TIE - 2e-20001 rounds down to 1 + 2**-52.
    nominal = _TIE + Fraction(5, 10**20001)
    loss = Fraction(5 - offset, 10**20001)
    result = evaluate_shell_loss(ShellInputs(2, 500, nominal), loss)
    assert result.remaining_thickness_mm == expected


# Second reader r4, CHANGES 2: a Decimal with 10**6 trailing zeros took about
# 27 s per exact() call (55 s for the cylinder efficiency). Only the stripped
# coefficient (at most 40001 digits) may reach Fraction(); counted, not timed.
@pytest.fixture
def digit_counter(monkeypatch):
    import digitalmodel.common.validate as validate

    seen = []

    def counting_fraction(*args):
        for arg in args:
            if isinstance(arg, Decimal):
                seen.append(len(arg.as_tuple().digits))
                assert seen[-1] <= 40_001, f"Fraction got a {seen[-1]}-digit Decimal"
        return Fraction(*args)

    monkeypatch.setattr(validate, "Fraction", counting_fraction)
    return seen


def test_shell_loss_converts_trailing_zero_decimals_cheaply(digit_counter):
    # 12 mm less 2 mm = 10 mm; hoop 2 MPa x 500 mm / 10 mm = 100 MPa.
    result = evaluate_shell_loss(ShellInputs(2, 500, Decimal("12." + "0" * 10**6)), 2)
    assert result.remaining_thickness_mm == 10.0
    assert result.hoop_stress_mpa == pytest.approx(100.0, rel=1e-12)
    assert digit_counter


def test_cylinder_efficiency_with_trailing_zeros_converts_cheaply(digit_counter):
    inputs = CylinderPressureInputs(
        inner_radius_m=1, wall_thickness_m=0.025, pressure_pa=2_000_000,
        allowable_stress_pa=138_000_000, joint_efficiency_ratio=Decimal("1." + "0" * 10**6),
        supplemental_thickness_m=0.0, longitudinal_pressure_coefficient_ratio=0.4,
    )
    assert inputs.joint_efficiency_ratio == 1.0
    # 138e6 x 0.025 / (1 + 0.6 x 0.025) = 3.45e6 / 1.015 = 690e6/203 Pa.
    assert hoop_pressure_limits(inputs).rational_pressure_limit_pa == pytest.approx(
        690e6 / 203, rel=1e-12)
    assert digit_counter
