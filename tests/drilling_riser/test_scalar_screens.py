"""Hand-worked scalar examples for assetutilities #347."""

import math
import numbers
from fractions import Fraction

import pytest

from digitalmodel.drilling_riser import integrity, screening

G = 9.80665 / 0.3048  # standard gravity, ft/s^2


def _beam_frequency_hz(ei, tension, weight, length):
    """First mode of a pinned-pinned tensioned beam, lbf-ft-s units."""
    k = math.pi / length
    mass_per_ft = weight / (G * length)
    return k * math.sqrt((k**2 * ei + tension) / mass_per_ft) / (2 * math.pi)


def test_kim_matches_tensioned_beam_with_shifted_tension():
    # 30 psi net external pressure on 100 in² adds 3000 lbf of tension.
    ei, tension, weight, length = 5e7, 2e4, 1e5, 300.0
    f_vac = _beam_frequency_hz(ei, tension, weight, length)
    expected = _beam_frequency_hz(ei, tension + 3000.0, weight, length)
    got = screening.kim_natural_frequency_with_pressure(
        f_vac, 0.0, 30.0, 100.0, length, weight
    )
    assert got == pytest.approx(expected, rel=1e-12)


def test_kim_riser_length_changes_result():
    # f = 0.5 Hz, W = 1000 lbf, L = 10 g ft: P_ref = 10000 lbf and
    # delta_T = 30000 lbf, so the frequency doubles. Twice the length
    # halves delta_T / P_ref (#5895).
    kim = screening.kim_natural_frequency_with_pressure
    assert kim(0.5, 0, 30, 1000, 10 * G, 1000) == pytest.approx(1.0)
    assert kim(0.5, 0, 30, 1000, 20 * G, 1000) == pytest.approx(0.5 * math.sqrt(2.5))


def test_field_units():
    # Two feet of 5 lbf/ft, 12 lbf BOP, then signed segment weights.
    assert screening.dsouza_flex_riser_effective_weight(8, 3) == 5
    assert screening.gardner_bottom_tension(8, 3, 2, 12) == -2
    assert screening.gardner_top_tension(-2, [5, -1]) == 2
    assert screening.berner_riser_effective_tension(10, 2, 3, 1) == 5
    assert screening.miller_mud_column_pressure(10, 1000) == 520
    # Equal pressures cancel.
    assert screening.kim_natural_frequency_with_pressure(2, 5, 5, 1, 10, 20) == 2
    with pytest.raises(ValueError, match="internal_pressure_psi"):
        screening.kim_natural_frequency_with_pressure(2, 2, 0, 20, 1, G_FT)


def test_kim_zero_frequency_limit_is_exact():
    # g = 196133/6096 ft/s². With f = 1/8 Hz, L = 1000 ft and W = 196133 lbf,
    # P_ref = 4 * 196133 * 1000 / 64 * 6096 / 196133 = 381000 lbf, which
    # 3810 psi internal on 100 in² cancels exactly (review of #5902).
    def kim(p_int):
        return screening.kim_natural_frequency_with_pressure(
            0.125, p_int, 0, 100, 1000, 196133
        )

    assert kim(3810) == 0.0
    below = kim(math.nextafter(3810, 0))
    assert 0.0 < below < 1e-7
    with pytest.raises(ValueError, match="internal_pressure_psi"):
        kim(math.nextafter(3810, math.inf))
    # 3810.5 psi gives -50 lbf; 3809.5 psi leaves 50 lbf of 381000.
    with pytest.raises(ValueError, match="internal_pressure_psi"):
        kim(3810.5)
    assert kim(3809.5) == pytest.approx(0.125 * math.sqrt(50 / 381000), rel=1e-15)


def test_kim_numpy_scalars_cannot_overflow_the_balance():
    # W = 196132 lbf, 1 lbf below the cancellation fixture: P_ref =
    # 381000 * 196132 / 196133 = 380998.0574406 lbf, so 3810 psi on 100 in²
    # leaves -1.9425594 lbf and must raise for every input type. With the raw
    # np.int32 inside a Fraction, -381000 * 196133 = -74726673000 wrapped to
    # -1712228968 where a C long is 32 bits (round 3 review of #5902).
    np = pytest.importorskip("numpy")
    kim = screening.kim_natural_frequency_with_pressure
    for p_int in (np.int32(3810), 3810.0, np.int64(3810), np.float32(3810)):
        with pytest.raises(ValueError, match="internal_pressure_psi"):
            kim(0.125, p_int, 0.0, 100.0, 1000.0, 196132.0)
    # The exact zero still holds with NumPy integers and float32.
    assert kim(0.125, np.int32(3810), np.int32(0), np.int32(100),
               np.int32(1000), np.int32(196133)) == 0.0
    assert kim(0.125, np.float32(3810), 0, 100, 1000, 196133) == 0.0
    # With no pressure the frequency is unchanged. Before the fix,
    # 4 * 10**10 * 10**10 wrapped in int64 and this raised ValueError.
    big = np.int64(10**10)
    assert kim(0.125, 0, 0, 0, big, big) == 0.125
    # Integral inputs stay exact: 2**53 + 1 is not a float. P_ref =
    # (2**53 + 1) * 381 lbf and 2**53 psi on 381 in² leave 381 lbf, so
    # f_p^2 = g * 381 / (4 (2**53 + 1) 196133) = 1 / (64 (2**53 + 1)).
    # Rounding W to the float 2**53 would leave 0 lbf (round 4 review).
    assert kim(0.125, 2**53, 0, 381, 196133, 2**53 + 1) == pytest.approx(
        1.3170890159654384e-9, rel=1e-15, abs=0
    )


def test_kim_exact_rationals_keep_their_balance():
    # Fraction inputs enter the balance exactly, not as floats.
    # 3810.1 - 0.1 = 3810 psi on 100 in² cancels P_ref = 381000 lbf; with
    # 0.09999999999999 the net is -1e-12 lbf (round 4 review of #5902).
    def kim(p_int, p_ext):
        return screening.kim_natural_frequency_with_pressure(
            0.125, p_int, p_ext, 100, 1000, 196133
        )

    assert kim(Fraction("3810.1"), Fraction("0.1")) == 0.0
    with pytest.raises(ValueError, match="internal_pressure_psi"):
        kim(Fraction("3810.1"), Fraction("0.09999999999999"))
    # A negative value too small for a float (-1e-400 -> -0.0) is still
    # negative and is refused, not entered as a negative pressure.
    with pytest.raises(ValueError, match="external_pressure_psi"):
        kim(0, -Fraction(1, 10**400))


class _Ratio:
    """A numbers.Rational with numerator and denominator but no as_integer_ratio."""

    def __init__(self, value):
        self.numerator, self.denominator = value.numerator, value.denominator

    def __float__(self):
        return self.numerator / self.denominator


class _FloatOnly:
    """A numbers.Real that offers only a rounded float, like mpmath's mpf."""

    def __init__(self, value):
        self.value = value

    def __float__(self):
        return float(self.value)


numbers.Rational.register(_Ratio)
numbers.Real.register(_FloatOnly)


def test_kim_inputs_keep_their_exact_value_or_are_refused():
    # q = 2**-44. 3810 + 2q psi on 100 in² against P_ref = 381000 lbf leaves
    # -200 q = -1.137e-11 lbf; 2q external adds 200 q back to zero, q leaves
    # -100 q = -5.684e-12 lbf. The float spacing at 3810 is 2**-41, so
    # float(3810 + 2q) = 3810 drops the increment and gave +200 q and +100 q
    # (round 5 review of #5902).
    q = Fraction(1, 2**44)

    def kim(p_int, p_ext):
        return screening.kim_natural_frequency_with_pressure(
            0.125, p_int, p_ext, 100, 1000, 196133
        )

    assert kim(_Ratio(3810 + 2 * q), _Ratio(2 * q)) == 0.0
    with pytest.raises(ValueError, match="internal_pressure_psi"):
        kim(_Ratio(3810 + 2 * q), _Ratio(q))
    # A number with no exact ratio is refused by name, not rounded.
    with pytest.raises(ValueError, match="internal_pressure_psi.*exact"):
        kim(_FloatOnly(3810 + 2 * q), 2 * q)
    with pytest.raises(ValueError, match="external_pressure_psi.*exact"):
        kim(3810 + 2 * q, _FloatOnly(q))


def test_kim_refuses_mpmath_numbers():
    # The reviewer's case: at 80-bit precision both pressures are exact
    # mpf values, but mpf offers only a rounded float.
    mpmath = pytest.importorskip("mpmath")
    with mpmath.mp.workprec(80):
        q = mpmath.mpf(2) ** -44
        with pytest.raises(ValueError, match="internal_pressure_psi.*exact"):
            screening.kim_natural_frequency_with_pressure(
                0.125, 3810 + 2 * q, 2 * q, 100, 1000, 196133
            )


def test_kim_extreme_inputs_raise_or_return_cleanly():
    kim = screening.kim_natural_frequency_with_pressure
    # f^2 + g * delta_T / (4 W L) = 1e-320 + 196133/6096 * 1 / 4e8
    # = 8.0435e-8 Hz², so f_p = 2.8361086e-4 Hz.
    expected = math.sqrt(1e-320 + (196133 / 6096) / (4 * 1000 * 100000))
    assert kim(1e-160, 0, 1, 1, 1000, 100000) == pytest.approx(expected, rel=1e-12)
    # A 1e308 psi overload raises the documented ValueError, not OverflowError.
    with pytest.raises(ValueError, match="internal_pressure_psi"):
        kim(0.125, 1e308, 0, 100, 1000, 196133)
    # The exact f_p^2 can lie outside the float range while f_p does not:
    # 1e-320 Hz with 1e-320 psi on 1 in² gives f_p^2 = 8.0434e-328 Hz²,
    # and 1e308 psi on 100 in² of a 1 ft, 1 lbf riser gives 8.0435e310 Hz²
    # (round 4 review of #5902).
    assert kim(1e-320, 0, 1e-320, 1, 1000, 100000) == pytest.approx(
        2.8360928391e-164, rel=1e-10, abs=0
    )
    assert kim(0.125, 0, 1e308, 100, 1, 1) == pytest.approx(
        2.8361086261e155, rel=1e-10
    )


# Standard gravity in ft/s², exactly 9.80665 / 0.3048 = 196133 / 6096, so a
# weight of G_FT lbf is exactly g lbf in the exact balance (#5902).
G_FT = Fraction(196133, 6096)


def test_kim_pressure_uses_string_tension():
    # f = 2 Hz, L = 1 ft, W = g lbf: T_0 = 4 f² L W / g = 16 lbf (#5895).
    kim = screening.kim_natural_frequency_with_pressure
    assert kim(2, 1, 0, 16, 1, G_FT) == pytest.approx(0, abs=1e-12)
    # 48 psi external on 1 in² adds 3 T_0: frequency doubles.
    assert kim(2, 0, 48, 1, 1, G_FT) == pytest.approx(4)


def test_kim_pressure_depends_on_length():
    # Same pressure load on a short and a long riser of equal weight (#5895).
    kim = screening.kim_natural_frequency_with_pressure
    assert kim(0.1, 100, 0, 100, 5000, 1e6) != pytest.approx(
        kim(0.1, 100, 0, 100, 50, 1e6)
    )


def test_kim_pressure_matches_taut_string():
    # Independent route: f = 1/(2L) sqrt(T g L / W) before and after delta_T.
    f_vac, length, weight = 0.1, 5000.0, 1e6
    tension = (2 * length * f_vac) ** 2 * weight / (G_FT * length)
    delta_t = (0 - 100) * 100.0
    f_p = math.sqrt((tension + delta_t) * G_FT * length / weight) / (2 * length)
    got = screening.kim_natural_frequency_with_pressure(
        f_vac, 100, 0, 100, length, weight
    )
    assert got == pytest.approx(f_p, rel=1e-12)


def test_response_scaling():
    assert screening.grant_faired_drag_coefficient(1.2) == pytest.approx(0.84)
    assert screening.jacobsen_suppression_damage_ratio(0.8, 0.75) == 0.2
    assert screening.vandiver_lock_in_velocity(1, 2) == 10
    assert screening.imas_scr_response_amplification(2, 4, -2) == 1


def test_integrity():
    assert integrity.riser_effective_tension(10000, 200, 10) == 8000
    assert integrity.minimum_top_tension(200, 10, 1000, 1.25) == 3750
    # Zero Poisson ratio and t/D = 1/10 give 2E/1000.
    assert integrity.riser_collapse_pressure(200e9, 0.01, 0.1, 0) == pytest.approx(4e8)
    assert integrity.tensile_utilization(1e6, 0.01, 400e6) == 0.25
    assert integrity.bending_moment_from_offset(100, 0.5) == 50
    assert integrity.combined_loading_utilization(1, 4, 1, 2) == 0.75
    states = [dict(n_cycles=1, N_f=4), dict(n_cycles=5, N_f=10)]
    assert integrity.annual_fatigue_damage(states) == 0.75


def test_kim_pressure_second_mode_uses_n_squared():
    # n = 2, f = 2 Hz, L = 1 ft, W = g lbf (mu = 1 slug/ft):
    # T_0 = 4 f² L W / (g n²) = 4 * 4 * 1 * 1 / 4 = 4 lbf.
    kim = screening.kim_natural_frequency_with_pressure
    # 4 psi internal on 1 in² removes all 4 lbf: frequency 0.
    assert kim(2, 4, 0, 1, 1, G_FT, mode_number=2) == 0.0
    # 5 psi leaves -1 lbf: outside the string model.
    with pytest.raises(ValueError, match="internal_pressure_psi"):
        kim(2, 5, 0, 1, 1, G_FT, mode_number=2)
    # 12 psi external adds 3 T_0: frequency doubles to 4 Hz.
    assert kim(2, 0, 12, 1, 1, G_FT, mode_number=2) == pytest.approx(4)
    # Default stays the fundamental: T_0 = 16 lbf, 4 lbf off gives sqrt(3) Hz.
    assert kim(2, 4, 0, 1, 1, G_FT) == pytest.approx(math.sqrt(3))


@pytest.mark.parametrize("bad", [0, -1, 1.5, 2.0, True, None, "2"])
def test_kim_pressure_rejects_bad_mode_number(bad):
    with pytest.raises(ValueError, match="mode_number"):
        screening.kim_natural_frequency_with_pressure(
            2, 0, 0, 1, 1, G_FT, mode_number=bad
        )


def test_kim_pressure_exact_cancellation_is_zero():
    # W / g = 392266 * 30480 / 980665 = 12192 slug, so
    # T_0 = 4 * (1/16)² * 1000 * 12192 = 190500 lbf; 1905 psi * 100 in² cancels it.
    kim = screening.kim_natural_frequency_with_pressure
    assert kim(0.0625, 1905, 0, 100, 1000, 392266) == 0.0
    # 1904 psi leaves 100 lbf: f = 0.0625 * sqrt(100 / 190500).
    assert kim(0.0625, 1904, 0, 100, 1000, 392266) == pytest.approx(
        0.0625 * math.sqrt(100 / 190500), rel=1e-9
    )
    # 1906 psi is 100 lbf of genuine excess compression: still rejected.
    with pytest.raises(ValueError, match="internal_pressure_psi"):
        kim(0.0625, 1906, 0, 100, 1000, 392266)
