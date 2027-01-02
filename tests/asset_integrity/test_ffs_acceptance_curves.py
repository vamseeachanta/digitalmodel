# ABOUTME: Tests for FFS acceptance curves — envelope monotonicity, the
# ABOUTME: safe=MAOP boundary, and general metal-loss curves.
"""Tests for digitalmodel.asset_integrity.ffs_acceptance_curves."""

import math
from decimal import Decimal
from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.asset_integrity.ffs_acceptance_curves import (
    _pipe_safe_pressure,
    general_metal_loss_curves,
    pipe_acceptance_curve,
    pipe_pressure_wall_screen,
    plate_acceptance_curve,
)
from digitalmodel.asset_integrity.ffs_lookup import barlow_maop_psi


# --- pipe acceptance envelope ---------------------------------------------
@pytest.mark.parametrize("method", ["b31g", "modified_b31g", "rstreng", "dnv_f101"])
def test_pipe_envelope_decreases_with_depth(method):
    c = pipe_acceptance_curve(20.0, 0.5, "X52", method=method)
    lens = c["max_acceptable_length_in"]
    # Deeper defects -> shorter acceptable length (monotonic non-increasing).
    assert all(lens[i] >= lens[i + 1] - 1e-6 for i in range(len(lens) - 1))
    assert c["maop_psi"] > 0


def test_pipe_envelope_boundary_meets_maop():
    # At the curve's (depth, max-length) the safe pressure should equal MAOP
    # (for interior points that are neither 0 nor clamped to the max).
    D, t, grade, method = 20.0, 0.5, "X52", "modified_b31g"
    maop = barlow_maop_psi(D, t, 52000.0)
    c = pipe_acceptance_curve(D, t, grade, method=method, max_length_in=40.0)
    checked = 0
    for d, L in zip(c["depth_in"], c["max_acceptable_length_in"]):
        if 0.01 < L < 39.9:
            p = _pipe_safe_pressure(method, D, t, d, L, grade)
            assert p == pytest.approx(maop, rel=2e-2)
            checked += 1
    assert checked >= 1


def test_pipe_envelope_custom_maop_is_stricter():
    base = pipe_acceptance_curve(20.0, 0.5, "X52", method="modified_b31g")
    strict = pipe_acceptance_curve(20.0, 0.5, "X52", method="modified_b31g",
                                   maop_psi=base["maop_psi"] * 1.5)
    # A higher MAOP demand -> shorter (or equal) acceptable lengths everywhere.
    assert all(s <= b + 1e-6 for s, b in zip(
        strict["max_acceptable_length_in"], base["max_acceptable_length_in"]))


# --- plate acceptance envelope --------------------------------------------
def test_plate_envelope_decreases_with_stress():
    c = plate_acceptance_curve("AH36", 2400.0, 800.0, 16.0)
    loss = c["max_acceptable_loss_mm"]
    assert all(loss[i] >= loss[i + 1] - 1e-6 for i in range(len(loss) - 1))
    assert all(0.0 <= x <= 16.0 for x in loss)


def test_plate_envelope_higher_grade_allows_more_loss():
    a = plate_acceptance_curve("Grade A", 2400.0, 800.0, 16.0,
                               sigma_x_values=[150.0])["max_acceptable_loss_mm"][0]
    e = plate_acceptance_curve("EH40", 2400.0, 800.0, 16.0,
                               sigma_x_values=[150.0])["max_acceptable_loss_mm"][0]
    assert e >= a


# --- general metal loss curves --------------------------------------------
def test_general_curves_mawp_decreases_with_fca():
    c = general_metal_loss_curves(20.0, 0.5, "X52", t_min_in=0.20)
    mawp = c["mawp_psi"]
    assert all(mawp[i] >= mawp[i + 1] for i in range(len(mawp) - 1))
    # MAWP at FCA=0 is the Barlow pressure 2*S*t/D.
    assert mawp[0] == pytest.approx(2 * 52000 * 0.72 * 0.5 / 20.0, rel=1e-6)


def test_general_curves_life_decreases_with_rate():
    c = general_metal_loss_curves(20.0, 0.5, "X52", t_min_in=0.20)
    life = c["remaining_life_yr"]
    assert all(life[i] >= life[i + 1] for i in range(len(life) - 1))
    assert all(x >= 0 for x in life)


# --- #3279 A51: invalid rates, FCA and current wall fail closed ------------
@pytest.mark.parametrize("rate", [math.nan, math.inf, -0.01, None])
def test_general_curves_reject_invalid_corrosion_rate(rate):
    # Before: NaN / negative rate gave remaining_life_yr = [inf].
    with pytest.raises((ValueError, TypeError)):
        general_metal_loss_curves(12.0, 0.5, "X52", 0.2, corrosion_rates_in_yr=[rate])


@pytest.mark.parametrize("fca", [math.nan, -0.05])
def test_general_curves_reject_invalid_fca(fca):
    # Before: FCA = -0.05 raised MAWP above the nominal-wall Barlow value.
    with pytest.raises(ValueError):
        general_metal_loss_curves(12.0, 0.5, "X52", 0.2, fca_values_in=[fca])


@pytest.mark.parametrize("wall", [math.nan, 0.0, -0.4])
def test_general_curves_reject_invalid_current_wall(wall):
    with pytest.raises(ValueError):
        general_metal_loss_curves(12.0, 0.5, "X52", 0.2, current_t_in=wall)


@pytest.mark.parametrize("kw", ["fca_values_in", "corrosion_rates_in_yr"])
def test_general_curves_reject_empty_explicit_list(kw):
    # Before: an explicit [] silently became the default sweep.
    with pytest.raises(ValueError):
        general_metal_loss_curves(12.0, 0.5, "X52", 0.2, **{kw: []})


def test_general_curves_reject_unknown_grade():
    with pytest.raises(ValueError, match="grade"):
        general_metal_loss_curves(12.0, 0.5, "X999", 0.2)


def test_general_curves_zero_rate_is_measured_zero():
    c = general_metal_loss_curves(12.0, 0.5, "X52", 0.2,
                                  corrosion_rates_in_yr=[0.0], current_t_in=0.4)
    assert c["remaining_life_yr"] == [math.inf]
    assert c["current_wall_basis"] == "supplied"
    assert c["assumptions"] == []
    # Positive margin: 0.40 - 0.20 = 0.20 in.
    assert c["wall_margin_in"] == 0.2
    assert c["wall_margin_exhausted"] is False


# --- Wall already at or below minimum: no remaining life at any rate -------
@pytest.mark.parametrize("wall, margin", [(0.19, -0.01), (0.2, 0.0)])
def test_general_curves_exhausted_margin_gives_zero_life(wall, margin):
    # Before: 0.19 in wall, 0.20 in minimum, rates [0, 0.01] gave [inf, 0.0].
    c = general_metal_loss_curves(12.0, 0.5, "X52", 0.2, current_t_in=wall,
                                  corrosion_rates_in_yr=[0.0, 0.01])
    assert c["remaining_life_yr"] == [0.0, 0.0]
    assert c["wall_margin_in"] == margin
    assert c["wall_margin_exhausted"] is True


# --- Nonzero inputs that underflow to a float zero are not a measured zero --
@pytest.mark.parametrize("value", [Decimal("-1e-400"), Decimal("1e-400"),
                                   Fraction(-1, 10**400)])
def test_general_curves_reject_rate_that_underflows_to_zero(value):
    # Before: Decimal("-1e-400") became rate -0.0 and remaining life inf.
    with pytest.raises(ValueError):
        general_metal_loss_curves(12.0, 0.5, "X52", 0.2,
                                  corrosion_rates_in_yr=[value])


@pytest.mark.parametrize("value", [Decimal("-1e-400"), Decimal("1e-400"),
                                   Fraction(-1, 10**400)])
def test_general_curves_reject_fca_that_underflows_to_zero(value):
    # Before: Decimal("-1e-400") became FCA -0.0 and was accepted.
    with pytest.raises(ValueError):
        general_metal_loss_curves(12.0, 0.5, "X52", 0.2, fca_values_in=[value])


@pytest.mark.parametrize("zero", [0, 0.0, -0.0, Decimal("0"), Decimal("-0")])
def test_general_curves_exact_zero_inputs_are_accepted_as_plain_zero(zero):
    c = general_metal_loss_curves(12.0, 0.5, "X52", 0.2, current_t_in=0.4,
                                  corrosion_rates_in_yr=[zero], fca_values_in=[zero])
    assert c["corrosion_rate_in_yr"] == [0.0]
    assert math.copysign(1.0, c["corrosion_rate_in_yr"][0]) == 1.0
    assert c["fca_in"] == [0.0]
    assert math.copysign(1.0, c["fca_in"][0]) == 1.0
    assert c["remaining_life_yr"] == [math.inf]


def test_general_curves_flag_nominal_wall_assumption():
    # Hand check: (0.5 - 0.2) in / 0.01 in/yr = 30.0 yr on the nominal wall.
    c = general_metal_loss_curves(12.0, 0.5, "X52", 0.2,
                                  corrosion_rates_in_yr=[0.01])
    assert c["remaining_life_yr"] == [30.0]
    assert c["current_t_in"] == 0.5
    assert c["current_wall_basis"] == "nominal_assumed"
    assert c["assumptions"] == ["CURRENT_WALL_NOT_SUPPLIED_NOMINAL_USED"]
    # Supplied measured wall: (0.35 - 0.2) / 0.01 = 15.0 yr.
    m = general_metal_loss_curves(12.0, 0.5, "X52", 0.2,
                                  corrosion_rates_in_yr=[0.01], current_t_in=0.35)
    assert m["remaining_life_yr"] == [15.0]


# --- A positive rate whose life overflows the float range is not a zero ----
@pytest.mark.parametrize("rate", [1e-309, 5e-324])
def test_general_curves_reject_rate_whose_life_overflows(rate):
    # Before: margin 0.30 in / 1e-309 in/yr = 3e308 yr overflowed to inf,
    # the result reserved for a measured zero rate.
    with pytest.raises(ValueError, match="overflow"):
        general_metal_loss_curves(12.0, 0.5, "X52", 0.2, current_t_in=0.5,
                                  corrosion_rates_in_yr=[rate])


def test_general_curves_tiny_rate_keeps_finite_life_and_zero_keeps_inf():
    # 0.30 in / 1e-308 in/yr = 3e307 yr, below the float maximum (~1.798e308).
    c = general_metal_loss_curves(12.0, 0.5, "X52", 0.2, current_t_in=0.5,
                                  corrosion_rates_in_yr=[1e-308, 0.0])
    finite, zero = c["remaining_life_yr"]
    assert math.isfinite(finite)
    assert finite == pytest.approx(3e307, rel=1e-12)
    assert zero == math.inf


# --- NumPy scalar inputs must not reach round() (R3 point 1) ---------------
@pytest.mark.parametrize("kwargs", [
    # NumPy minimum wall, measured wall 0.5 in.
    dict(t=0.5, t_min_in="np", current_t_in=0.5),
    # NumPy nominal wall, plain minimum, no measured wall.
    dict(t="np", t_min_in=0.2, current_t_in=None),
])
def test_general_curves_numpy_scalar_walls_keep_finite_life(kwargs):
    np = pytest.importorskip("numpy")
    t = np.float64(0.5) if kwargs["t"] == "np" else kwargs["t"]
    t_min = np.float64(0.2) if kwargs["t_min_in"] == "np" else kwargs["t_min_in"]
    # Margin 0.30 in / 1e-308 in/yr = 3e307 yr. NumPy's round() to 1 place
    # scales by 10 first, 3e308 > 1.798e308, so it used to return inf.
    c = general_metal_loss_curves(12.0, t, "X52", t_min,
                                  current_t_in=kwargs["current_t_in"],
                                  corrosion_rates_in_yr=[1e-308, 0.0])
    finite, zero = c["remaining_life_yr"]
    assert type(finite) is float
    assert math.isfinite(finite)
    assert finite == pytest.approx(3e307, rel=1e-12)
    assert zero == math.inf
    with pytest.raises(ValueError, match="overflow"):
        general_metal_loss_curves(12.0, t, "X52", t_min,
                                  current_t_in=kwargs["current_t_in"],
                                  corrosion_rates_in_yr=[1e-309])


def test_b31g_limit_stays_on_passing_side_of_long_flaw_step():
    curve = pipe_acceptance_curve(24, .5, "X52", "b31g", maop_psi=1200, depth_fracs=[.4])
    length, = curve["max_acceptable_length_in"]
    # L²/(Dt) > 20 switches to 2*1.1*52000*.5*.6/(24*1.39) = 1028.78 psi.
    assert length == pytest.approx(math.sqrt(240), abs=1e-12)
    assert length**2 / 12 <= 20
    assert _pipe_safe_pressure("b31g", 24, .5, .2, length, "X52") == pytest.approx(1344.340901)


@pytest.mark.parametrize("kwargs", [
    dict(method=None), dict(grade="X50"), dict(depth_fracs=True),
    dict(maop_psi="1"), dict(maop_psi=np.bool_(True)),
])
def test_pipe_curve_rejects_invalid_inputs(kwargs):
    with pytest.raises(ValueError):
        pipe_acceptance_curve(24, .5, **({"grade": "X52"} | kwargs))


def test_pipe_depth_sweep_survives_validation():
    curve = pipe_acceptance_curve(24, .5, "X52", depth_fracs=iter([.4]))
    assert curve["depth_in"] == [.2]


@pytest.mark.parametrize("length", [True, None, "1"])
def test_rstreng_screen_requires_numeric_length(length):
    with pytest.raises(ValueError, match="axial_length_in"):
        pipe_pressure_wall_screen(20, .5, "X52", "rstreng", axial_length_in=length,
                                  pressure_psi=1700, safety_factor=1.39)


@pytest.mark.parametrize("values", [[], False])
def test_plate_curve_does_not_invent_stress_cases(values):
    with pytest.raises(ValueError, match="sigma_x_values"):
        plate_acceptance_curve("AH36", 2400, 800, 16, sigma_x_values=values)


def test_plate_curve_requires_known_grade():
    with pytest.raises(ValueError, match="grade"):
        plate_acceptance_curve("X52", 2400, 800, 16)


def test_plate_loss_limit_leaves_a_ligament_at_zero_stress():
    curve = plate_acceptance_curve("AH36", 2400, 800, 16, sigma_x_values=[0])
    # The solver retains 1e-6 of the thickness at the perforation limit.
    assert curve["max_acceptable_loss_mm"][0] == pytest.approx(16 * (1 - 1e-6), abs=1e-10)
    assert curve["max_acceptable_loss_pct"][0] == pytest.approx(99.9999, abs=1e-10)


def test_rerating_uses_measured_wall_before_future_loss():
    curve = general_metal_loss_curves(20, .5, "X52", .2, current_t_in=.3,
                                     fca_values_in=[0, .1, .3])
    # Barlow pressure = 2 * 52000 * .72 * (.3 - FCA) / 20 psi.
    assert curve["mawp_psi"] == pytest.approx([1123.2, 748.8, 0])


@pytest.mark.parametrize("kwargs", [dict(D=1), dict(current_t_in=12), dict(t_min_in=10),
                                    dict(design_factor=72)])
def test_rerating_rejects_impossible_bore_or_factor(kwargs):
    with pytest.raises(ValueError):
        general_metal_loss_curves(**(dict(D=20, t=.5, grade="X52", t_min_in=.2) | kwargs))


def test_short_remaining_life_is_not_rounded_up_to_tenths():
    curve = general_metal_loss_curves(20, .5, "X52", .2, current_t_in=.203,
                                     corrosion_rates_in_yr=[.05])
    assert curve["remaining_life_yr"] == pytest.approx([.003 / .05])


@pytest.mark.parametrize("field", ["D", "t", "pressure_psi", "safety_factor", "max_depth_fraction"])
def test_wall_screen_refuses_missing_scalars(field):
    inputs = dict(D=20, t=.5, grade="X52", method="rstreng", axial_length_in=10,
                  pressure_psi=1700, safety_factor=1.39)
    with pytest.raises(ValueError, match=field):
        pipe_pressure_wall_screen(**{**inputs, field: None})


@pytest.mark.parametrize("field", ["fca_values_in", "corrosion_rates_in_yr"])
def test_general_loss_requires_a_sweep_for_supplied_values(field):
    with pytest.raises(ValueError, match=field):
        general_metal_loss_curves(20, .5, "X52", .2, **{field: False})


@pytest.mark.parametrize("wall, fraction, demand", [(.375, .333, 1300), (.5, .4, 1700.006)])
def test_returned_pipe_boundary_meets_reported_demand(wall, fraction, demand):
    curve = pipe_acceptance_curve(20, wall, "X52", "dnv", depth_fracs=[fraction],
                                  maop_psi=demand)
    length, = curve["max_acceptable_length_in"]
    depth, = curve["depth_in"]
    # Independent Part B check at the coordinates returned to the caller.
    q = math.sqrt(1 + .31 * length**2 / (20 * wall))
    intact = 2 * wall * 66700 / (20 - wall)
    pressure = .648 * intact * (1 - depth / wall) / (1 - depth / wall / q)
    assert pressure >= curve["maop_psi"] - 1e-9
    assert pressure == pytest.approx(demand, abs=1e-9)


def test_rerated_pressure_does_not_round_up():
    curve = general_metal_loss_curves(24, .5, "X52", .2, fca_values_in=[.021, .4987])
    # Barlow pressure per inch = 2 * 52000 * .72 / 24 = 3120 psi/in.
    assert curve["mawp_psi"] == pytest.approx([1494.48, 4.056])
