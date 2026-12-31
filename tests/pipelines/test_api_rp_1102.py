"""Tests for the API RP 1102 stress combination and checks (#4670, part).

Independent cross-check (hand calc, recorded here): for D = 12.75 in,
t_w = 0.25 in, p = 1000 psi the mean-diameter hoop stress is
1000 * 12.5 / 0.5 = 25000 psi and the Barlow (outside-diameter) hoop stress
is 1000 * 12.75 / 0.5 = 25500 psi. With S_He = 2000, dS_H = 3000, dS_L = 1000,
no thermal stress and nu = 0.3: S1 = 30000, S2 = 1000 + 0.3 * 27000 = 9100,
S3 = -1000 psi, and the von Mises stress from the expanded form
sqrt(S1^2 + S2^2 + S3^2 - S1*S2 - S2*S3 - S3*S1) is 27384.48 psi.
"""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.pipelines.api_rp_1102 import (
    barlow_hoop_stress,
    crossing_stress_check,
    mean_diameter_hoop_stress,
)

BASE = dict(
    outside_diameter=12.75, wall_thickness=0.25, pressure=1000.0,
    earth_load_stress=2000.0, cyclic_hoop_stress=3000.0,
    cyclic_longitudinal_stress=1000.0, smys=52000.0, design_factor=0.72,
)


def test_mean_diameter_hoop_stress():
    assert mean_diameter_hoop_stress(1000.0, 12.75, 0.25) == pytest.approx(25000.0)


def test_barlow_hoop_stress_uses_outside_diameter():
    assert barlow_hoop_stress(1000.0, 12.75, 0.25) == pytest.approx(25500.0)


def test_hoop_stresses_accept_numpy_integers():
    # 1000 * (12 - 1) / 2 = 5500; 1000 * 12 / 2 = 6000.
    args = (np.int32(1000), np.int64(12), np.int32(1))
    assert mean_diameter_hoop_stress(*args) == pytest.approx(5500.0)
    assert barlow_hoop_stress(*args) == pytest.approx(6000.0)


def test_principal_and_effective_stress_hand_calc():
    r = crossing_stress_check(**BASE)
    assert (r.s1, r.s2, r.s3) == pytest.approx((30000.0, 9100.0, -1000.0))
    s1, s2, s3 = r.s1, r.s2, r.s3
    expanded = math.sqrt(s1**2 + s2**2 + s3**2 - s1 * s2 - s2 * s3 - s3 * s1)
    assert r.effective_stress == pytest.approx(expanded)
    assert r.effective_stress == pytest.approx(27384.48, abs=0.01)
    assert r.allowable_stress == pytest.approx(37440.0)
    assert r.effective_utilisation == pytest.approx(27384.48 / 37440.0, rel=1e-6)
    assert r.hoop_pressure_stress == pytest.approx(25000.0)
    assert r.barlow_hoop_stress == pytest.approx(25500.0)
    assert r.hoop_utilisation == pytest.approx(0.68109, abs=1e-5)  # 25,500 / 37,440
    assert r.stress_checks_pass


def test_temperature_rise_reduces_longitudinal_stress():
    r = crossing_stress_check(**BASE, thermal_stress=5000.0)
    assert r.s2 == pytest.approx(4100.0)


def test_uniaxial_case_gives_hoop_stress():
    r = crossing_stress_check(**{**BASE, "pressure": 0.0, "cyclic_longitudinal_stress": 0.0,
                                 "earth_load_stress": 0.0}, poisson_ratio=0.0)
    assert r.effective_stress == pytest.approx(3000.0)


def test_fails_when_effective_stress_exceeds_allowable():
    r = crossing_stress_check(**{**BASE, "smys": 35000.0})
    assert r.effective_stress > r.allowable_stress
    assert not r.stress_checks_pass


@pytest.mark.parametrize("field", sorted(BASE))
@pytest.mark.parametrize(
    "bad",
    [float("nan"), float("inf"), None, True, np.bool_(True), 1 + 0j, "1000",
     np.ma.masked, datetime.timedelta(1), datetime.datetime(2026, 1, 1)],
    ids=repr,
)
def test_refuses_non_real_inputs(field, bad):
    with pytest.raises((TypeError, ValueError)):
        crossing_stress_check(**{**BASE, field: bad})


@pytest.mark.parametrize("field,bad", [
    ("outside_diameter", 0.0), ("wall_thickness", -0.1), ("wall_thickness", 6.375),
    ("pressure", -1.0), ("earth_load_stress", -1.0), ("cyclic_hoop_stress", -1.0),
    ("cyclic_longitudinal_stress", -1.0), ("smys", 0.0), ("design_factor", 0.0),
    ("design_factor", 1.1),
])
def test_refuses_out_of_domain_inputs(field, bad):
    with pytest.raises(ValueError):
        crossing_stress_check(**{**BASE, field: bad})


@pytest.mark.parametrize("kwargs", [
    {"poisson_ratio": 0.5}, {"poisson_ratio": float("nan")}, {"poisson_ratio": True},
    {"thermal_stress": float("nan")}, {"thermal_stress": None},
    {"joint_factor": 0.0}, {"joint_factor": 1.1}, {"joint_factor": float("nan")},
    {"joint_factor": None}, {"joint_factor": True},
])
def test_refuses_bad_optional_inputs(kwargs):
    with pytest.raises((TypeError, ValueError)):
        crossing_stress_check(**BASE, **kwargs)



# Second-reader round 2 -------------------------------------------------------

def test_verdict_is_not_named_as_a_crossing_pass():
    """The fatigue checks are not evaluated, so there is no ``passes`` verdict."""
    import digitalmodel.pipelines.api_rp_1102 as mod
    from digitalmodel.pipelines.api_rp_1102 import CrossingStressResult

    r = crossing_stress_check(**BASE)
    assert not hasattr(r, "passes")
    assert "fatigue checks are not evaluated" in CrossingStressResult.stress_checks_pass.__doc__
    assert "NOT an RP 1102 crossing pass" in CrossingStressResult.stress_checks_pass.__doc__
    assert "NOT a full RP 1102 crossing check" in mod.__doc__
    assert "7th edition (December 2007), with Errata 5" in mod.__doc__
    assert "reaffirmed" not in mod.__doc__


def test_large_cyclic_longitudinal_stress_is_not_a_crossing_verdict():
    # dS_L = 30 ksi passes the stress checks (S_eff 35,745 < 37,440 psi) but is
    # not checked for girth-weld fatigue; the verdict only covers stress checks.
    r = crossing_stress_check(**{**BASE, "cyclic_longitudinal_stress": 30000.0})
    assert r.effective_stress == pytest.approx(35745.07, abs=0.01)
    assert r.stress_checks_pass


def test_effective_utilisation_exactly_one_passes():
    # S1 = 3000, S2 = S3 = 0: S_eff = sqrt((3000^2 + 0 + 3000^2) / 2) = 3000 = F * SMYS.
    kw = dict(outside_diameter=12.75, wall_thickness=0.25, pressure=0.0,
              earth_load_stress=0.0, cyclic_hoop_stress=3000.0,
              cyclic_longitudinal_stress=0.0, smys=3000.0, design_factor=1.0,
              poisson_ratio=0.0)
    r = crossing_stress_check(**kw)
    assert r.effective_utilisation == 1.0
    assert r.stress_checks_pass
    # A real excess of 1e-6 relative fails (1e-9 is the rounding tolerance).
    over = crossing_stress_check(**{**kw, "smys": 3000.0 * (1 - 1e-6)})
    assert not over.stress_checks_pass


HOOP_ONLY = dict(outside_diameter=12.75, wall_thickness=0.25, pressure=1000.0,
                 earth_load_stress=0.0, cyclic_hoop_stress=0.0,
                 cyclic_longitudinal_stress=5000.0, design_factor=1.0)


def test_hoop_check_alone_fails():
    # S_Hi = 25,000; S1 = 25,000, S2 = 5000 + 0.3 * 25,000 = 12,500, S3 = -1000:
    # S_eff = sqrt((12,500^2 + 13,500^2 + 26,000^2) / 2) = sqrt(507.25e6) = 22,522.21.
    # Barlow: 1000 * 12.75 / 0.5 = 25,500 > 24,000.
    r = crossing_stress_check(**HOOP_ONLY, smys=24000.0)
    assert r.effective_stress == pytest.approx(22522.21, abs=0.01)
    assert r.effective_utilisation < 1.0
    assert r.hoop_utilisation == pytest.approx(25500.0 / 24000.0)
    assert not r.stress_checks_pass


@pytest.mark.parametrize("smys", [25000.0, 25200.0, 25499.0])
def test_mean_diameter_stress_under_allowable_but_barlow_over_fails(smys):
    # Second reader r3 point 1: S_Hi = 25,000 <= SMYS but p D / (2 t) = 25,500 > SMYS.
    r = crossing_stress_check(**HOOP_ONLY, smys=smys)
    assert r.hoop_pressure_stress <= r.hoop_allowable_stress
    assert not r.stress_checks_pass


def test_hoop_utilisation_exactly_one_passes():
    r = crossing_stress_check(**HOOP_ONLY, smys=25500.0)
    assert r.hoop_utilisation == 1.0
    assert r.stress_checks_pass
    over = crossing_stress_check(**HOOP_ONLY, smys=25500.0 * (1 - 1e-6))
    assert not over.stress_checks_pass


X52 = dict(outside_diameter=12.75, wall_thickness=0.25, earth_load_stress=0.0,
           cyclic_hoop_stress=0.0, cyclic_longitudinal_stress=0.0, smys=52000.0,
           design_factor=0.72)


def test_x52_at_its_design_pressure_passes():
    # 49 CFR 195.106 design pressure: 2 * 52,000 * 0.25 / 12.75 * 0.72 = 1468.235 psi.
    # At 1468 psi the Barlow stress is 1468 * 25.5 = 37,434 <= 37,440.
    r = crossing_stress_check(**X52, pressure=1468.0)
    assert r.barlow_hoop_stress == pytest.approx(37434.0)
    assert r.stress_checks_pass


def test_x52_over_its_design_pressure_fails():
    # 1480 psi > 1468.235 psi: Barlow 1480 * 25.5 = 37,740 > 37,440, although the
    # mean-diameter S_Hi = 1480 * 25 = 37,000 and S_eff are under the allowable.
    r = crossing_stress_check(**X52, pressure=1480.0)
    assert r.hoop_pressure_stress == pytest.approx(37000.0)
    assert r.barlow_hoop_stress == pytest.approx(37740.0)
    assert r.effective_utilisation < 1.0
    assert not r.stress_checks_pass


def test_x52_with_other_loads_over_design_pressure_fails():
    # 1475 * 25.5 = 37,612.5 > 37,440.
    r = crossing_stress_check(**{**X52, "earth_load_stress": 1000.0, "cyclic_hoop_stress": 1500.0,
                                 "cyclic_longitudinal_stress": 1500.0}, pressure=1475.0)
    assert r.barlow_hoop_stress == pytest.approx(37612.5)
    assert r.effective_utilisation < 1.0
    assert not r.stress_checks_pass


def test_temperature_factor_lowers_only_the_hoop_allowable():
    # F * T * SMYS = 0.72 * 0.9 * 52,000 = 33,696; 25,500 / 33,696 = 0.75677.
    r = crossing_stress_check(**BASE, temperature_factor=0.9)
    assert r.allowable_stress == pytest.approx(37440.0)
    assert r.hoop_allowable_stress == pytest.approx(33696.0)
    assert r.hoop_utilisation == pytest.approx(0.75677, abs=1e-5)
    assert r.stress_checks_pass
    # HOOP_ONLY at its boundary: T 1e-6 below 1 fails the hoop check.
    edge = crossing_stress_check(**HOOP_ONLY, smys=25500.0,
                                 temperature_factor=1 - 1e-6)
    assert not edge.stress_checks_pass


@pytest.mark.parametrize("bad", [0.0, -0.0, math.nextafter(1.0, 2.0), float("nan"), None,
                                 True, np.array([0.9])])
def test_refuses_bad_temperature_factor(bad):
    with pytest.raises((TypeError, ValueError)):
        crossing_stress_check(**BASE, temperature_factor=bad)


def test_temperature_factor_accepts_numpy_types():
    for value in (np.float32(0.5), np.int32(1), np.array(1.0)):
        r = crossing_stress_check(**BASE, temperature_factor=value)
        assert r.hoop_allowable_stress == pytest.approx(37440.0 * float(value))


def test_joint_factor_lowers_only_the_hoop_allowable():
    # F * E * SMYS = 0.72 * 0.6 * 52,000 = 22,464 < p D / (2 t) = 25,500.
    r = crossing_stress_check(**BASE, joint_factor=0.6)
    assert r.allowable_stress == pytest.approx(37440.0)
    assert r.hoop_allowable_stress == pytest.approx(22464.0)
    assert r.hoop_utilisation == pytest.approx(1.13515, abs=1e-5)  # 25,500 / 22,464
    assert r.effective_utilisation < 1.0
    assert not r.stress_checks_pass
    assert crossing_stress_check(**BASE).hoop_allowable_stress == pytest.approx(37440.0)


@pytest.mark.parametrize("field", ["pressure", "earth_load_stress"])
def test_large_finite_stresses_do_not_raise_overflow_error(field):
    big = 1e160 if field == "pressure" else 1e200
    for value in (big, np.float64(big)):
        r = crossing_stress_check(**{**BASE, field: value})
        assert math.isfinite(r.effective_stress)
        assert not r.stress_checks_pass


@pytest.mark.parametrize("kwargs", [
    {"earth_load_stress": 1e308, "cyclic_hoop_stress": 1e308},
    {"wall_thickness": 5e-324},
    {"smys": 5e-324, "design_factor": 0.5},
])
def test_results_out_of_float_range_raise_value_error(kwargs):
    with pytest.raises(ValueError):
        crossing_stress_check(**{**BASE, **kwargs})


@pytest.mark.parametrize("func", [barlow_hoop_stress, mean_diameter_hoop_stress])
def test_hoop_stress_out_of_float_range_raises_value_error(func):
    with pytest.raises(ValueError):
        func(1000.0, 12.75, 5e-324)


def test_effective_stress_when_sum_of_squares_overflows():
    # Each square is finite but their sum is not. S1 = 1.3e154, S2 = 0.39e154, S3 ~ 0:
    # S_eff = 1.3e154 * sqrt(1 + 0.09 - 0.3) = 1.3e154 * sqrt(0.79) = 1.1555e154.
    r = crossing_stress_check(**{**BASE, "earth_load_stress": 1.3e154})
    assert r.effective_stress == pytest.approx(1.3e154 * math.sqrt(0.79), rel=1e-9)
    assert not r.stress_checks_pass


def test_tiny_stresses_do_not_underflow_to_a_pass():
    # S1 = 2e-200, S2 = S3 = 0: S_eff = 2e-200, allowable 1e-200, utilisation 2.
    r = crossing_stress_check(outside_diameter=12.75, wall_thickness=0.25, pressure=0.0,
                              earth_load_stress=0.0, cyclic_hoop_stress=2e-200,
                              cyclic_longitudinal_stress=0.0, smys=1e-200,
                              design_factor=1.0, poisson_ratio=0.0)
    assert r.effective_utilisation == pytest.approx(2.0)
    assert not r.stress_checks_pass


def test_negative_zero_pressure_gives_positive_zero():
    r = crossing_stress_check(**{**BASE, "pressure": -0.0})
    for value in (r.hoop_pressure_stress, r.barlow_hoop_stress, r.hoop_utilisation, r.s3):
        assert value == 0.0 and math.copysign(1.0, value) == 1.0


def test_numpy_integer_and_float32_inputs_match_floats():
    as_np = {k: (np.int32(v) if float(v).is_integer() else np.float32(v)) for k, v in BASE.items()}
    as_np["design_factor"] = np.float64(0.72)
    as_np["wall_thickness"] = np.float64(0.25)
    as_np["outside_diameter"] = np.float64(12.75)
    r, ref = crossing_stress_check(**as_np), crossing_stress_check(**BASE)
    assert r.effective_stress == pytest.approx(ref.effective_stress)
    assert r.stress_checks_pass == ref.stress_checks_pass


@pytest.mark.parametrize("field", sorted(BASE))
def test_refuses_one_element_arrays(field):
    with pytest.raises(TypeError):
        crossing_stress_check(**{**BASE, field: np.array([1.0])})


# Second reader r3 point 1: at the exact 49 CFR 192.105(a) design pressure
# P = (2 S t / D) F E T, p D / (2 t) equals F E T SMYS, but each side rounds,
# so the raw utilisation can read 1.0000000000000002. The verdict compares
# within 1e-9 relative (digitalmodel.common.limits.within_limit).
#   10.75 x 0.344, X52, F 0.5:  2*52,000*0.344/10.75*0.5 = 1,664; 1,664*10.75/0.688 = 26,000.
#   10.75 x 0.344, X65, F 0.8:  2*65,000*0.344/10.75*0.8 = 3,328; 3,328*10.75/0.688 = 52,000.
#   4.5 x 0.219, X60, F 0.72:   2*60,000*0.219/4.5*0.72 = 4,204.8; 4,204.8*4.5/0.438 = 43,200.
#   4.5 x 0.25, X42, F 0.72, E 0.8: 2*42,000*0.25/4.5*0.576 = 2,688; 2,688*4.5/0.5 = 24,192.
@pytest.mark.parametrize("d, t, smys, f, e, p, hoop", [
    (10.75, 0.344, 52000.0, 0.5, 1.0, 1664.0, 26000.0),
    (10.75, 0.344, 65000.0, 0.8, 1.0, 3328.0, 52000.0),
    (4.5, 0.219, 60000.0, 0.72, 1.0, 4204.8, 43200.0),
    (4.5, 0.25, 42000.0, 0.72, 0.8, 2688.0, 24192.0),
])
def test_exact_decimal_design_pressure_passes_the_hoop_check(d, t, smys, f, e, p, hoop):
    r = crossing_stress_check(outside_diameter=d, wall_thickness=t, pressure=p,
                              earth_load_stress=0.0, cyclic_hoop_stress=0.0,
                              cyclic_longitudinal_stress=0.0, smys=smys,
                              design_factor=f, joint_factor=e)
    assert r.barlow_hoop_stress == pytest.approx(hoop, rel=1e-12)
    assert r.hoop_allowable_stress == pytest.approx(hoop, rel=1e-12)
    assert r.effective_utilisation < 1.0
    assert r.stress_checks_pass
    # A real excess of 1e-6 still fails.
    over = crossing_stress_check(outside_diameter=d, wall_thickness=t, pressure=p * (1 + 1e-6),
                                 earth_load_stress=0.0, cyclic_hoop_stress=0.0,
                                 cyclic_longitudinal_stress=0.0, smys=smys,
                                 design_factor=f, joint_factor=e)
    assert not over.stress_checks_pass


def test_small_pipe_does_not_lose_pressure_and_pass():
    # D/t = 10, so the mean and outside hoop stresses are 4.5p and 5p.
    r = crossing_stress_check(**{**X52, "outside_diameter": 1e-200, "wall_thickness": 1e-201,
                                 "smys": 2e-200, "design_factor": 1.0}, pressure=1e-200)
    assert r.hoop_pressure_stress == pytest.approx(4.5e-200, abs=0)
    assert r.hoop_utilisation == pytest.approx(2.5)
    assert not r.stress_checks_pass


@pytest.mark.parametrize("d,t,p,expected", [
    (1e308, 1e307, 10.0, 50.0),  # pD overflows
    (1e200, 1e-200, 1e-200, 5e199),  # D/t overflows
    (5 * math.ulp(0.0), 2 * math.ulp(0.0), 4.0, 5.0),  # D/2 rounds down to t
])
def test_hoop_stress_uses_the_full_ratio(d, t, p, expected):
    assert barlow_hoop_stress(p, d, t) == pytest.approx(expected)
    assert mean_diameter_hoop_stress(p, d, t) == pytest.approx(expected - p / 2)


def test_small_joint_factor_does_not_round_the_hoop_limit_up_to_a_pass():
    # F * E rounds back up to F, but the joint reduces the limit by 40%.
    f = math.ulp(0.0)
    r = crossing_stress_check(**{**X52, "design_factor": f, "smys": 1e300},
                              pressure=1.5e-25, joint_factor=0.6)
    assert r.hoop_allowable_stress == pytest.approx((1e300 * f) * 0.6, abs=0)
    assert r.hoop_utilisation > 1
    assert not r.stress_checks_pass


def test_subnormal_limit_does_not_hide_an_overload():
    # Both stress and allowable round to the smallest float. Demand is 1/0.6 times capacity.
    tiny = math.ulp(0.0)
    r = crossing_stress_check(**{**X52, "smys": tiny, "design_factor": 0.6,
                                 "cyclic_hoop_stress": tiny}, pressure=0)
    assert r.effective_utilisation == pytest.approx(1 / 0.6)
    assert not r.stress_checks_pass


def test_opposite_principal_stresses_have_a_finite_von_mises_result():
    # Principal stresses (+s, -s, 0) give sqrt(3) * s even when 2s overflows.
    r = crossing_stress_check(**{**X52, "cyclic_hoop_stress": 1e308},
                              pressure=0, thermal_stress=1e308)
    assert r.effective_stress == pytest.approx(math.sqrt(3) * 1e308)
    assert not r.stress_checks_pass


@pytest.mark.parametrize("change,field", [
    ({"smys": 1e-310}, "effective_utilisation"),
    ({"joint_factor": 1e-310}, "hoop_utilisation"),
])
def test_refuses_infinite_utilisation(change, field):
    with pytest.raises(ValueError, match=field):
        crossing_stress_check(**{**BASE, **change})


@pytest.mark.parametrize("field", ["pressure", "earth_load_stress", "cyclic_hoop_stress",
                                   "cyclic_longitudinal_stress", "thermal_stress", "poisson_ratio"])
def test_nonzero_input_must_not_disappear_during_conversion(field):
    from decimal import Decimal

    with pytest.raises(ValueError, match=field):
        crossing_stress_check(**{**BASE, field: Decimal("-1e-500")})


@pytest.mark.parametrize("field,bad", [
    ("effective_stress", -1.0), ("hoop_allowable_stress", math.inf),
    ("s1", None), ("s2", math.nan), ("barlow_hoop_stress", True),
    ("hoop_utilisation", ""), ("allowable_stress", 0.0),
])
def test_invalid_result_cannot_report_a_pass(field, bad):
    from dataclasses import replace

    with pytest.raises((TypeError, ValueError), match=field):
        replace(crossing_stress_check(**BASE), **{field: bad})


@pytest.mark.parametrize("field", ["design_factor", "joint_factor", "temperature_factor"])
def test_factor_above_one_must_not_round_down_to_one(field):
    from decimal import Decimal

    with pytest.raises(ValueError, match=field):
        crossing_stress_check(**{**BASE, field: Decimal("1.00000000000000001")})
