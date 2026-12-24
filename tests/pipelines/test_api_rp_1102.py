"""Tests for the API RP 1102 stress combination and checks (#4670, part).

Independent cross-check (hand calc, recorded here): for D = 12.75 in,
t_w = 0.25 in, p = 1000 psi the mean-diameter Barlow hoop stress is
1000 * 12.5 / 0.5 = 25000 psi. With S_He = 2000, dS_H = 3000, dS_L = 1000,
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
)

BASE = dict(
    outside_diameter=12.75, wall_thickness=0.25, pressure=1000.0,
    earth_load_stress=2000.0, cyclic_hoop_stress=3000.0,
    cyclic_longitudinal_stress=1000.0, smys=52000.0, design_factor=0.72,
)


def test_barlow_hoop_stress_uses_mean_diameter():
    assert barlow_hoop_stress(1000.0, 12.75, 0.25) == pytest.approx(25000.0)


def test_barlow_accepts_numpy_integers():
    assert barlow_hoop_stress(np.int32(1000), np.int64(12), np.int32(1)) == pytest.approx(5500.0)


def test_principal_and_effective_stress_hand_calc():
    r = crossing_stress_check(**BASE)
    assert (r.s1, r.s2, r.s3) == pytest.approx((30000.0, 9100.0, -1000.0))
    s1, s2, s3 = r.s1, r.s2, r.s3
    expanded = math.sqrt(s1**2 + s2**2 + s3**2 - s1 * s2 - s2 * s3 - s3 * s1)
    assert r.effective_stress == pytest.approx(expanded)
    assert r.effective_stress == pytest.approx(27384.48, abs=0.01)
    assert r.allowable_stress == pytest.approx(37440.0)
    assert r.effective_utilisation == pytest.approx(27384.48 / 37440.0, rel=1e-6)
    assert r.hoop_utilisation == pytest.approx(25000.0 / 37440.0)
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
    assert "7th edition (December 2007, reaffirmed 2017 and 2024)" in mod.__doc__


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
    over = crossing_stress_check(**{**kw, "smys": math.nextafter(3000.0, 0.0)})
    assert not over.stress_checks_pass


HOOP_ONLY = dict(outside_diameter=12.75, wall_thickness=0.25, pressure=1000.0,
                 earth_load_stress=0.0, cyclic_hoop_stress=0.0,
                 cyclic_longitudinal_stress=5000.0, design_factor=1.0)


def test_hoop_check_alone_fails():
    # S_Hi = 25,000; S1 = 25,000, S2 = 5000 + 0.3 * 25,000 = 12,500, S3 = -1000:
    # S_eff = sqrt((12,500^2 + 13,500^2 + 26,000^2) / 2) = sqrt(507.25e6) = 22,522.21.
    r = crossing_stress_check(**HOOP_ONLY, smys=24000.0)
    assert r.effective_stress == pytest.approx(22522.21, abs=0.01)
    assert r.effective_utilisation < 1.0
    assert r.hoop_utilisation == pytest.approx(25000.0 / 24000.0)
    assert not r.stress_checks_pass


def test_hoop_utilisation_exactly_one_passes():
    r = crossing_stress_check(**HOOP_ONLY, smys=25000.0)
    assert r.hoop_utilisation == 1.0
    assert r.stress_checks_pass
    over = crossing_stress_check(**HOOP_ONLY, smys=math.nextafter(25000.0, 0.0))
    assert not over.stress_checks_pass


def test_joint_factor_lowers_only_the_hoop_allowable():
    # F * E * SMYS = 0.72 * 0.6 * 52,000 = 22,464 < S_Hi = 25,000.
    r = crossing_stress_check(**BASE, joint_factor=0.6)
    assert r.allowable_stress == pytest.approx(37440.0)
    assert r.hoop_allowable_stress == pytest.approx(22464.0)
    assert r.hoop_utilisation == pytest.approx(25000.0 / 22464.0)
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


def test_barlow_out_of_float_range_raises_value_error():
    with pytest.raises(ValueError):
        barlow_hoop_stress(1000.0, 12.75, 5e-324)


def test_negative_zero_pressure_gives_positive_zero():
    r = crossing_stress_check(**{**BASE, "pressure": -0.0})
    for value in (r.hoop_pressure_stress, r.hoop_utilisation, r.s3):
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
