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
    assert r.passes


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
    assert not r.passes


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
])
def test_refuses_bad_optional_inputs(kwargs):
    with pytest.raises((TypeError, ValueError)):
        crossing_stress_check(**BASE, **kwargs)
