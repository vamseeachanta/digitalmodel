"""Fix F1 of the wind_propulsion module report (#7994): non-finite inputs are refused.

On the reviewed revision the sign checks ``x < 0`` and ``x <= 0`` let NaN
through, so ``sail_forces``, ``force_from_coefficient``, ``heel_angle_deg``
and ``Rig`` returned or carried NaN forces and angles without an error.
"""
import math

import numpy as np
import pytest

from digitalmodel.wind_propulsion.aero import (
    AngleCoefficients, Rig, RotorCoefficients, force_from_coefficient, heel_angle_deg, sail_forces,
)
from digitalmodel.wind_propulsion.performance import thrust_per_m2_table
from digitalmodel.wind_propulsion.sources import Source

NAN, INF = math.nan, math.inf
SRC = Source("synthetic polar", "test table", "to verify")
POLAR = AngleCoefficients((0.0, 180.0), (1.0, 1.0), (0.1, 0.1), SRC)


def _rig(**kw):
    args = dict(rig_type="wing_sail", area_m2=100.0, coefficients=POLAR, z_ref_m=20.0, heel_lever_m=15.0)
    args.update(kw)
    return Rig(**args)


@pytest.mark.parametrize("aws, rho", [(NAN, 1.225), (INF, 1.225), (10.0, NAN), (10.0, INF)])
def test_sail_forces_refuses_non_finite(aws, rho):
    with pytest.raises(ValueError, match="finite"):
        sail_forces(_rig(), aws, 90.0, rho)


def test_sail_forces_refuses_non_finite_angle():
    with pytest.raises(ValueError, match="finite"):
        sail_forces(_rig(), 10.0, NAN)


@pytest.mark.parametrize("args", [(NAN, 10.0, 100.0), (1.0, NAN, 100.0), (1.0, 10.0, NAN),
                                  (1.0, INF, 100.0), (1.0, 10.0, INF)])
def test_force_from_coefficient_refuses_non_finite(args):
    with pytest.raises(ValueError, match="finite"):
        force_from_coefficient(*args)


def test_force_from_coefficient_refuses_non_finite_rho():
    with pytest.raises(ValueError, match="finite"):
        force_from_coefficient(1.0, 10.0, 100.0, rho=NAN)


@pytest.mark.parametrize("disp, gm", [(NAN, 2.0), (INF, 2.0), (1000.0, NAN), (1000.0, INF)])
def test_heel_angle_refuses_non_finite(disp, gm):
    with pytest.raises(ValueError, match="finite"):
        heel_angle_deg(1.0e6, disp, gm)


@pytest.mark.parametrize("kw", [{"area_m2": NAN}, {"area_m2": INF}, {"z_ref_m": NAN},
                                {"heel_lever_m": NAN}, {"heel_lever_m": INF}, {"count": True}])
def test_rig_refuses_non_finite_or_boolean(kw):
    with pytest.raises(ValueError):
        _rig(**kw)


def test_valid_case_still_gives_the_hand_value():
    # AWA 90 deg: X = L = 0.5 * 1.225 * 10^2 * 100 * 1.0 = 6125 N; Y = D = 612.5 N.
    f = sail_forces(_rig(), 10.0, 90.0)
    assert f.thrust_n == pytest.approx(6125.0, rel=1e-12)
    assert f.side_force_n == pytest.approx(612.5, rel=1e-12)
    assert heel_angle_deg(f.heel_moment_nm, 1000.0, 2.0) == pytest.approx(
        math.degrees(math.asin(612.5 * 15.0 / (1.0e6 * 9.80665 * 2.0))), rel=1e-12)


def test_numpy_wind_table_and_rig_count():
    rows = thrust_per_m2_table(_rig(), np.array([10]), np.array([90], dtype=np.float32))
    assert rows[0]["thrust_n_per_m2"] == pytest.approx(61.25)
    rig = _rig(count=np.int64(2), area_m2=np.int8(100))
    assert sail_forces(rig, np.float32(10), 90).thrust_n == pytest.approx(12_250)


@pytest.mark.parametrize("value", [NAN, INF, -INF])
def test_rig_requires_finite_operating_limit(value):
    with pytest.raises(ValueError, match="max_aws_mps"):
        _rig(max_aws_mps=value)


@pytest.mark.parametrize("value", [NAN, INF, -INF])
def test_rotor_requires_finite_spin(value):
    rotor = RotorCoefficients((0, 4), (0, 10), (0, 1), SRC, cp=(0, 0.2))
    with pytest.raises(ValueError, match="spin_ratio"):
        _rig(rig_type="rotor_sail", coefficients=rotor, spin_ratio=value)


@pytest.mark.parametrize("field", [
    "count", "area_m2", "z_ref_m", "heel_lever_m", "max_aws_mps", "spin_ratio",
])
def test_rig_rejects_nanosecond_duration(field):
    with pytest.raises(ValueError, match=field):
        _rig(**{field: np.timedelta64(5, "ns")})


@pytest.mark.parametrize("function, inputs", [
    (sail_forces, dict(aws_mps=10, awa_deg=90, rho=1.225)),
    (force_from_coefficient, dict(coefficient=1, aws_mps=10, area_m2=100, rho=1.225)),
    (heel_angle_deg, dict(heel_moment_nm=1, displacement_t=1000, gm_m=2, g=9.80665)),
])
@pytest.mark.parametrize("bad", [
    np.timedelta64(5, "ns"), np.timedelta64(5, "s"), np.datetime64("2026-01-01"),
    True, np.bool_(True), np.ma.masked, NAN, None, 1 + 0j, np.complex64(1), "5 ns",
])
def test_force_and_heel_require_real_scalars(function, inputs, bad):
    args = (_rig(),) if function is sail_forces else ()
    for field in inputs:
        with pytest.raises(ValueError, match=field):
            function(*args, **{**inputs, field: bad})


def test_rig_requires_matching_polar_and_text_name():
    with pytest.raises(ValueError, match="coefficients"):
        _rig(coefficients=None)
    with pytest.raises(ValueError, match="name"):
        _rig(name=None)
    with pytest.raises(ValueError, match="rig"):
        sail_forces(None, 10, 90)
