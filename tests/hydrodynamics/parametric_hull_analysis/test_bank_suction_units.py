"""Bank suction force units and input domain (issue #6246 item 1, PR #6681).

rho * V^2 * (Am / h) * f has units kg/m^3 * m^2/s^2 * m = N/m: a force per
unit hull length. No confirmed source gives the length distribution or lever
arm that would turn it into a force in N or a moment in N*m, so those two
outputs are NaN and the formula is labelled an uncited screening assumption.
"""

from __future__ import annotations

import datetime
import inspect
import math
from decimal import Decimal
from fractions import Fraction

import numpy as np
import pandas as pd
import pytest

from digitalmodel.hydrodynamics.parametric_hull_analysis import models, shallow_water
from digitalmodel.hydrodynamics.parametric_hull_analysis.models import BankSlopeType
from digitalmodel.hydrodynamics.parametric_hull_analysis.shallow_water import (
    pianc_bank_suction_force,
)

BASE = dict(
    speed_ms=2.0,
    water_depth=10.0,
    midship_area=100.0,
    bank_clearance=30.0,
    slope=BankSlopeType.MODERATE,
    beam=30.0,
    vessel_length=200.0,
)
NAMES = ["speed_ms", "water_depth", "midship_area", "bank_clearance", "beam",
         "vessel_length", "rho"]


def test_per_length_scales_as_length_at_fixed_speed():
    """Scaling every length by k at fixed V and rho scales a force in N/m by k."""
    k = 2.0
    scaled = dict(
        BASE,
        water_depth=BASE["water_depth"] * k,
        midship_area=BASE["midship_area"] * k * k,
        bank_clearance=BASE["bank_clearance"] * k,
        beam=BASE["beam"] * k,
        vessel_length=BASE["vessel_length"] * k,
    )
    q1 = pianc_bank_suction_force(**BASE).lateral_force_per_length_N_per_m
    q2 = pianc_bank_suction_force(**scaled).lateral_force_per_length_N_per_m
    assert q2 / q1 == pytest.approx(k, rel=1e-12)


def test_hand_worked_value():
    """f = 0.40 exp(-1.5) = 0.0892521; q = 1025 * 4 * 10 * f = 3659.3346 N/m."""
    r = pianc_bank_suction_force(**BASE)
    assert r.lateral_force_per_length_N_per_m == pytest.approx(3659.3346, rel=1e-7)


def test_pr_case_value():
    """f = 0.60 exp(-1.8) = 0.0991793; q = 1025 * 25 * 25.6 * f = 65061.64 N/m."""
    r = pianc_bank_suction_force(
        5.0, 15.0, 384.0, 60.0, BankSlopeType.STEEP, beam=40.0, vessel_length=250.0
    )
    assert r.lateral_force_per_length_N_per_m == pytest.approx(65061.64, rel=1e-7)


def test_force_in_newtons_and_moment_are_not_invented():
    """Round 2, points 1 and 2: no sourced length or lever arm, so NaN."""
    r = pianc_bank_suction_force(**BASE)
    assert math.isnan(r.lateral_force_N)
    assert math.isnan(r.yaw_moment_Nm)


def test_vessel_length_does_not_change_per_length_value():
    q1 = pianc_bank_suction_force(**BASE).lateral_force_per_length_N_per_m
    q2 = pianc_bank_suction_force(
        **dict(BASE, vessel_length=400.0)
    ).lateral_force_per_length_N_per_m
    assert q1 == q2


def test_no_unconfirmed_pianc_clause_attribution():
    """Round 2, point 1: '§5.2' / 'Table 5.2' attribution is not confirmed."""
    doc = inspect.getdoc(pianc_bank_suction_force)
    assert "uncited screening assumption" in doc
    assert "References\n----------\nNone confirmed" in doc
    assert "spreads" not in doc and "uniform" not in doc
    assert "uncited screening" in inspect.getdoc(models.BankEffectResult)
    src = inspect.getsource(shallow_water)
    assert "# PIANC 121 Table 5.2 empirical coefficients" not in src


def test_numpy_scalars_accepted():
    r_np = pianc_bank_suction_force(
        **dict(
            BASE,
            speed_ms=np.int32(2),
            water_depth=np.float32(10.0),
            midship_area=np.int64(100),
            bank_clearance=np.int8(30),
            beam=np.uint8(30),
            vessel_length=np.int16(200),
            rho=np.int32(1025),
        )
    )
    r_py = pianc_bank_suction_force(**BASE)
    assert r_np.lateral_force_per_length_N_per_m == pytest.approx(
        r_py.lateral_force_per_length_N_per_m, rel=1e-12
    )
    assert type(r_np.lateral_force_per_length_N_per_m) is float


def test_small_int_speed_does_not_wrap():
    """np.int8(12)**2 would wrap in int8; the value is converted to float first."""
    r8 = pianc_bank_suction_force(**dict(BASE, speed_ms=np.int8(12)))
    rf = pianc_bank_suction_force(**dict(BASE, speed_ms=12.0))
    assert r8.lateral_force_per_length_N_per_m == rf.lateral_force_per_length_N_per_m


def test_fraction_accepted_as_real():
    r = pianc_bank_suction_force(**dict(BASE, speed_ms=Fraction(2)))
    assert r.lateral_force_per_length_N_per_m == pytest.approx(3659.3346, rel=1e-7)


@pytest.mark.parametrize("name", NAMES)
@pytest.mark.parametrize(
    "make",
    [np.int32, np.float32, lambda v: Decimal(str(v)), lambda v: np.array(float(v))],
    ids=["int32", "float32", "Decimal", "0-d array"],
)
def test_shared_validator_accepts_real_scalars(name, make):
    """Round 3: domains are checked with digitalmodel.common.validate.

    A NumPy integer, a Decimal and a 0-d numeric array are real scalars under
    the shared convention and give the same q as the plain float.
    """
    inputs = {**BASE, "rho": 1025.0}
    ref = pianc_bank_suction_force(**inputs)
    r = pianc_bank_suction_force(**{**inputs, name: make(inputs[name])})
    assert r.lateral_force_per_length_N_per_m == ref.lateral_force_per_length_N_per_m


def test_zero_speed_gives_zero_per_length():
    r = pianc_bank_suction_force(**dict(BASE, speed_ms=0))
    assert r.lateral_force_per_length_N_per_m == 0.0


@pytest.mark.parametrize("name", NAMES)
@pytest.mark.parametrize(
    "bad",
    [True, False, np.True_, np.array(True), np.ma.masked, None, pd.NA, pd.NaT,
     "10", "", [2.0], np.array([2.0]), complex(2, 0), np.complex128(2),
     np.timedelta64(100, "s"), np.timedelta64("NaT"), np.datetime64("2026-01-01"),
     datetime.date(2026, 1, 1), datetime.time(1), datetime.datetime(2026, 1, 1),
     datetime.timedelta(seconds=2), pd.Timestamp(0)],
)
def test_non_real_refused_with_type_error(name, bad):
    with pytest.raises(TypeError, match=f"pianc_bank_suction_force: {name} must be a real scalar"):
        pianc_bank_suction_force(**{**BASE, "rho": 1025.0, name: bad})


@pytest.mark.parametrize("name", NAMES)
@pytest.mark.parametrize(
    "bad",
    [float("nan"), np.float32("nan"), math.inf, -math.inf, 10**400, Decimal("NaN")],
)
def test_non_finite_refused_with_value_error(name, bad):
    with pytest.raises(ValueError, match="must be finite|must fit in a float"):
        pianc_bank_suction_force(**{**BASE, "rho": 1025.0, name: bad})


def test_overflowing_q_refused():
    """Finite inputs whose q overflows raise, not return inf."""
    with pytest.raises(ValueError, match="overflows"):
        pianc_bank_suction_force(**dict(BASE, speed_ms=1e155))
    with pytest.raises(ValueError, match="overflows"):
        pianc_bank_suction_force(**dict(BASE, water_depth=5e-324))


def test_clearance_threshold():
    pianc_bank_suction_force(**dict(BASE, bank_clearance=15.0))
    with pytest.raises(ValueError):
        pianc_bank_suction_force(**dict(BASE, bank_clearance=14.999999999999998))
