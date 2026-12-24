"""Bank suction force units and input domain (issue #6246, item 1).

rho * V^2 * (Am / h) * f has units kg/m^3 * m^2/s^2 * m = N/m. It is a
force per unit hull length. The total lateral force in N spreads it over the
vessel length (uniform-distribution assumption).
"""

from __future__ import annotations

import math

import numpy as np
import pytest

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


def test_force_scales_as_length_squared_at_fixed_speed():
    """Scaling every length by k at fixed V and rho scales a force in N by k^2."""
    k = 2.0
    scaled = dict(
        BASE,
        water_depth=BASE["water_depth"] * k,
        midship_area=BASE["midship_area"] * k * k,
        bank_clearance=BASE["bank_clearance"] * k,
        beam=BASE["beam"] * k,
        vessel_length=BASE["vessel_length"] * k,
    )
    r1 = pianc_bank_suction_force(**BASE)
    r2 = pianc_bank_suction_force(**scaled)
    assert r2.lateral_force_N / r1.lateral_force_N == pytest.approx(k**2, rel=1e-12)
    assert r2.yaw_moment_Nm / r1.yaw_moment_Nm == pytest.approx(k**3, rel=1e-12)


def test_hand_worked_values():
    """f = 0.40 exp(-1.5) = 0.0892522; q = 1025 * 4 * 10 * f = 3659.34 N/m."""
    r = pianc_bank_suction_force(**BASE)
    assert r.lateral_force_per_length_N_per_m == pytest.approx(3659.34, rel=1e-5)
    assert r.lateral_force_N == pytest.approx(3659.34 * 200.0, rel=1e-5)
    assert r.yaw_moment_Nm == pytest.approx(3659.34 * 200.0 * 50.0, rel=1e-5)


def test_numpy_scalars_accepted():
    r_np = pianc_bank_suction_force(
        **dict(
            BASE,
            speed_ms=np.int32(2),
            water_depth=np.float32(10.0),
            midship_area=np.int64(100),
            vessel_length=np.int32(200),
        )
    )
    r_py = pianc_bank_suction_force(**BASE)
    assert r_np.lateral_force_N == pytest.approx(r_py.lateral_force_N, rel=1e-6)
    assert isinstance(r_np.lateral_force_N, float)


@pytest.mark.parametrize(
    "name", ["speed_ms", "water_depth", "midship_area", "bank_clearance", "beam",
             "vessel_length", "rho"]
)
@pytest.mark.parametrize("bad", [True, False, None, "10", float("nan"), math.inf])
def test_non_numeric_or_non_finite_refused(name, bad):
    with pytest.raises((TypeError, ValueError)):
        pianc_bank_suction_force(**dict(BASE, rho=1025.0, **{name: bad}))
