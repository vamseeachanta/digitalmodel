"""Tests for the API RP 1102 earth-load and cyclic live-load stresses (#4670, part).

The factors are caller inputs; the values below are round numbers chosen for
a hand calc, not values read from the standard's figures.

Independent cross-check (hand calc, recorded here):

* earth load: K_He = 1000, B_e = 0.8, E_e = 0.9, gamma = 120 lb/ft^3
  = 120 / 1728 lb/in^3, D = 12.75 in: 1000 * 0.8 * 0.9 = 720;
  720 * 120 / 1728 = 50; 50 * 12.75 = 637.5 psi.
* highway: K_Hh = 20, G_Hh = 1.0, K_Lh = 15, G_Lh = 1.0, R = 1.0, L = 0.75,
  F_i = 1.5, w = 80 psi: dS_Hh = 20 * 0.75 * 1.5 * 80 = 1800 psi and
  dS_Lh = 15 * 0.75 * 1.5 * 80 = 1350 psi.
* railroad: N_H = 1.2, K_Hr = 250, G_Hr = 1.0, N_L = 1.1, K_Lr = 200,
  G_Lr = 0.9, F_i = 1.75, w = 13.9 psi: dS_Hr = 1.2 * 250 * 1.75 * 13.9
  = 7297.5 psi and dS_Lr = 200 * 0.9 * 1.1 * 1.75 * 13.9 = 4816.35 psi.

The same products are formed in the published API-1102-Loading calc
(revision 433a3db): app/calculations/highway.py lines 55, 75 and 76 and
app/calculations/railroad.py lines 49, 73 and 74.
"""

import datetime
import math
from dataclasses import replace
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.pipelines.api_rp_1102 import (
    earth_load_stress, highway_cyclic_stresses, railroad_cyclic_stresses,
)

EARTH = dict(stiffness_factor=1000.0, burial_factor=0.8, excavation_factor=0.9,
             soil_unit_weight=120.0 / 1728.0, outside_diameter=12.75)
HIGHWAY = dict(hoop_stiffness_factor=20.0, hoop_geometry_factor=1.0,
               longitudinal_stiffness_factor=15.0, longitudinal_geometry_factor=1.0,
               pavement_factor=1.0, axle_factor=0.75, impact_factor=1.5,
               surface_pressure=80.0)
RAILROAD = dict(hoop_stiffness_factor=250.0, hoop_geometry_factor=1.0,
                longitudinal_stiffness_factor=200.0, longitudinal_geometry_factor=0.9,
                impact_factor=1.75, surface_pressure=13.9,
                hoop_double_track_factor=1.2, longitudinal_double_track_factor=1.1)
CASES = [(earth_load_stress, EARTH), (highway_cyclic_stresses, HIGHWAY),
         (railroad_cyclic_stresses, RAILROAD)]
CASE_FIELDS = [(f, k) for f, base in CASES for k in sorted(base)]


def _call(func, base, **changes):
    return func(**{**base, **changes})


def test_earth_load_hand_calc():
    assert earth_load_stress(**EARTH) == pytest.approx(637.5, rel=1e-12)


def test_highway_hand_calc():
    r = highway_cyclic_stresses(**HIGHWAY)
    assert r.cyclic_hoop_stress == pytest.approx(1800.0, rel=1e-12)
    assert r.cyclic_longitudinal_stress == pytest.approx(1350.0, rel=1e-12)


def test_reusing_a_scalar_buffer_preserves_the_highway_load():
    hoop = np.array(1800.0)
    result = replace(highway_cyclic_stresses(**HIGHWAY), cyclic_hoop_stress=hoop)
    hoop[...] = 0
    assert result.cyclic_hoop_stress == 1800.0


def test_railroad_hand_calc():
    r = railroad_cyclic_stresses(**RAILROAD)
    assert r.cyclic_hoop_stress == pytest.approx(7297.5, rel=1e-12)
    assert r.cyclic_longitudinal_stress == pytest.approx(4816.35, rel=1e-12)


def test_railroad_single_track_defaults_to_one():
    single = {k: v for k, v in RAILROAD.items() if "double_track" not in k}
    r = railroad_cyclic_stresses(**single)
    assert r.cyclic_hoop_stress == pytest.approx(250 * 1.75 * 13.9, rel=1e-12)
    assert r.cyclic_longitudinal_stress == pytest.approx(200 * 0.9 * 1.75 * 13.9, rel=1e-12)


def test_hoop_and_longitudinal_factors_are_not_swapped():
    r = highway_cyclic_stresses(**{**HIGHWAY, "hoop_geometry_factor": 2.0})
    assert (r.cyclic_hoop_stress, r.cyclic_longitudinal_stress) == pytest.approx((3600.0, 1350.0))
    r = railroad_cyclic_stresses(**{**RAILROAD, "longitudinal_double_track_factor": 2.2})
    assert r.cyclic_hoop_stress == pytest.approx(7297.5)
    assert r.cyclic_longitudinal_stress == pytest.approx(2 * 4816.35)


def test_zero_surface_pressure_gives_zero_stress():
    for func, base in CASES[1:]:
        r = _call(func, base, surface_pressure=0)
        assert (r.cyclic_hoop_stress, r.cyclic_longitudinal_stress) == (0.0, 0.0)


def test_numpy_types_match_floats():
    as_numpy = {k: np.float32(v) if k == "soil_unit_weight" else np.float64(v)
                for k, v in EARTH.items()}
    assert earth_load_stress(**as_numpy) == pytest.approx(637.5, rel=1e-6)
    r = highway_cyclic_stresses(**{**HIGHWAY, "hoop_stiffness_factor": np.int32(20),
                                   "surface_pressure": np.int64(80),
                                   "impact_factor": np.array(1.5)})
    assert r == highway_cyclic_stresses(**HIGHWAY)


def test_decimal_inputs_on_a_rounding_step():
    # 0.1 + 0.2 is one float step over 0.3; the product stays one step close.
    r = highway_cyclic_stresses(**{**HIGHWAY, "axle_factor": 0.1 + 0.2})
    assert math.isclose(r.cyclic_hoop_stress, 20 * 0.3 * 1.5 * 80, rel_tol=1e-9)


@pytest.mark.parametrize("func,field", CASE_FIELDS, ids=lambda x: getattr(x, "__name__", x))
@pytest.mark.parametrize(
    "bad",
    [float("nan"), float("inf"), None, True, np.bool_(True), 1 + 0j, "1000",
     np.ma.masked, datetime.timedelta(1), datetime.datetime(2026, 1, 1),
     np.array([1.0])],
    ids=repr,
)
def test_refuses_non_real_inputs(func, field, bad):
    base = dict(CASES)[func]
    with pytest.raises((TypeError, ValueError)):
        _call(func, base, **{field: bad})


@pytest.mark.parametrize("func,field", CASE_FIELDS, ids=lambda x: getattr(x, "__name__", x))
def test_refuses_negative_inputs(func, field):
    with pytest.raises(ValueError, match=field):
        _call(func, dict(CASES)[func], **{field: -1.0})


@pytest.mark.parametrize("func,field", [c for c in CASE_FIELDS if c[1] != "surface_pressure"],
                         ids=lambda x: getattr(x, "__name__", x))
def test_refuses_zero_factor(func, field):
    with pytest.raises(ValueError, match=field):
        _call(func, dict(CASES)[func], **{field: 0.0})


def test_refuses_input_that_underflows_to_zero():
    with pytest.raises(ValueError, match="surface_pressure"):
        highway_cyclic_stresses(**{**HIGHWAY, "surface_pressure": Decimal("1e-500")})


def test_refuses_overflow_and_underflow_of_the_product():
    with pytest.raises(ValueError, match="earth_load_stress"):
        earth_load_stress(**{**EARTH, "stiffness_factor": 1e300, "burial_factor": 1e300})
    with pytest.raises(ValueError, match="cyclic_hoop_stress"):
        highway_cyclic_stresses(**{**HIGHWAY, "hoop_stiffness_factor": 1e-300,
                                   "surface_pressure": 1e-300})


@pytest.mark.parametrize("field,bad", [("cyclic_hoop_stress", -1.0),
                                       ("cyclic_longitudinal_stress", math.nan)])
def test_invalid_result_is_refused(field, bad):
    with pytest.raises(ValueError, match=field):
        replace(highway_cyclic_stresses(**HIGHWAY), **{field: bad})
