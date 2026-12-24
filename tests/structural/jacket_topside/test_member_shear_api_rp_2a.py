"""Shear checks, API RP 2A-WSD 21st edition Sec. 3.2.4 (#1643).

Comparator class: closed-form, evaluated by hand below.

Section D = 24 in, t = 1 in, Fy = 36 ksi:
  A  = pi/4 (24^2 - 22^2)  = 23 pi        = 72.2566 in^2
  Ip = pi/32 (24^4 - 22^4) = 3047.5 pi    = 9574.0036 in^4
Beam shear, V = 200 kips (Eq. 3.2.4-1, -2):
  fv = V / (0.5 A) = 400 / (23 pi) = 5.53582 ksi; Fv = 0.4 Fy = 14.4 ksi
  UC = 0.384432
Torsional shear, Mt = 3000 kip-in (Eq. 3.2.4-3, -4):
  fvt = Mt (D/2) / Ip = 36000 / (3047.5 pi) = 3.76018 ksi; Fvt = 14.4 ksi
  UC = 0.261124
"""

import math
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.structural.jacket_topside import (
    TubularSection,
    beam_shear_uc,
    torsional_shear_uc,
)


def _section(**overrides) -> TubularSection:
    values = dict(outer_diameter=24.0, wall_thickness=1.0, yield_strength=36.0)
    values.update(overrides)
    return TubularSection(**values)


def test_beam_shear_hand_value():
    r = beam_shear_uc(_section(), 200.0)
    assert r.check_type == "beam_shear"
    assert r.applied_stress == pytest.approx(400.0 / (23.0 * math.pi), rel=1e-12)
    assert r.applied_stress == pytest.approx(5.53582, abs=1e-5)
    assert r.allowable_stress == pytest.approx(14.4, rel=1e-12)
    assert r.unity_check == pytest.approx(0.384432, abs=1e-6)
    assert r.passes and r.status == "PASS"
    assert r.details["equation"] == "3.2.4-1, 3.2.4-2"


def test_torsional_shear_hand_value():
    r = torsional_shear_uc(_section(), 3000.0)
    assert r.check_type == "torsional_shear"
    assert r.applied_stress == pytest.approx(36000.0 / (3047.5 * math.pi), rel=1e-12)
    assert r.applied_stress == pytest.approx(3.76018, abs=1e-5)
    assert r.allowable_stress == pytest.approx(14.4, rel=1e-12)
    assert r.unity_check == pytest.approx(0.261124, abs=1e-6)
    assert r.details["Ip"] == pytest.approx(3047.5 * math.pi, rel=1e-12)
    assert r.passes


def test_shear_fails_above_allowable():
    # fv = Fv exactly at V = 0.4 Fy * 0.5 A; 10 % more must fail.
    v_limit = 14.4 * 0.5 * 23.0 * math.pi
    assert beam_shear_uc(_section(), v_limit).unity_check == pytest.approx(1.0)
    over = beam_shear_uc(_section(), 1.1 * v_limit)
    assert not over.passes and over.status == "FAIL"
    assert not torsional_shear_uc(_section(), 20000.0).passes


def test_zero_load_and_numpy_scalars():
    assert beam_shear_uc(_section(), 0.0).unity_check == 0.0
    r = torsional_shear_uc(
        _section(outer_diameter=np.int32(24), wall_thickness=np.float32(1.0),
                 yield_strength=np.int64(36)),
        np.int32(3000),
    )
    assert r.unity_check == pytest.approx(0.261124, abs=1e-6)
    assert beam_shear_uc(_section(), Decimal("200")).unity_check == pytest.approx(
        0.384432, abs=1e-6)


BAD_VALUES = [float("nan"), float("inf"), None, True, np.bool_(True), 1 + 0j,
              "200", np.ma.masked, np.timedelta64(1, "s"), np.datetime64("2026-01-01")]


@pytest.mark.parametrize("func", [beam_shear_uc, torsional_shear_uc])
@pytest.mark.parametrize("bad", BAD_VALUES, ids=repr)
def test_refuses_bad_load(func, bad):
    with pytest.raises((TypeError, ValueError)):
        func(_section(), bad)


@pytest.mark.parametrize("func", [beam_shear_uc, torsional_shear_uc])
def test_refuses_negative_load(func):
    with pytest.raises(ValueError):
        func(_section(), -1.0)


@pytest.mark.parametrize("func", [beam_shear_uc, torsional_shear_uc])
@pytest.mark.parametrize("field", ["outer_diameter", "wall_thickness",
                                   "yield_strength", "elastic_modulus",
                                   "effective_length"])
@pytest.mark.parametrize("bad", BAD_VALUES + [-1.0], ids=repr)
def test_refuses_bad_section(func, field, bad):
    with pytest.raises((TypeError, ValueError)):
        func(_section(**{field: bad}), 1.0)


@pytest.mark.parametrize("func", [beam_shear_uc, torsional_shear_uc])
def test_refuses_solid_or_inverted_wall(func):
    with pytest.raises(ValueError):
        func(_section(wall_thickness=12.0), 1.0)
