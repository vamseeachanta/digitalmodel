"""Non-finite inputs to SwabSurge are refused (issue #6343)."""

import math

import numpy as np
import pytest

from digitalmodel.well.drilling.swab_surge import SwabSurge

NAN = float("nan")
BASE = dict(
    pipe_od=5.0,
    pipe_id=4.276,
    hole_diameter=8.5,
    mud_weight=12.0,
    tvd=10000.0,
    plastic_viscosity=20.0,
    yield_point=15.0,
)


def _calc(**overrides):
    return SwabSurge(**{**BASE, **overrides})


@pytest.mark.parametrize(
    "name",
    [
        "pipe_od",
        "pipe_id",
        "hole_diameter",
        "mud_weight",
        "tvd",
        "plastic_viscosity",
        "yield_point",
        "clinging_constant",
    ],
)
@pytest.mark.parametrize("bad", [NAN, math.inf, -math.inf])
def test_constructor_refuses_non_finite_input(name, bad):
    with pytest.raises(ValueError, match=name):
        _calc(**{name: bad})


@pytest.mark.parametrize("bad", [NAN, math.inf])
def test_evaluate_refuses_non_finite_trip_speed(bad):
    calc = _calc()
    with pytest.raises(ValueError, match="trip_speed"):
        calc.evaluate(bad)
    with pytest.raises(ValueError, match="trip_speed"):
        calc.pressure(bad)


@pytest.mark.parametrize("bad", [NAN, math.inf, -math.inf])
def test_max_safe_trip_speed_refuses_non_finite_pore(bad):
    with pytest.raises(ValueError, match="pore_pressure_emw_ppg"):
        _calc().max_safe_trip_speed(pore_pressure_emw_ppg=bad, fracture_emw_ppg=12.8)


@pytest.mark.parametrize("bad", [NAN, math.inf, -math.inf])
def test_max_safe_trip_speed_refuses_non_finite_fracture(bad):
    with pytest.raises(ValueError, match="fracture_emw_ppg"):
        _calc().max_safe_trip_speed(11.5, bad)


def test_numpy_integer_and_float_inputs_match_python_numbers():
    ref = _calc(tvd=10000.0, mud_weight=12.0)
    np_calc = _calc(tvd=np.int32(10000), mud_weight=np.float32(12.0))
    assert np_calc.evaluate(np.int64(90)).as_dict() == pytest.approx(
        ref.evaluate(90.0).as_dict()
    )
    lim = np_calc.max_safe_trip_speed(np.float64(11.5), np.int32(13))
    assert lim.as_dict() == pytest.approx(ref.max_safe_trip_speed(11.5, 13.0).as_dict())
    assert isinstance(lim.pore_pressure_emw_ppg, float)


def test_finite_inputs_unchanged():
    r = _calc().evaluate(90.0)
    assert math.isfinite(r.surge_emw_ppg) and r.surge_emw_ppg > 12.0
    lim = _calc().max_safe_trip_speed(11.5, 12.8)
    assert lim.governing_ft_min > 0.0
