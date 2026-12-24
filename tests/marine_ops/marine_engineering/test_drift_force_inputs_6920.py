"""Issue #6920: drift_force and Flow must refuse bool, complex and overflow.

Accepted domain: every density, area, drag coefficient and velocity or force
component is a real scalar (Python or NumPy integer or float, Decimal,
Fraction, or a 0-d numeric array) that fits in a float and is finite;
density > 0, area and Cd >= 0. A result that overflows to inf is refused.
"""

import math
from datetime import datetime, timedelta
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.marine_operations.towing import Flow, drift_force

STILL = Flow((0.0, 0.0), 0.0, 0.0)

BAD = {
    "bool": True,
    "np_bool": np.True_,
    "0d_bool_array": np.array(True),
    "np_complex": np.complex128(0.8 + 3j),
    "complex": 1 + 0j,
    "int_10e400": 10**400,
    "nan": float("nan"),
    "inf": float("inf"),
    "none": None,
    "text": "1025",
    "timedelta": timedelta(seconds=1),
    "datetime": datetime(2026, 1, 1),
    "masked": np.ma.masked,
    "array": np.array([1.0, 2.0]),
}
BAD_SCALARS = pytest.mark.parametrize("bad", list(BAD.values()), ids=list(BAD))


def _loads(**kwargs):
    base = {"current": Flow((1.0, 0.0), 10.0, 1.0), "wind": STILL}
    base.update(kwargs)
    return drift_force(**base)


@BAD_SCALARS
@pytest.mark.parametrize("name", ["water_density_kg_m3", "air_density_kg_m3"])
def test_density_refused(name, bad):
    with pytest.raises(ValueError):
        _loads(wind=Flow((1.0, 0.0), 10.0, 1.0), **{name: bad})


@BAD_SCALARS
@pytest.mark.parametrize("slot", ["velocity", "area", "cd"])
def test_flow_fields_refused(slot, bad):
    args = {"velocity": (1.0, 0.0), "area": 10.0, "cd": 1.0}
    args[slot] = (bad, 0.0) if slot == "velocity" else bad
    with pytest.raises(ValueError):
        Flow(args["velocity"], args["area"], args["cd"])


@BAD_SCALARS
@pytest.mark.parametrize("name", ["tow_velocity_m_s", "wave_drift_n"])
def test_vector_components_refused(name, bad):
    with pytest.raises(ValueError):
        _loads(**{name: (0.0, bad)})


@pytest.mark.parametrize("bad", [1.0, "ab", (1.0,), (1.0, 2.0, 3.0), None])
def test_vector_shape_refused(bad):
    with pytest.raises(ValueError):
        Flow(bad, 10.0, 1.0)
    with pytest.raises(ValueError):
        _loads(wave_drift_n=bad)


def test_bool_velocity_not_read_as_one():
    """Issue example: Flow((True, 0.0), 10, 1) gave 5125 N."""
    with pytest.raises(ValueError):
        Flow((True, 0.0), 10, 1)


def test_overflow_refused():
    """Issue example: 1e155 m/s gave inf instead of an error."""
    with pytest.raises(ValueError):
        _loads(current=Flow((1e155, 0.0), 10.0, 1.0))
    with pytest.raises(ValueError):
        _loads(wave_drift_n=(1.7e308, 0.0), current=Flow((1e154, 0.0), 1.0, 1.0))


def test_numeric_types_accepted_and_match_float():
    # 0.5 * 1025 * 1 * 10 * 1**2 = 5125 N
    ref = _loads(water_density_kg_m3=1025.0).current_n
    assert ref == (5125.0, 0.0)
    for density in (np.int32(1025), np.float32(1025), Decimal("1025"), np.array(1025)):
        out = _loads(water_density_kg_m3=density)
        assert out.current_n == ref
        assert all(type(v) is float for v in out.current_n)
    flow = Flow((np.int32(1), np.float64(0)), np.int64(10), Decimal(1))
    assert _loads(current=flow, water_density_kg_m3=1025).current_n == ref
    assert math.isclose(_loads(water_density_kg_m3=1025).resultant_n, 5125.0)
