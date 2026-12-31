"""Explicit displaced volume for open or flooded structures (#2131).

The bounding box L x W x H overstates the displaced volume of an open or
flooded frame, so ``Structure.submerged_weight_N`` takes an explicit
``displaced_volume_m3`` when one is given.
"""
from __future__ import annotations

import datetime as dt

import numpy as np
import pytest

from digitalmodel.marine_ops.installation.models import Structure

G = 9.80665


def _frame(**overrides):
    fields = dict(name="Frame", length_m=6.0, width_m=4.0, height_m=3.0, mass_air_kg=20000.0)
    fields.update(overrides)
    return Structure(**fields)


def test_explicit_displaced_volume_sets_buoyancy():
    # By hand: 20000 * 9.80665 - 1025 * 9.80665 * 2.5
    #        = 196133.0 - 25129.540625 = 171003.459375 N
    frame = _frame(displaced_volume_m3=2.5)
    assert frame.submerged_weight_N() == pytest.approx(171003.459375, rel=1e-12)


def test_default_keeps_bounding_box_volume():
    # By hand: 196133.0 - 1025 * 9.80665 * 72 = 196133.0 - 723730.77 = -527597.77 N
    assert _frame().submerged_weight_N() == pytest.approx(-527597.77, rel=1e-12)


def test_numpy_integer_inputs_accepted():
    frame = _frame(mass_air_kg=np.int32(20000), displaced_volume_m3=np.int64(2))
    expected = 20000 * G - 1025.0 * G * 2.0
    assert frame.submerged_weight_N(rho_w=np.int32(1025)) == pytest.approx(expected, rel=1e-12)


BAD_VALUES = [
    True,
    np.bool_(True),
    float("nan"),
    float("inf"),
    None,
    "2.5",
    complex(2.5, 0.0),
    dt.timedelta(seconds=2),
    dt.datetime(2026, 1, 1),
    np.ma.masked,
]


@pytest.mark.parametrize("bad", BAD_VALUES + [0.0, -1.0])
@pytest.mark.parametrize(
    "field", ["displaced_volume_m3", "mass_air_kg", "length_m", "width_m", "height_m"]
)
def test_bad_structure_input_refused(field, bad):
    if field == "displaced_volume_m3" and bad is None:
        pytest.skip("None is the default: use the bounding box")
    frame = _frame(displaced_volume_m3=2.5)
    setattr(frame, field, bad)
    with pytest.raises((TypeError, ValueError)):
        frame.submerged_weight_N()


@pytest.mark.parametrize("bad", BAD_VALUES + [0.0, -1025.0])
def test_bad_water_density_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        _frame(displaced_volume_m3=2.5).submerged_weight_N(rho_w=bad)
