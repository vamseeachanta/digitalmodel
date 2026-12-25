"""Issue #7273: FroyaTypeModel.speed refuses a negative reference speed with ValueError.

With the DNV-RP-C205 coefficients (c1 = 0.148, c2 = 0.5), 1 + c1 * U0 is
negative below U0 = -1/0.148 = -6.7568 m/s, and Python returned a complex
power that then failed the profile test with a TypeError.
"""

from __future__ import annotations

import datetime
import math

import numpy as np
import pytest

from digitalmodel.wind.averaging import FroyaTypeModel
from digitalmodel.wind.sources import load_register

pytestmark = pytest.mark.timeout(10)


@pytest.fixture(scope="module")
def model():
    return FroyaTypeModel.from_mapping("dnv", load_register()["froya.dnv.coefficients"])


@pytest.mark.parametrize("u0", [-35.0, -1.0 / 0.148, -6.76, -1.0, -1e-12, np.int32(-35)], ids=repr)
def test_negative_reference_speed_is_value_error(model, u0):
    with pytest.raises(ValueError, match="reference speed"):
        model.speed(u0, "10 min", 10.0)


@pytest.mark.parametrize("u0", [0.0, -0.0, np.int32(0)], ids=repr)
def test_zero_reference_speed_is_on_the_edge(model, u0):
    assert model.speed(u0, "10 min", 10.0) == 0.0


@pytest.mark.parametrize("height", [0.0, -10.0, np.int32(0)], ids=repr)
def test_non_positive_height_is_value_error(model, height):
    with pytest.raises(ValueError, match="height"):
        model.speed(20.0, "10 min", height)


BAD = [True, np.bool_(True), None, 1 + 0j, datetime.timedelta(seconds=600),
       datetime.datetime(2026, 1, 1), np.ma.masked, "abc", "35"]


@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_bad_types_refused_for_every_input(model, bad):
    with pytest.raises((TypeError, ValueError)):
        model.speed(bad, "10 min", 10.0)
    with pytest.raises((TypeError, ValueError)):
        model.speed(20.0, "10 min", bad)
    with pytest.raises((TypeError, ValueError)):
        model.speed(20.0, bad, 10.0)


def test_nan_refused_for_every_input(model):
    for args in ((math.nan, 600.0, 10.0), (20.0, math.nan, 10.0), (20.0, 600.0, math.nan)):
        with pytest.raises(ValueError):
            model.speed(*args)


@pytest.mark.parametrize("u0", [35, np.int32(35), np.float32(35.0), np.array(35.0)], ids=repr)
def test_numeric_scalars_still_accepted(model, u0):
    assert model.speed(u0, 3600, 10) == pytest.approx(35.0)


def test_rounding_edge_on_reference_height(model):
    # z built from decimal steps lands on z_ref = 10 m within float rounding.
    z = sum([0.1] * 100)
    assert math.isclose(model.speed(20.0, "1 h", z), 20.0, rel_tol=1e-9)
