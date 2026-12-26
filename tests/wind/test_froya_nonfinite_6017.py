"""Issue #6017: FroyaTypeModel refuses non-finite inputs instead of hanging."""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.wind.averaging import FroyaTypeModel, compare_conversions
from digitalmodel.wind.sources import load_register

pytestmark = pytest.mark.timeout(10)


@pytest.fixture(scope="module")
def model():
    return FroyaTypeModel.from_mapping("dnv", load_register()["froya.dnv.coefficients"])


BAD = [math.nan, math.inf, -math.inf, np.float32("nan"), np.float64("inf")]


@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_reference_speed_refuses_non_finite_speed(model, bad):
    with pytest.raises(ValueError, match="finite"):
        model.reference_speed(bad, "10 min", 10.0)


@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_convert_refuses_non_finite_speed(model, bad):
    with pytest.raises(ValueError, match="finite"):
        model.convert(bad, 600.0, 3600.0, 10.0)


@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_speed_refuses_non_finite_u0_and_height(model, bad):
    with pytest.raises(ValueError, match="finite"):
        model.speed(bad, "10 min", 10.0)
    with pytest.raises(ValueError, match="finite"):
        model.speed(20.0, "10 min", bad)


def test_reference_speed_refuses_non_finite_height(model):
    with pytest.raises(ValueError, match="finite"):
        model.reference_speed(30.0, "10 min", math.nan)


def test_compare_conversions_refuses_nan(model):
    with pytest.raises(ValueError, match="finite"):
        compare_conversions(math.nan, "10 min", 10.0, [model])


def test_control_value_unchanged(model):
    # Benchmark control case averaging-froya-convert-10min-to-1h.
    assert model.convert(35.0, 600.0, 3600.0, 10.0) == pytest.approx(31.698419, abs=1e-6)


@pytest.mark.parametrize("speed", [np.int32(35), np.int64(35), np.float32(35.0)], ids=repr)
def test_numpy_scalar_speeds_still_convert(model, speed):
    assert model.convert(speed, 600.0, 3600.0, np.int32(10)) == pytest.approx(31.698419, abs=1e-5)


def test_zero_speed_still_zero(model):
    assert model.reference_speed(0.0, "10 min", 10.0) == 0.0
