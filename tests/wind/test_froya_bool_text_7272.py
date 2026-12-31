"""Issue #7272: wind averaging refuses booleans, text and other non-real inputs."""

from __future__ import annotations

import datetime as dt
import math

import numpy as np
import pytest

from digitalmodel.wind.averaging import (
    FroyaTypeModel,
    GustCurveModel,
    compare_conversions,
    period_seconds,
)
from digitalmodel.wind.sources import as_number, load_register

pytestmark = pytest.mark.timeout(10)


@pytest.fixture(scope="module")
def model():
    return FroyaTypeModel.from_mapping("dnv", load_register()["froya.dnv.coefficients"])


@pytest.fixture(scope="module")
def gust():
    return GustCurveModel.from_sourced("durst", load_register()["durst.asce7.curve"])


BAD = [
    True,
    False,
    np.bool_(True),
    "35",
    "abc",
    None,
    1 + 0j,
    dt.timedelta(seconds=600),
    dt.datetime(2026, 1, 1),
    np.ma.masked,
]
IDS = [repr(type(b).__name__) + "-" + str(i) for i, b in enumerate(BAD)]


@pytest.mark.parametrize("bad", BAD, ids=IDS)
def test_as_number_refuses_non_real(bad):
    with pytest.raises(ValueError, match="real scalar"):
        as_number(bad, "x")


@pytest.mark.parametrize("bad", [b for b in BAD if not isinstance(b, str)])
def test_period_seconds_refuses_non_real(bad):
    with pytest.raises(ValueError):
        period_seconds(bad)


@pytest.mark.parametrize("bad", BAD, ids=IDS)
def test_speed_refuses_non_real_in_every_input(model, bad):
    with pytest.raises(ValueError):
        model.speed(bad, 600, 10)
    with pytest.raises(ValueError):
        model.speed(35, bad, 10)
    with pytest.raises(ValueError):
        model.speed(35, 600, bad)


@pytest.mark.parametrize("bad", BAD, ids=IDS)
def test_reference_speed_and_convert_refuse_non_real(model, bad):
    with pytest.raises(ValueError):
        model.reference_speed(bad, 600, 10)
    with pytest.raises(ValueError):
        model.reference_speed(35, bad, 10)
    with pytest.raises(ValueError):
        model.reference_speed(35, 600, bad)
    with pytest.raises(ValueError):
        model.convert(bad, 600, 3600, 10)
    with pytest.raises(ValueError):
        model.convert(35, 600, bad, 10)


@pytest.mark.parametrize("bad", BAD, ids=IDS)
def test_gust_and_compare_refuse_non_real(model, gust, bad):
    with pytest.raises(ValueError):
        gust.convert(bad, 600, 3)
    with pytest.raises(ValueError):
        compare_conversions(bad, 600, 10, [model])


def test_numpy_reals_and_labels_still_accepted(model, gust):
    plain = model.speed(35.0, 600.0, 10.0)
    assert model.speed(np.int32(35), np.int64(600), np.float32(10)) == pytest.approx(plain, rel=1e-9)
    assert model.speed(35, "10 min", 10) == pytest.approx(plain, rel=1e-9)
    assert model.speed(np.array(35.0), 600, 10) == pytest.approx(plain, rel=1e-9)
    assert gust.convert(np.int32(30), "10 min", "3 s") == pytest.approx(30 * 1.521 / 1.065, rel=1e-9)


def test_period_on_edges(model, gust):
    # At t = t_ref the gust term is 1; at the table ends the ratio is the end value.
    assert model.speed(35, 3600, 10) == pytest.approx(35.0, rel=1e-12)
    assert gust.ratio(3) == pytest.approx(1.521, rel=1e-12)
    assert gust.ratio(3600) == pytest.approx(1.0, rel=1e-12)
    for edge in (0, 0.0, -1, math.nan, math.inf):
        with pytest.raises(ValueError):
            period_seconds(edge)
