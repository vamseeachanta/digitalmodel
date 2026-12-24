"""arps_rate and arps_cumulative refuse inputs outside Arps (1945) (#5982).

Arps defines decline for D >= 0, 0 <= b <= 1 and t >= 0.
"""

import math

import numpy as np
import pytest

from digitalmodel.marine_ops.arps import arps_cumulative, arps_rate

NAN = float("nan")
INF = float("inf")

BAD = [
    pytest.param({"days": NAN}, "days", id="nan-days"),
    pytest.param({"days": -1.0}, "days", id="negative-days"),
    pytest.param({"decline": -0.001}, "decline", id="negative-decline"),
    pytest.param({"decline": NAN}, "decline", id="nan-decline"),
    pytest.param({"decline": INF}, "decline", id="inf-decline"),
    pytest.param({"b": -0.1}, "b", id="negative-b"),
    pytest.param({"b": 1.5}, "b", id="b-above-one"),
    pytest.param({"b": NAN}, "b", id="nan-b"),
]
BASE = {"qi": 1000.0, "decline": 0.001, "b": 0.5, "days": 100.0}


@pytest.mark.parametrize("fn", [arps_rate, arps_cumulative])
@pytest.mark.parametrize("override, name", BAD)
def test_refuses_input_outside_arps(fn, override, name):
    with pytest.raises(ValueError, match=name):
        fn(**{**BASE, **override})


def test_issue_cases():
    # arps-rate-nan-days-refused and arps-rate-negative-decline-refused
    with pytest.raises(ValueError):
        arps_rate(1000.0, 0.001, 0.5, NAN)
    with pytest.raises(ValueError):
        arps_rate(1000.0, -0.001, 0.5, 100.0)


def test_valid_inputs_unchanged():
    # Hyperbolic: qi / (1 + b D t)^(1/b) = 1000 / 1.05^2
    assert arps_rate(1000.0, 0.001, 0.5, 100.0) == pytest.approx(1000.0 / 1.05**2)
    assert arps_rate(1000.0, 0.001, 0.0, 100.0) == pytest.approx(
        1000.0 * math.exp(-0.1)
    )
    assert arps_rate(1000.0, 0.0, 1.0, 100.0) == 1000.0
    assert arps_cumulative(1000.0, 0.0, 0.5, 100.0) == 100_000.0
    # Harmonic: qi/D * ln(1 + D t)
    assert arps_cumulative(1000.0, 0.001, 1.0, 100.0) == pytest.approx(
        1e6 * math.log(1.1)
    )


def test_numpy_scalar_types_accepted():
    rate = arps_rate(np.int32(1000), np.float32(0.001), np.float64(0.5), np.int32(100))
    assert rate == pytest.approx(1000.0 / 1.05**2, rel=1e-6)
    cum = arps_cumulative(np.int64(1000), 0.001, np.int32(1), np.int32(100))
    assert cum == pytest.approx(1e6 * math.log(1.1))


def test_infinite_days_gives_volume_to_limit():
    # production_schedule asks for the tail volume to the economic limit this way.
    # Hyperbolic b=0.5: x = ln(qi/limit), N = qi/D * (1 - exp(-x/2)) / 0.5
    expected = 1e6 * (1 - math.sqrt(0.1)) / 0.5
    assert arps_cumulative(1000.0, 0.001, 0.5, INF, limit=100.0) == pytest.approx(
        expected
    )
    assert arps_rate(1000.0, 0.001, 0.5, INF) == 0.0


def test_zero_qi_still_checks_time():
    with pytest.raises(ValueError, match="days"):
        arps_cumulative(0.0, 0.001, 0.5, NAN)
