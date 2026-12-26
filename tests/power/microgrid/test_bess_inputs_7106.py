"""Input refusals of power/microgrid/bess_controller found by the #7106 review (F11, F12)."""

import math

import pytest

from digitalmodel.power.microgrid.bess_controller import BESSController


@pytest.mark.parametrize(
    "kwargs, match",
    [
        ({"soc": math.nan}, "soc"),
        ({"capacity_kwh": 0.0}, "capacity_kwh"),
        ({"capacity_kwh": math.nan}, "capacity_kwh"),
        ({"max_power_kw": -1.0}, "max_power_kw"),
        ({"max_power_kw": math.inf}, "max_power_kw"),
        ({"soc_min": -0.1, "soc": 0.5}, "soc_min"),
        ({"soc_max": 1.2, "soc": 0.5}, "soc_max"),
    ],
)
def test_constructor_refuses_invalid_numbers(kwargs, match):
    """F11: a NaN SOC passed both range comparisons; zero capacity, negative or
    infinite power and SOC limits outside 0 to 1 were accepted."""
    values = {"capacity_kwh": 100.0, "max_power_kw": 50.0, **kwargs}
    with pytest.raises(ValueError, match=match):
        BESSController(**values)


def test_nan_request_is_refused():
    """F12: NaN failed `requested_kw >= 0`, took the charge branch and
    max(nan, -50.0) returned a NaN setpoint."""
    ctrl = BESSController(capacity_kwh=100.0, max_power_kw=50.0)
    with pytest.raises(ValueError, match="requested_kw"):
        ctrl.compute_power_setpoint(math.nan)


@pytest.mark.parametrize(
    "power_kw, dt_hours", [(math.nan, 1.0), (10.0, math.nan), (10.0, -1.0)]
)
def test_update_soc_refuses_invalid_step(power_kw, dt_hours):
    """F12: a NaN step left SOC at soc_max (min(0.9, nan) is 0.9) and a
    negative time step ran the battery backwards."""
    ctrl = BESSController(capacity_kwh=100.0, max_power_kw=50.0)
    with pytest.raises(ValueError):
        ctrl.update_soc(power_kw, dt_hours)
    assert ctrl.soc == 0.5
