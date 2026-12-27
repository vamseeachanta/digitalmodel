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


@pytest.mark.parametrize(
    "power_kw, dt_hours, soc_after, delivered_kwh",
    [
        # 50 kW for 2 h asks 100 kWh; only (0.50 - 0.10) x 100 = 40 kWh lie above soc_min.
        (50.0, 2.0, 0.10, 40.0),
        # -50 kW for 2 h asks 100 kWh of charge; only (0.90 - 0.50) x 100 = 40 kWh fit.
        (-50.0, 2.0, 0.90, -40.0),
        # Within the limits nothing is clamped: 50 kW x 0.5 h = 25 kWh.
        (50.0, 0.5, 0.25, 25.0),
        # A zero step delivers nothing and leaves SOC unchanged.
        (50.0, 0.0, 0.50, 0.0),
    ],
)
def test_update_soc_returns_the_energy_delivered(power_kw, dt_hours, soc_after, delivered_kwh):
    """F13: update_soc clamped SOC and returned nothing, so the energy beyond
    soc_min or soc_max was lost without a report. It now returns the energy
    actually delivered (kWh, + discharge); the caller compares it with
    power_kw x dt_hours."""
    ctrl = BESSController(capacity_kwh=100.0, max_power_kw=50.0, soc=0.5,
                          soc_min=0.10, soc_max=0.90)
    delivered = ctrl.update_soc(power_kw, dt_hours)
    assert ctrl.soc == pytest.approx(soc_after, abs=1e-12)
    assert delivered == pytest.approx(delivered_kwh, abs=1e-9)
