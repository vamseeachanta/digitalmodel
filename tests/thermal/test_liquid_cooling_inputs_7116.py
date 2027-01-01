"""liquid_cooling refuses finite inputs whose results are not finite (#7116, finding F10)."""

from __future__ import annotations

import pytest

from digitalmodel.thermal import liquid_cooling as lc


@pytest.mark.parametrize("call", [
    lambda: lc.coolant_flow(1e308, 20.0, 30.0, 1e-3, 1000.0),          # mass flow inf
    lambda: lc.coolant_flow(1e3, -1e308, 1e308, 4180.0, 1000.0),       # rise inf, flow 0
    lambda: lc.log_mean_temperature_difference(1e308, 0.0, -1e308, -9e307),  # end gap inf
    lambda: lc.cdu_exchanger(1e10, 1e-300, 0.5e-300, 0.0, 0.25e-300),  # UA inf
    lambda: lc.branch_resistance(1.0, 1e-80, 0.02, 1.0),               # r inf
    lambda: lc.branch_resistance(1.0, 1e-100, 0.02, 1.0),              # D^4 underflows to 0
    lambda: lc.parallel_branch_split(1e200, [1e200, 1e200]),           # head loss overflows
    lambda: lc.pump_power(1e200, 1e200, 1000.0, 0.7),                  # power inf
    lambda: lc.parallel_branch_split(1e-30, [1e-300, 1e300]),          # branch flow 0
], ids=["flow", "rise", "lmtd", "ua", "resistance", "underflow", "split", "pump", "zero_branch"])
def test_non_finite_results_are_refused(call):
    with pytest.raises(ValueError, match="finite"):
        call()


def test_ordinary_inputs_unchanged():
    # Hand values: 10 kW at a 10 K rise, cp 4180 J/(kg K): m = 10,000 / 41,800 kg/s.
    flow = lc.coolant_flow(10_000.0, 30.0, 40.0, 4180.0, 1000.0)
    assert flow.mass_flow_kg_s == pytest.approx(10_000.0 / 41_800.0, rel=1e-12)
    # Pump: 1000 x 9.80665 x 0.001 x 10 = 98.0665 W; shaft at eta 0.5 is 196.133 W.
    power = lc.pump_power(0.001, 10.0, 1000.0, 0.5)
    assert power.hydraulic_power_w == pytest.approx(98.0665, rel=1e-12)
    assert power.shaft_power_w == pytest.approx(196.133, rel=1e-12)
