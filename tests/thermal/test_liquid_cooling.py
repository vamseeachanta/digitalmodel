"""Liquid-cooling loop screens: coolant flow from heat load and CDU LMTD/UA (#5826).

Every expected value is worked by hand in the comment beside it.
"""

import math

import numpy as np
import pytest

from digitalmodel.thermal.liquid_cooling import (
    cdu_exchanger,
    coolant_flow,
    log_mean_temperature_difference,
)

# Water near 30 degC; the caller states the properties, the module has no defaults.
CP_WATER = 4180.0  # J/(kg K)
RHO_WATER = 997.0  # kg/m3


def test_coolant_flow_hand_calculation():
    # 100 kW, 35 -> 45 degC: m = 100000 / (4180 * 10) = 2.392344 kg/s
    # V = 2.392344 / 997 = 2.399543e-3 m3/s = 143.97 L/min
    r = coolant_flow(100_000.0, 35.0, 45.0, CP_WATER, RHO_WATER)
    assert r.delta_t_k == pytest.approx(10.0)
    assert r.mass_flow_kg_s == pytest.approx(2.392344, rel=1e-6)
    assert r.volume_flow_m3_s == pytest.approx(2.399543e-3, rel=1e-6)
    assert r.volume_flow_lpm == pytest.approx(143.9726, rel=1e-6)


def test_coolant_flow_accepts_numpy_integers():
    r = coolant_flow(np.int32(100_000), np.int32(35), np.int64(45), np.int32(4180), 997)
    assert r.mass_flow_kg_s == pytest.approx(2.392344, rel=1e-6)
    assert isinstance(r.mass_flow_kg_s, float)


@pytest.mark.parametrize(
    "args",
    [
        (math.nan, 35.0, 45.0, CP_WATER, RHO_WATER),
        (100e3, 35.0, math.inf, CP_WATER, RHO_WATER),
        (100e3, 35.0, 45.0, math.nan, RHO_WATER),
        (100e3, 35.0, 45.0, CP_WATER, 0.0),
        (-1.0, 35.0, 45.0, CP_WATER, RHO_WATER),
        (100e3, 45.0, 45.0, CP_WATER, RHO_WATER),  # zero rise: infinite flow
        (100e3, 45.0, 35.0, CP_WATER, RHO_WATER),  # return colder than supply
        (True, 35.0, 45.0, CP_WATER, RHO_WATER),
        ("100e3", 35.0, 45.0, CP_WATER, RHO_WATER),
    ],
)
def test_coolant_flow_rejects_bad_inputs(args):
    with pytest.raises(ValueError):
        coolant_flow(*args)


def test_lmtd_counterflow_hand_calculation():
    # hot 45 -> 35, cold 25 -> 32, counterflow: dT1 = 45 - 32 = 13, dT2 = 35 - 25 = 10
    # LMTD = 3 / 0.2623643 = 11.43448
    assert log_mean_temperature_difference(45.0, 35.0, 25.0, 32.0) == pytest.approx(
        11.43448, rel=1e-6
    )


def test_lmtd_parallel_flow_hand_calculation():
    # parallel: dT1 = 45 - 25 = 20, dT2 = 35 - 32 = 3; LMTD = 17 / 1.8971200 = 8.960951
    value = log_mean_temperature_difference(45.0, 35.0, 25.0, 32.0, arrangement="parallel")
    assert value == pytest.approx(8.960951, rel=1e-6)


def test_lmtd_equal_end_differences_is_the_difference():
    # counterflow hot 40 -> 30, cold 20 -> 30: both ends 10 K, the 0/0 limit is 10 K
    assert log_mean_temperature_difference(40.0, 30.0, 20.0, 30.0) == pytest.approx(10.0)
    # nearly equal ends must not lose digits: dT1 = 10, dT2 = 10 - 1e-9, LMTD = 10 - 0.5e-9
    # (the plain form dT/ln(dT1/dT2) is off by about 1e-6 K here)
    near = log_mean_temperature_difference(40.0, 30.0 - 1e-9, 20.0, 30.0)
    assert near == pytest.approx(10.0 - 0.5e-9, rel=1e-12)


@pytest.mark.parametrize(
    "temps, arrangement",
    [
        ((40.0, 30.0, 25.0, 42.0), "counterflow"),  # cold leaves hotter than hot enters
        ((40.0, 30.0, 25.0, 35.0), "parallel"),  # parallel: cold out above hot out
        ((40.0, 30.0, 25.0, 30.0), "parallel"),  # zero end difference: infinite area
        ((30.0, 40.0, 20.0, 25.0), "counterflow"),  # hot side heats up
        ((40.0, 30.0, 25.0, 20.0), "counterflow"),  # cold side cools down
        ((40.0, math.nan, 25.0, 30.0), "counterflow"),
        ((40.0, 30.0, 25.0, 30.0), "crossflow"),  # needs an F factor; not covered
    ],
)
def test_lmtd_rejects_impossible_or_uncovered_cases(temps, arrangement):
    with pytest.raises(ValueError):
        log_mean_temperature_difference(*temps, arrangement=arrangement)


def test_cdu_exchanger_ua_and_approach():
    # Q = 100 kW, counterflow LMTD = 11.43448 K: UA = 100000 / 11.43448 = 8745.48 W/K
    # approach = hot out - cold in = 35 - 25 = 10 K
    r = cdu_exchanger(np.int32(100_000), 45.0, 35.0, 25.0, 32.0)
    assert r.lmtd_k == pytest.approx(11.43448, rel=1e-6)
    assert r.ua_w_k == pytest.approx(8745.48, rel=1e-6)
    assert r.approach_k == pytest.approx(10.0)
    assert r.arrangement == "counterflow"


def test_cdu_exchanger_rejects_nan_heat_load():
    with pytest.raises(ValueError):
        cdu_exchanger(math.nan, 45.0, 35.0, 25.0, 32.0)
