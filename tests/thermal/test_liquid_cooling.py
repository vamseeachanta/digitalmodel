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

# Illustrative water inputs; the caller states the properties, the module has no defaults.
CP_WATER = 4180.0  # J/(kg K); water averages about 4179 over 35-45 degC at 0.1 MPa
RHO_WATER = 997.0  # kg/m3; water is 997.05 at 25 degC (995.65 at 30 degC)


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
    # (the plain form dT/ln(dT1/dT2) gives 10.0000000005, off by about 1e-9 K)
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


# --- follow-up to #5926 (after-merge read) ---


def test_lmtd_counterflow_hand_calculation_reversed_ends_numpy_integers():
    # hot 45 -> 38, cold 25 -> 35: dT1 = 45 - 35 = 10, dT2 = 38 - 25 = 13, the
    # 13/10 case with the ends swapped: LMTD = 3 / ln(1.3) = 3 / 0.2623643 = 11.43448
    value = log_mean_temperature_difference(np.int64(45), np.int32(38), np.int64(25), np.int16(35))
    assert value == pytest.approx(11.43448406, rel=1e-9)
    assert isinstance(value, float)


def test_lmtd_one_gap_near_zero_is_the_same_in_both_orders():
    # Review point 1. t = 30 - 2^-48, so the small gap a = 30 - t = 2^-48 = 3.5527e-15 K
    # exactly; the other gap b = 20 K. ln(b / a) = ln 20 + 48 ln 2
    # = 2.9957323 + 33.2710647 = 36.2667969, LMTD = (20 - a) / 36.2667969 = 0.5514686 K,
    # UA = 100000 / 0.5514686 = 181334.0 W/K. Main gave 0.5548827 K and 180218.3 W/K
    # (UA 0.615 % low) when the small gap came first.
    t = math.nextafter(30.0, 0.0)
    a = 30.0 - t
    assert a == 2.0**-48
    small_first = cdu_exchanger(100_000, 30, 25, 5, np.float64(t))  # dT1 = a, dT2 = 20
    large_first = cdu_exchanger(100_000, 30, 5 + a, 5, 10)  # dT1 = 20, dT2 = a
    for duty in (small_first, large_first):
        assert duty.lmtd_k == pytest.approx(0.5514686073007834, rel=1e-12)
        assert duty.ua_w_k == pytest.approx(181333.98470215686, rel=1e-12)


def test_lmtd_subnormal_gap_is_finite_in_both_orders():
    # Gaps 19 K and 2^-1074 K (5e-324, the smallest double): 19 / 2^-1074 overflows.
    # ln ratio = ln 19 + 1074 ln 2 = 2.9444390 + 744.4400719 = 747.3845109,
    # LMTD = 19 / 747.3845109 = 0.02542199 K. Main returned NaN in one order and
    # raised a bare "math domain error" in the other.
    tiny = 5e-324
    large_first = log_mean_temperature_difference(20.0, tiny, 0.0, 1.0)  # 19, tiny
    small_first = log_mean_temperature_difference(tiny, 0.0, -19.0, 0.0)  # tiny, 19
    assert large_first == pytest.approx(0.025421987909685588, rel=1e-12)
    assert small_first == pytest.approx(0.025421987909685588, rel=1e-12)


def test_counterflow_temperature_cross_with_positive_ends_is_accepted():
    # Review point 2. Hot 40 -> 30, cold 25 -> 35: the cold outlet is 5 K above the hot
    # outlet (a temperature cross), yet counterflow ends are 40 - 35 = 5 and 30 - 25 = 5 K,
    # so LMTD = 5 K. Parallel flow has an outlet gap 30 - 35 = -5 K and is refused.
    assert log_mean_temperature_difference(40, 30, 25, 35) == pytest.approx(5.0, rel=1e-15)
    with pytest.raises(ValueError, match="terminal temperature differences must be positive"):
        log_mean_temperature_difference(40, 30, 25, 35, arrangement="parallel")
