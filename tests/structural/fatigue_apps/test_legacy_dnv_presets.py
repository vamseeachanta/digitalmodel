"""Issue #4265 item 3: legacy DNV presets read the shared C203 tables.

Comparator: hand calculation from DNV-RP-C203 (October 2011) Table 2-1 (air)
and Table 2-2 (seawater with cathodic protection) as held in
``digitalmodel.fatigue.c203_sn_tables``: N = 10**(log a - m log10 S), S in MPa,
with the first branch above the knee (1e7 cycles in air, 1e6 with CP) and
m2 = 5 below it, no cut-off (2011 section 2.4). Both branches must meet at the
knee within 0.001 in log10 N.
"""

from math import log10

import pytest

from digitalmodel.fatigue import c203_sn_tables as c203
from digitalmodel.structural.fatigue_apps.fatigue_damage import SNCurve
from digitalmodel.structural.fatigue_apps.fatigue_damage_calculator import (
    FatigueDamageCalculator,
)


def hand_life(curve_class, environment, stress_mpa):
    p = c203.BILINEAR[curve_class]
    log_a1 = p.log_a1_air if environment == "air" else p.log_a1_cp
    knee = c203.N_KNEE_AIR if environment == "air" else c203.N_KNEE_SEAWATER_CP
    first = 10 ** (log_a1 - p.m1 * log10(stress_mpa))
    return first if first <= knee else 10 ** (p.log_a2 - p.m2 * log10(stress_mpa))


@pytest.mark.parametrize(("preset", "curve_class"), [("DNV_C_in_air", "C"), ("DNV_D_in_air", "D")])
@pytest.mark.parametrize("stress_mpa", [150.0, 100.0, 60.0, 40.0, 20.0])
def test_fatigue_damage_preset_matches_table_2_1(preset, curve_class, stress_mpa):
    life = SNCurve(preset).calculate_cycles_to_failure(stress_mpa)
    assert life == pytest.approx(hand_life(curve_class, "air", stress_mpa), rel=1e-9)


@pytest.mark.parametrize("preset", ["DNV_C_in_air", "DNV_D_in_air"])
def test_fatigue_damage_preset_branches_meet_at_knee(preset):
    p = SNCurve(preset).parameters
    log_n_knee = log10(p["threshold_cycles"])
    log_s_knee = (p["log_a1"] - log_n_knee) / p["m1"]
    assert abs(p["log_a2"] - p["m2"] * log_s_knee - log_n_knee) <= 0.001


@pytest.mark.parametrize(
    ("preset", "curve_class", "environment"),
    [("DNV_C_SEAWATER", "C", "cp"), ("DNV_D_AIR", "D", "air")],
)
@pytest.mark.parametrize("stress_mpa", [200.0, 120.0, 100.0, 60.0, 30.0])
def test_calculator_preset_matches_tables(preset, curve_class, environment, stress_mpa):
    calculator = FatigueDamageCalculator(FatigueDamageCalculator.CURVES[preset])
    assert calculator.cycles_to_failure(stress_mpa) == pytest.approx(
        hand_life(curve_class, environment, stress_mpa), rel=1e-9
    )


def test_calculator_c_seawater_knee_is_tabulated():
    curve = FatigueDamageCalculator.CURVES["DNV_C_SEAWATER"]
    assert curve.transition_cycles == pytest.approx(c203.N_KNEE_SEAWATER_CP, rel=0.0024)
