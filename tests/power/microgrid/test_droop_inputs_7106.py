"""Issue #7106 (power module report): droop control refuses inputs it cannot honour.

Before the fix a NaN load returned 0 kW served with 0 kW unserved; a
non-isochronous generator with 0 % droop carried nothing, so a 1500 kW load on
two 1000 kW machines served 1000 kW and reported 0 kW unserved; a NaN target
split returned a 10 % droop and splits summing to 0.6 were accepted.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.power.microgrid.droop_control import (
    AVRDroop,
    Generator,
    GovernorDroop,
    parallel_load_sharing,
    power_at_frequency,
    reactive_at_voltage,
    recommend_droop_settings,
)


def gen(gen_id, rated_kw, droop, iso=False):
    return Generator(gen_id, GovernorDroop(rated_kw, droop), AVRDroop(0.6 * rated_kw, 4.0), iso)


def test_unsigned_readings_above_nominal_clip_to_zero():
    # Steady droop (2f, 2g) gives negative power before clipping.
    gov = GovernorDroop(1000, 4, np.uint16(60))
    avr = AVRDroop(600, 4, np.uint16(480))
    assert power_at_frequency(gov, np.uint16(61)) == 0
    assert reactive_at_voltage(avr, np.uint16(485)) == 0


def test_saturated_unit_leaves_small_residual_demand():
    row = parallel_load_sharing([gen("A", 10, 1), gen("B", 1, 5)], 10.3)
    # A saturates at 59.4 Hz. B carries 0.3 kW at 60 - 3 * 0.3 Hz.
    a, b = row["gen_outputs"]
    assert a["power_kw"] == 10
    assert b["power_kw"] == pytest.approx(0.3, rel=0.001)
    assert row["frequency_hz"] == pytest.approx(59.1, abs=0.0009)


@pytest.mark.parametrize("load", [10.2, 10.200001, 10.207])
def test_residual_tolerance_at_saturation_transition(load):
    # Steady droop (2f): A reaches 10 kW after a 0.84 Hz drop. B then
    # supplies 0.84 / 4.2 = 0.2 kW and takes all subsequent load increases.
    row = parallel_load_sharing([gen("A", 10, 1.4), gen("B", 1, 7)], load)
    a, b = row["gen_outputs"]
    residual = load - 10
    tolerance = 0.001 * residual
    assert a["power_kw"] == 10
    assert b["power_kw"] == pytest.approx(residual, abs=tolerance)
    assert row["frequency_hz"] == pytest.approx(60 - 4.2 * residual, abs=4.2 * tolerance)
    assert row["unserved_kw"] == 0


def test_saturation_transition_with_integer_settings_and_offset():
    # Both no-load speeds shift by 1 Hz. At 61 - 60 * 0.01 = 60.4 Hz,
    # A is saturated and B produces 0.6 / 3 = 0.2 kW.
    a = gen("A", np.int32(10), np.int32(1))
    b = gen("B", np.int32(1), np.int32(5))
    a.governor.no_load_freq_hz = b.governor.no_load_freq_hz = np.int32(61)
    row = parallel_load_sharing([b, a], 10.2, np.int32(60))
    assert row["frequency_hz"] == pytest.approx(60.4, abs=1e-12)
    assert row["gen_outputs"][1]["power_kw"] == 10


def test_residual_balance_survives_rounding_at_large_ratings():
    # Synthetic precision check. Adding B to A rounds in steps of 1/64 kW,
    # larger than the 0.00025 kW tolerance on B's quarter-kW residual.
    row = parallel_load_sharing([gen("A", 1e14, 1.4), gen("B", 1, 7)], 1e14 + 0.25)
    assert row["gen_outputs"][1]["power_kw"] == pytest.approx(0.25, abs=0.00025)


def test_load_sharing_rechecks_durations_in_generator_records():
    duration = np.timedelta64(1, "ns")
    unit = gen("a", 10, 5)
    for record, fields in (
        (unit.governor, ("droop_percent", "rated_power_kw", "nominal_freq_hz", "no_load_freq_hz")),
        (unit.avr, ("droop_percent", "rated_reactive_kvar", "nominal_voltage_v")),
    ):
        for field in fields:
            original = getattr(record, field)
            setattr(record, field, duration)
            with pytest.raises(ValueError, match=field):
                parallel_load_sharing([unit], 0)
            setattr(record, field, original)


def test_load_sharing_rechecks_mutated_avr():
    a, b = gen("A", 1000, 4), gen("B", 500, 5)
    a.avr.nominal_voltage_v = math.nan
    with pytest.raises(ValueError, match="nominal_voltage_v"):
        parallel_load_sharing([a, b], 900)


@pytest.mark.parametrize("load", [math.nan, math.inf])
def test_load_sharing_refuses_non_finite_load(load):
    with pytest.raises(ValueError, match="total_load_kw"):
        parallel_load_sharing([gen("a", 1000, 5), gen("b", 1000, 5)], load)


@pytest.mark.parametrize("f_nom", [math.nan, 0.0, -60.0])
def test_load_sharing_refuses_bad_nominal_frequency(f_nom):
    with pytest.raises(ValueError, match="nominal_freq_hz"):
        parallel_load_sharing([gen("a", 1000, 5)], 500.0, nominal_freq_hz=f_nom)


def test_load_sharing_refuses_zero_droop_without_isochronous_flag():
    with pytest.raises(ValueError, match="droop"):
        parallel_load_sharing([gen("a", 1000, 0.0), gen("b", 1000, 5)], 1500.0)


def test_served_plus_unserved_equals_load():
    r = parallel_load_sharing([gen("a", 1000, 4), gen("b", 500, 5)], 1800.0)
    served = sum(o["power_kw"] for o in r["gen_outputs"])
    assert served + r["unserved_kw"] == pytest.approx(1800.0, abs=0.01)


@pytest.mark.parametrize("splits", [[math.nan, 0.5], [0.3, 0.3], [0.5, math.inf]])
def test_recommend_refuses_bad_splits(splits):
    with pytest.raises(ValueError, match="target_splits"):
        recommend_droop_settings([gen("a", 1000, 5), gen("b", 1000, 5)], splits)


@pytest.mark.parametrize("bad", [None, True, False, "1", "", [], 10**400, np.timedelta64(1, "ns")])
def test_non_numeric_arguments_are_named(bad):
    a = gen("a", 1000, 5)
    with pytest.raises(ValueError, match="total_load_kw"):
        parallel_load_sharing([a], bad)
    with pytest.raises(ValueError, match="nominal_freq_hz"):
        parallel_load_sharing([a], 100, bad)
    with pytest.raises(ValueError, match="target_splits"):
        recommend_droop_settings([a], [bad])
    with pytest.raises(ValueError, match="frequency_hz"):
        power_at_frequency(a.governor, bad)
    with pytest.raises(ValueError, match="voltage_v"):
        reactive_at_voltage(a.avr, bad)


@pytest.mark.parametrize("bad", [None, True, "", [], [None]])
def test_invalid_collections_even_at_zero_load(bad):
    with pytest.raises(ValueError, match="generators"):
        parallel_load_sharing(bad, 0)
    with pytest.raises(ValueError, match="generators"):
        recommend_droop_settings(bad, [])
    with pytest.raises(ValueError, match="target_splits"):
        recommend_droop_settings([gen("a", 1000, 5)], bad)


def test_refuse_negative_load():
    with pytest.raises(ValueError, match="total_load_kw"):
        parallel_load_sharing([gen("a", 500, 5)], -1)


@pytest.mark.parametrize("iso", [False, True])
def test_refuse_inconsistent_frequency_bases(iso):
    a = gen("a", 1000, 5)
    b = gen("b", 500, 5, iso)
    b.governor.nominal_freq_hz = 50
    with pytest.raises(ValueError, match="nominal_freq_hz"):
        parallel_load_sharing([a, b], 300, 50)
    with pytest.raises(ValueError, match="nominal_freq_hz"):
        recommend_droop_settings([a, b], [0.5, 0.5])


def test_generator_records_checked_before_dispatch():
    a = gen("a", 1000, 5)
    with pytest.raises(ValueError, match="gen_id"):
        parallel_load_sharing([a, a], 100)
    with pytest.raises(ValueError, match="is_isochronous"):
        parallel_load_sharing([gen("a", 1000, 0, "False")], 100)
    a.is_isochronous = True
    a.governor.rated_power_kw = math.nan
    with pytest.raises(ValueError, match="rated_power_kw"):
        parallel_load_sharing([a], 100)
    with pytest.raises(ValueError, match="rated_power_kw"):
        recommend_droop_settings([a], [1])


def test_isochronous_output_is_independent_of_droop():
    with pytest.raises(ValueError, match="isochronous"):
        recommend_droop_settings([gen("a", 1000, 0, True), gen("b", 500, 5)], [0.5, 0.5])


@pytest.mark.parametrize("splits", [[0.9999, 0.0001], [0.49, 0.49, 0.02], [1.0, 5e-324]])
def test_refuse_unattainable_split_instead_of_clipping(splits):
    units = [gen(str(i), 1000, 5) for i in range(len(splits))]
    with pytest.raises(ValueError, match="target_splits"):
        recommend_droop_settings(units, splits)


def test_recommendation_limits_and_large_equal_ratings():
    # d_i = 5 n (P_i/s_i) / sum(P_j/s_j), before saturation.
    a, b, c = [gen(i, 1e308, 5) for i in "abc"]
    assert recommend_droop_settings([a, b], [0.5, 0.5]) == pytest.approx([5, 5])
    assert recommend_droop_settings([a, b], [0.999, 0.001]) == pytest.approx([0.01, 9.99])
    assert recommend_droop_settings([a, b, c], [4 / 9, 4 / 9, 1 / 9]) == pytest.approx([2.5, 2.5, 10])


def test_small_load_and_unresolvable_frequency():
    a = gen("a", 1000, 10)
    # Single unsaturated unit supplies all of the load.
    row = parallel_load_sharing([a], 0.001)
    assert row["gen_outputs"][0]["power_kw"] == pytest.approx(0.001, rel=0.01)
    a.governor.droop_percent = 1e-16
    with pytest.raises(ValueError, match="converge"):
        parallel_load_sharing([a], 500)


def test_large_powers_stay_finite():
    a = gen("a", 1e308, 10, True)
    assert parallel_load_sharing([a], 5e307)["gen_outputs"][0]["power_kw"] == 5e307
    # Half of the full 6 Hz or 19.2 V drop gives half of the rating.
    assert power_at_frequency(a.governor, 57) == pytest.approx(5e307)
    assert reactive_at_voltage(a.avr, 470.4) == pytest.approx(3e307)
    with pytest.raises(ValueError, match="capacity"):
        parallel_load_sharing([a, gen("b", 1e308, 0, True)], 100)


def test_unequal_ratings_at_exact_lower_limit():
    # Equal shares require the ratio 1:999. Their settings sum to 10 %.
    units = [gen("a", 1, 5), gen("b", 999, 5)]
    assert recommend_droop_settings(units, [0.5, 0.5]) == [0.01, 9.99]


@pytest.mark.parametrize("bad", [math.nan, None, True, "", [], 0, -1, 1e308])
def test_curve_settings_require_records(bad):
    with pytest.raises(ValueError, match="governor"):
        power_at_frequency(bad, 60)
    with pytest.raises(ValueError, match="avr"):
        reactive_at_voltage(bad, 480)
