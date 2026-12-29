"""Measured against predicted VIV damage for the same current (#5831, step 3b).

Hand case: pinned-pinned tube, D = 0.5 m, L = 50 m, E = 207 000 MPa, first
mode, A/D = 0.4 (A = 0.2 m). Crown stress range
S = 2 E (D/2) A (pi/L)^2 = 81.72 MPa. Locked in at f_n = 0.5 Hz, curve D in
air (log a1 = 12.164, m1 = 3): N = 10^(12.164 - 3 log S) and the predicted
damage per hour is f_n * 3600 / N.
"""

import math

import numpy as np
import pytest

from digitalmodel.subsea.viv_analysis.measured_damage import (
    compare_with_prediction,
    strain_damage_rate,
)
from digitalmodel.subsea.viv_analysis.models import (
    MaterialProperties,
    TubularMember,
    VIVScreeningResult,
)

E_MPA = 207_000.0
D, L, AD, FN = 0.5, 50.0, 0.4, 0.5
S_HAND = 2 * E_MPA * (D / 2) * (AD * D) * (math.pi / L) ** 2  # MPa
N_HAND = 10 ** (12.164 - 3 * math.log10(S_HAND))
RATE_HAND = FN * 3600.0 / N_HAND


def _member():
    return TubularMember(
        name="tube", length=L, outer_diameter=D, wall_thickness=0.02,
        material=MaterialProperties(youngs_modulus=E_MPA, density=7850.0),
    )


def _screen(status="lock-in", fn=FN, mode=1):
    return VIVScreeningResult(
        member_name="tube", natural_frequency=fn, shedding_frequency=fn,
        reduced_velocity=8.0, is_susceptible=status != "safe",
        lock_in_status=status, safety_factor=1.0, recommendation="",
        details={"mode": mode, "current_velocity": 2.0},
    )


def _measured(stress_range, cycles=100, freq=FN, scf=1.0):
    amp = stress_range / 2.0 / E_MPA
    strain = amp * np.array([(-1.0) ** (i + 1) for i in range(2 * cycles + 1)])
    time_s = np.linspace(0.0, cycles / freq, 2 * cycles + 1)
    return strain_damage_rate(strain, time_s, E_MPA, scf=scf)


def test_hand_value_and_equal_record_gives_ratio_one():
    assert S_HAND == pytest.approx(81.72, rel=1e-3)
    out = compare_with_prediction(_measured(S_HAND), _screen(), _member(), viv_amplitude_ratio=AD)
    assert out.predicted_stress_range_mpa == pytest.approx(S_HAND, rel=1e-9)
    assert out.predicted_damage_per_hour == pytest.approx(RATE_HAND, rel=1e-9)
    assert out.measured_damage_per_hour == pytest.approx(RATE_HAND, rel=1e-9)
    assert out.ratio == pytest.approx(1.0, rel=1e-9)
    assert out.current_velocity == 2.0
    assert out.frequency_hz == FN


def test_larger_measured_range_flags_unconservative_prediction():
    out = compare_with_prediction(_measured(2 * S_HAND), _screen(), _member(), viv_amplitude_ratio=AD)
    assert out.ratio == pytest.approx(8.0, rel=1e-9)  # m = 3 on both sides of 2x
    assert "under-predicts" in out.verdict


def test_smaller_measured_range_flags_over_prediction():
    out = compare_with_prediction(_measured(S_HAND / 2), _screen(), _member(), viv_amplitude_ratio=AD)
    assert out.ratio < 1.0
    assert "over-predicts" in out.verdict


def test_scf_of_measured_record_is_applied_to_prediction():
    out = compare_with_prediction(
        _measured(S_HAND, scf=2.0), _screen(), _member(), viv_amplitude_ratio=AD
    )
    assert out.predicted_stress_range_mpa == pytest.approx(2 * S_HAND, rel=1e-9)
    assert out.ratio == pytest.approx(1.0, rel=1e-9)


def test_safe_screen_predicts_no_damage_and_measured_damage_is_flagged():
    out = compare_with_prediction(_measured(S_HAND), _screen("safe"), _member(), viv_amplitude_ratio=AD)
    assert out.predicted_damage_per_hour == 0.0
    assert math.isinf(out.ratio)
    assert "under-predicts" in out.verdict


def test_no_damage_on_either_side_gives_nan_ratio():
    out = compare_with_prediction(_measured(0.0), _screen("safe"), _member(), viv_amplitude_ratio=AD)
    assert math.isnan(out.ratio)
    assert "no damage" in out.verdict


def test_numpy_integer_inputs_match_float():
    a = compare_with_prediction(_measured(S_HAND), _screen(), _member(), viv_amplitude_ratio=0.0)
    b = compare_with_prediction(_measured(S_HAND), _screen(), _member(), viv_amplitude_ratio=np.int32(0))
    assert a.predicted_damage_per_hour == b.predicted_damage_per_hour == 0.0
    c = compare_with_prediction(_measured(S_HAND), _screen(fn=np.int32(1)), _member(), viv_amplitude_ratio=AD)
    assert c.predicted_damage_per_hour == pytest.approx(2 * RATE_HAND, rel=1e-9)


@pytest.mark.parametrize("bad", [float("nan"), -0.1, float("inf"), True, 1 + 0j, [0.4]])
def test_bad_amplitude_ratio_is_refused(bad):
    with pytest.raises(ValueError, match="viv_amplitude_ratio"):
        compare_with_prediction(_measured(S_HAND), _screen(), _member(), viv_amplitude_ratio=bad)


def test_nan_frequency_or_unknown_status_is_refused():
    with pytest.raises(ValueError, match="natural_frequency"):
        compare_with_prediction(_measured(S_HAND), _screen(fn=float("nan")), _member(), viv_amplitude_ratio=AD)
    with pytest.raises(ValueError, match="lock_in_status"):
        compare_with_prediction(_measured(S_HAND), _screen("maybe"), _member(), viv_amplitude_ratio=AD)


# --- Follow-up to #5938 (after-merge read) ---------------------------------


def test_missing_mode_is_refused_not_taken_as_mode_one():
    # Mode 2 at the same frequency: crown range x4, damage x4**3 = 64, so a
    # record at 2 S_HAND (damage x8) is over-predicted by 8 (ratio 0.125).
    m = _measured(2 * S_HAND)
    s = _screen(mode=2)
    out = compare_with_prediction(m, s, _member(), AD)
    assert out.predicted_stress_range_mpa == pytest.approx(4 * S_HAND, rel=1e-9)
    assert out.ratio == pytest.approx(0.125, rel=1e-9)
    del s.details["mode"]
    with pytest.raises(ValueError, match="mode"):
        compare_with_prediction(m, s, _member(), AD)


@pytest.mark.parametrize(
    "bad",
    [
        1.9, 2.0, True, False, np.True_, 0, -1, np.int64(0), float("nan"), None, "1", np.float64(1.0),
        # NumPy 1.26 counts durations as Integral (and np.integer); int() gives the
        # count in the stored unit, so 1 ns and 1000 ps would give modes 1 and 1000.
        np.timedelta64(1, "ns"), np.timedelta64(1000, "ps"), np.timedelta64(2), np.datetime64(2, "ns"),
    ],
)
def test_bad_mode_is_refused_before_conversion(bad):
    with pytest.raises(ValueError, match="mode"):
        compare_with_prediction(_measured(S_HAND), _screen(mode=bad), _member(), AD)


@pytest.mark.parametrize("mode", [np.int32(2), np.int64(2), np.uint8(2), 2])
def test_numpy_integer_mode_is_accepted(mode):
    out = compare_with_prediction(_measured(2 * S_HAND), _screen(mode=mode), _member(), AD)
    assert out.mode == 2 and type(out.mode) is int
    assert out.ratio == pytest.approx(0.125, rel=1e-9)


@pytest.mark.parametrize("bad", [np.nan, np.inf, -np.inf, -1e-6])
def test_invalid_measured_rate_is_refused_not_all_clear(bad):
    m = _measured(S_HAND)
    m.damage_per_hour[0] = bad  # frozen dataclass, mutable array
    with pytest.raises(ValueError, match="damage_per_hour"):
        compare_with_prediction(m, _screen(), _member(), AD)
    with pytest.raises(ValueError, match="damage_per_hour"):
        compare_with_prediction(m, _screen("safe"), _member(), AD)


def test_invalid_rate_in_a_non_governing_row_is_refused():
    m = strain_damage_rate(
        np.vstack([_measured_strain(S_HAND), _measured_strain(S_HAND / 2)]),
        np.linspace(0.0, 200.0, 201), E_MPA,
    )
    assert m.governing_index == 0
    m.damage_per_hour[1] = np.nan
    with pytest.raises(ValueError, match="damage_per_hour"):
        compare_with_prediction(m, _screen(), _member(), AD)


def test_empty_measured_rates_are_refused():
    m = _measured(S_HAND)
    object.__setattr__(m, "damage_per_hour", np.array([]))
    with pytest.raises(ValueError, match="damage_per_hour"):
        compare_with_prediction(m, _screen(), _member(), AD)


def test_missing_strain_channel_is_refused_upstream():
    strain = np.vstack([_measured_strain(S_HAND), np.full(201, np.nan)])
    with pytest.raises(ValueError, match="finite"):
        strain_damage_rate(strain, np.linspace(0.0, 200.0, 201), E_MPA)


def test_integer_measured_rates_are_accepted():
    m = _measured(0.0)
    object.__setattr__(m, "damage_per_hour", np.zeros(1, dtype=np.int64))
    out = compare_with_prediction(m, _screen("safe"), _member(), AD)
    assert math.isnan(out.ratio)
    assert out.verdict == "no damage measured or predicted"


def test_one_cycle_record_at_same_rate_is_equal_not_over_prediction():
    # 1 cycle in 2 s is 1800 cycles/h, the same as 0.5 Hz; only roundoff differs.
    out = compare_with_prediction(_measured(S_HAND, cycles=1), _screen(), _member(), AD)
    assert out.measured_damage_per_hour == pytest.approx(RATE_HAND, rel=1e-12)
    assert out.verdict == "prediction equals measured damage"
    for cycles in (3, 7, 100):
        out = compare_with_prediction(_measured(S_HAND, cycles=cycles), _screen(), _member(), AD)
        assert out.verdict == "prediction equals measured damage"


def test_real_difference_just_beyond_roundoff_is_still_reported():
    # 0.1 % more range: ratio 1.001**3 = 1.003003001, well outside roundoff.
    out = compare_with_prediction(_measured(1.001 * S_HAND), _screen(), _member(), AD)
    assert out.ratio == pytest.approx(1.003003001, rel=1e-9)
    assert "under-predicts" in out.verdict


def _measured_strain(stress_range, cycles=100):
    amp = stress_range / 2.0 / E_MPA
    return amp * np.array([(-1.0) ** (i + 1) for i in range(2 * cycles + 1)])


def test_zero_scf_cannot_erase_prediction():
    from dataclasses import replace

    record = replace(_measured(0), scf=0)
    with pytest.raises(ValueError, match="scf"):
        compare_with_prediction(record, _screen(), _member(), viv_amplitude_ratio=AD)
