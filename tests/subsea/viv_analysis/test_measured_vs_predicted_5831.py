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
