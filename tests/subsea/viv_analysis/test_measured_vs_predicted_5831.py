"""Measured against predicted VIV damage per hour (issue #5831, step 3b).

The prediction is the sine-mode stress range at the curvature antinode,
S = 2 E (D/2) A (n pi / L)^2, times the SCF used for the measured record,
cycled at the VIV frequency for one hour on the same in-air DNV-RP-C203 (2011)
Table 2-1 curve. Curve D: log a1 = 12.164, m1 = 3 for N <= 1e7.
"""

import math

import numpy as np
import pytest

from digitalmodel.subsea.viv_analysis.measured_damage import (
    compare_with_prediction,
    strain_damage_rate,
)
from digitalmodel.subsea.viv_analysis.models import MaterialProperties, TubularMember

E_MPA = 207_000.0
L_M, D_M = 10.0, 0.2
N_D_100 = 10 ** (12.164 - 3 * math.log10(100.0))  # 1.459e6 cycles
# A/D giving a 100 MPa range in mode 1: A = 100e6 / (2 E (D/2) (pi/L)^2).
AD_100 = 100e6 / (2 * E_MPA * 1e6 * (D_M / 2) * (math.pi / L_M) ** 2) / D_M  # 1.2237


def _member():
    return TubularMember("synthetic", L_M, D_M, 0.02, MaterialProperties(E_MPA, 7850.0))


def _measured(stress_range=100.0, cycles=100, scf=1.0):
    """``cycles`` full cycles of ``stress_range`` (after SCF) at 1 Hz."""
    amp = stress_range / 2.0 / E_MPA / scf
    strain = amp * np.array([(-1.0) ** (i + 1) for i in range(2 * cycles + 1)])
    time_s = np.linspace(0.0, float(cycles), 2 * cycles + 1)
    return strain_damage_rate(strain, time_s, E_MPA, scf=scf)


def test_prediction_by_hand_matches_measured_at_same_range_and_frequency():
    out = compare_with_prediction(_measured(), _member(), viv_amplitude_ratio=AD_100, viv_frequency_hz=1.0)
    assert out.predicted_stress_range_mpa == pytest.approx(100.0, rel=1e-12)
    # 3600 cycles per hour of 100 MPa on curve D.
    assert out.predicted_damage_per_hour == pytest.approx(3600.0 / N_D_100, rel=1e-9)
    assert out.predicted_damage_per_hour == pytest.approx(2.4678e-3, rel=1e-4)
    assert out.measured_damage_per_hour == pytest.approx(out.predicted_damage_per_hour, rel=1e-9)
    assert out.ratio == pytest.approx(1.0, rel=1e-9)
    assert out.log10_ratio == pytest.approx(0.0, abs=1e-9)
    assert out.row == 0 and out.sn_curve == "DNV-D"


def test_half_amplitude_prediction_is_eight_times_lower():
    out = compare_with_prediction(_measured(), _member(), viv_amplitude_ratio=AD_100 / 2, viv_frequency_hz=1.0)
    # 50 MPa x 3600 = 1.8e5 cycles: N = 10^(12.164 - 3 log 50) = 1.167e7 > 1e7,
    # so the second branch applies: log a2 = 15.606, m2 = 5.
    n_50 = 10 ** (15.606 - 5 * math.log10(50.0))
    assert out.predicted_damage_per_hour == pytest.approx(3600.0 / n_50, rel=1e-9)
    assert out.ratio == pytest.approx(n_50 / N_D_100, rel=1e-9)  # 8.853


def test_scf_of_the_measured_record_is_applied_to_the_prediction_once():
    measured = _measured(scf=2.0)  # 100 MPa after SCF 2
    out = compare_with_prediction(measured, _member(), viv_amplitude_ratio=AD_100 / 2, viv_frequency_hz=1.0)
    assert out.predicted_stress_range_mpa == pytest.approx(100.0, rel=1e-12)
    assert out.ratio == pytest.approx(1.0, rel=1e-9)


def test_frequency_scales_prediction_linearly_and_numpy_ints_accepted():
    base = compare_with_prediction(_measured(), _member(), viv_amplitude_ratio=AD_100, viv_frequency_hz=1.0)
    out = compare_with_prediction(_measured(), _member(), viv_amplitude_ratio=AD_100,
                                  viv_frequency_hz=np.int32(2), mode=np.int64(1), row=np.int32(0))
    assert out.predicted_damage_per_hour == pytest.approx(2 * base.predicted_damage_per_hour, rel=1e-12)
    assert out.ratio == pytest.approx(0.5, rel=1e-9)


def test_zero_on_either_side():
    quiet = strain_damage_rate(np.zeros(5), np.arange(5.0), E_MPA)
    both = compare_with_prediction(quiet, _member(), viv_amplitude_ratio=0.0, viv_frequency_hz=1.0)
    assert both.ratio == 1.0 and both.log10_ratio == 0.0
    over = compare_with_prediction(_measured(), _member(), viv_amplitude_ratio=0.0, viv_frequency_hz=1.0)
    assert math.isinf(over.ratio) and math.isinf(over.log10_ratio)
    under = compare_with_prediction(quiet, _member(), viv_amplitude_ratio=AD_100, viv_frequency_hz=1.0)
    assert under.ratio == 0.0 and under.log10_ratio == -math.inf


def test_row_selects_a_position_and_defaults_to_governing():
    strain = np.array([(-1.0) ** (i + 1) for i in range(201)]) * 50.0 / E_MPA
    measured = strain_damage_rate(np.vstack([0.5 * strain, strain]), np.linspace(0.0, 100.0, 201), E_MPA)
    out = compare_with_prediction(measured, _member(), viv_amplitude_ratio=AD_100, viv_frequency_hz=1.0)
    assert out.row == 1 and out.ratio == pytest.approx(1.0, rel=1e-9)
    first = compare_with_prediction(measured, _member(), viv_amplitude_ratio=AD_100, viv_frequency_hz=1.0, row=0)
    assert first.measured_damage_per_hour == pytest.approx(measured.damage_per_hour[0])


@pytest.mark.parametrize("kwargs", [
    dict(viv_amplitude_ratio=float("nan"), viv_frequency_hz=1.0),
    dict(viv_amplitude_ratio=-0.1, viv_frequency_hz=1.0),
    dict(viv_amplitude_ratio=0.5, viv_frequency_hz=float("nan")),
    dict(viv_amplitude_ratio=0.5, viv_frequency_hz=-1.0),
    dict(viv_amplitude_ratio=0.5, viv_frequency_hz=1j),
    dict(viv_amplitude_ratio=[0.5], viv_frequency_hz=1.0),
    dict(viv_amplitude_ratio=True, viv_frequency_hz=1.0),
    dict(viv_amplitude_ratio=0.5, viv_frequency_hz=1.0, row=2),
    dict(viv_amplitude_ratio=0.5, viv_frequency_hz=1.0, row=-1),
    dict(viv_amplitude_ratio=0.5, viv_frequency_hz=1.0, row=0.0),
])
def test_bad_inputs_are_refused(kwargs):
    with pytest.raises(ValueError):
        compare_with_prediction(_measured(), _member(), **kwargs)


def test_measured_must_be_a_measured_damage_result():
    with pytest.raises(TypeError):
        compare_with_prediction({"damage_per_hour": [1.0]}, _member(), viv_amplitude_ratio=0.5, viv_frequency_hz=1.0)
