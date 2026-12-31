"""ULS environmental stress of a free span, DNV-RP-F105 (February 2006) Sec. 2.5 (#7298).

Sec. 2.5.8: in-line sigma_E = 0.5 max(S_IL, 0.4 S_CF A_IL/A_CF) + sigma_FM,max;
cross-flow sigma_E = 0.5 S_CF. Sec. 2.5.7: M_E = sigma_E 2 I / (Ds - t).
Sec. 2.5.12: sigma_FM,max = kp kM sigma_s, kp = sqrt(2 ln(fv dT)), dT = 3 h,
kM = 1 + 0.5 (sigma_s / sigma_s,I - 1). Expected values are hand evaluations.
"""
import math

import pytest

from digitalmodel.subsea.pipeline.free_span.span_uls_stress import (
    STORM_DURATION_S,
    cross_flow_environmental_stress,
    direct_wave_max_stress,
    environmental_bending_moment,
    in_line_environmental_stress,
)


def test_storm_duration_is_three_hours():
    assert STORM_DURATION_S == 3 * 3600.0


def test_direct_wave_max_stress_hand_value():
    # fv = 0.5 Hz over 3 h: kp = sqrt(2 ln 5400) = 4.1459; kM = 1 + 0.5 (1.2 - 1) = 1.1
    out = direct_wave_max_stress(vibration_frequency_hz=0.5, stress_std_pa=10e6,
                                 stress_std_no_drag_pa=10e6 / 1.2)
    kp = math.sqrt(2 * math.log(0.5 * 10800))
    assert out["peak_factor"] == pytest.approx(kp, rel=1e-12)
    assert out["peak_factor"] == pytest.approx(4.1459, abs=1e-4)
    assert out["drag_factor"] == pytest.approx(1.1, rel=1e-12)
    assert out["sigma_fm_max_pa"] == pytest.approx(kp * 1.1 * 10e6, rel=1e-12)


def test_drag_damping_can_reduce_the_resonant_response():
    # Linear mode at resonance. Quadrature forcing increases by hypot(100,20)/100
    # while relative-velocity drag doubles the damping from 20 to 40 N s/m.
    ratio = math.hypot(100, 20) / 200
    assert ratio == pytest.approx(0.509902)
    with pytest.raises(ValueError, match="assumes"):
        direct_wave_max_stress(vibration_frequency_hz=1 / (2 * math.pi),
                               stress_std_pa=10e6 * ratio, stress_std_no_drag_pa=10e6)


def test_in_line_takes_the_larger_of_il_and_40pct_cf():
    # S_IL 20 MPa; 0.4 * 60 MPa * (2e9 / 4e9) = 12 MPa -> S_IL governs
    out = in_line_environmental_stress(in_line_stress_range_pa=20e6,
                                       cross_flow_stress_range_pa=60e6,
                                       in_line_unit_amplitude_pa=2e9,
                                       cross_flow_unit_amplitude_pa=4e9,
                                       sigma_fm_max_pa=5e6)
    assert out["sigma_e_pa"] == pytest.approx(0.5 * 20e6 + 5e6)
    assert out["governing"] == "in_line_viv"
    # S_IL 5 MPa: 12 MPa from CF governs
    out = in_line_environmental_stress(in_line_stress_range_pa=5e6,
                                       cross_flow_stress_range_pa=60e6,
                                       in_line_unit_amplitude_pa=2e9,
                                       cross_flow_unit_amplitude_pa=4e9,
                                       sigma_fm_max_pa=0.0)
    assert out["sigma_e_pa"] == pytest.approx(6e6)
    assert out["governing"] == "cross_flow_40pct"


def test_cross_flow_is_half_the_range():
    assert cross_flow_environmental_stress(cross_flow_stress_range_pa=60e6) == 30e6


def test_bending_moment_from_stress():
    ds, t = 0.3239, 0.0159
    i = math.pi / 64 * (ds**4 - (ds - 2 * t) ** 4)
    m = environmental_bending_moment(sigma_e_pa=30e6, steel_od_m=ds, steel_wt_m=t)
    assert m == pytest.approx(30e6 * 2 * i / (ds - t), rel=1e-12)


@pytest.mark.parametrize("kwargs", [
    {"vibration_frequency_hz": 0.0, "stress_std_pa": 1.0, "stress_std_no_drag_pa": 1.0},
    {"vibration_frequency_hz": 1e-5, "stress_std_pa": 1.0, "stress_std_no_drag_pa": 1.0},
    {"vibration_frequency_hz": 0.5, "stress_std_pa": float("nan"), "stress_std_no_drag_pa": 1.0},
    {"vibration_frequency_hz": 0.5, "stress_std_pa": 1.0, "stress_std_no_drag_pa": 2.0},
])
def test_direct_wave_rejects_bad_inputs(kwargs):
    with pytest.raises(ValueError):
        direct_wave_max_stress(**kwargs)


def test_bending_moment_rejects_wall_at_or_over_radius():
    with pytest.raises(ValueError):
        environmental_bending_moment(sigma_e_pa=1e6, steel_od_m=0.3, steel_wt_m=0.15)
