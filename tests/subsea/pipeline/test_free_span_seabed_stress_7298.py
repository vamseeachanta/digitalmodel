"""Single span on seabed: C3 sag term and unit stress amplitude with Leff (#7298).

DNV-RP-F105 (February 2006), Table 6-1 (p. 33), column "single span on seabed"
(https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2006-02/RP-F105.pdf, read
1 Jan 2027, sha256 a8cdad63...e0adcf9e):
    C3 = 0.4 (note 1: C3 = 0 is normally assumed for in-line if the steady
    current is not accounted for; Sec. 6.7.2: delta is normally ignored in-line)
    C4 = 14.1 (L/Leff)^2 at the shoulder, 8.6 at mid-span
Sec. 6.7.5 (p. 33): A = C4 (1 + CSF) D (Ds - t) E / Leff^2.

Hand case (test_free_span_seabed_frequency_7298.py): bare pipe OD 0.3239 m,
WT 0.0159 m, E 207 GPa, L 20 m; Leff CF 25.01694 m, Leff IL 25.61106 m.
    D (Ds - t) E = 0.3239 x 0.3080 x 207e9 = 2.065086e10 N/m
    CF mid-span  8.6 x 2.065086e10 / 25.01694^2                 = 283.767 MPa
    CF shoulder 14.1 x (20/25.01694)^2 x 2.065086e10 / 25.01694^2 = 297.354 MPa
    IL mid-span  8.6 x 2.065086e10 / 25.61106^2                 = 270.754 MPa
    IL shoulder 14.1 x (20/25.61106)^2 x 2.065086e10 / 25.61106^2 = 270.708 MPa
The shoulder governs cross-flow and mid-span governs in-line.
Sag 0.05 m: f_CF = 2.443316 x sqrt(1 + 0.4 (0.05/0.3239)^2) = 2.454933 Hz.
"""
import math

import pytest

from digitalmodel.subsea.pipeline.free_span.span_cases import (
    expand_cases,
    seabed_span_allowable_for_case,
    seabed_span_frequency_for_case,
    seabed_span_stress_for_case,
    soil_stiffness_for_case,
    with_soil_stiffness,
)

OD, WT, L = 0.3239, 0.0159, 20.0


def _case(pipe=None, **overrides):
    case = expand_cases(pipes=[{"name": "p1", "od_m": OD, "wt_m": WT, **(pipe or {})}],
                        span_lengths_m=[L], gaps_m=[0.5], current_velocities_ms=[0.5],
                        water_depth_m=100.0, content_density_kgm3=0.0)[0]
    case = with_soil_stiffness(case, soil_stiffness_for_case(
        case, soil="clay", soil_class="firm", drainage="undrained"))
    for section, values in overrides.items():
        case = {**case, section: {**case[section], **values}}
    return case


def test_table_6_1_seabed_c3_and_c4_are_the_printed_values():
    from digitalmodel.subsea.pipeline.free_span import span_cases
    assert span_cases.SEABED_SPAN_C3 == 0.4
    assert span_cases.SEABED_SPAN_C4_SHOULDER == 14.1
    assert span_cases.SEABED_SPAN_C4_MID_SPAN == 8.6


def test_sag_enters_cross_flow_frequency_with_c3():
    out = seabed_span_frequency_for_case(_case(geometry={"sag_m": 0.05}))
    assert out["c3"] == 0.4
    assert out["cross_flow"]["fn_hz"] == pytest.approx(2.454933, rel=1e-6)
    # In-line ignores delta (Sec. 6.7.2 and Table 6-1 note 1).
    assert out["in_line"]["fn_hz"] == pytest.approx(2.331272, rel=1e-6)
    assert out["sag_m"] == 0.05


def test_sag_with_compression_adds_inside_one_root():
    base = seabed_span_frequency_for_case(_case())
    s_eff = -0.5 * base["cross_flow"]["critical_buckling_load_n"]
    out = seabed_span_frequency_for_case(
        _case(geometry={"sag_m": 0.1}, load_case={"effective_axial_force_n": s_eff}))
    factor = math.sqrt(1.0 - 0.5 + 0.4 * (0.1 / OD) ** 2)
    assert out["cross_flow"]["fn_hz"] == pytest.approx(
        base["cross_flow"]["fn_hz"] * factor, rel=1e-12)


def test_allowable_span_still_refuses_sag():
    # delta changes with L (Sec. 6.7.7), so a fixed case sag cannot be carried
    # through the length search.
    with pytest.raises(ValueError, match="sag"):
        seabed_span_allowable_for_case(_case(geometry={"sag_m": 0.05}))


def test_hand_unit_stress_amplitudes():
    out = seabed_span_stress_for_case(_case())
    cf, il = out["cross_flow"], out["in_line"]
    assert cf["leff_m"] == pytest.approx(25.01694, rel=1e-6)
    assert cf["mid_span_mpa"] == pytest.approx(283.767, abs=1e-3)
    assert cf["shoulder_mpa"] == pytest.approx(297.354, abs=1e-3)
    assert cf["unit_stress_amplitude_mpa"] == cf["shoulder_mpa"]
    assert cf["governing_location"] == "shoulder"
    assert il["mid_span_mpa"] == pytest.approx(270.754, abs=1e-3)
    assert il["shoulder_mpa"] == pytest.approx(270.708, abs=1e-3)
    assert il["unit_stress_amplitude_mpa"] == il["mid_span_mpa"]
    assert il["governing_location"] == "mid_span"
    assert out["status"] == "incomplete"
    assert "Sec. 6.7.5" in out["source"] and "Table 6-1" in out["source"]


def test_unit_stress_uses_coated_d_steel_ds_and_csf():
    case = _case(
        pipe={"coatings": [{"name": "concrete", "thickness_m": 0.025, "density_kgm3": 2400.0}]},
        geometry={"concrete_stiffness_factor": 0.25})
    freq = seabed_span_frequency_for_case(case)
    out = seabed_span_stress_for_case(case)
    coated = OD + 2 * 0.025
    for direction in ("cross_flow", "in_line"):
        le = freq[direction]["leff_m"]
        mid = 8.6 * 1.25 * coated * (OD - WT) * 207e9 / le**2 / 1e6
        assert out[direction]["mid_span_mpa"] == pytest.approx(mid, rel=1e-12)
        assert out[direction]["shoulder_mpa"] == pytest.approx(
            mid * 14.1 / 8.6 * (L / le) ** 2, rel=1e-12)
