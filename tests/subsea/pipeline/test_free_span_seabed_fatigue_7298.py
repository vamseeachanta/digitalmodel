"""Fatigue screen of a single span on the seabed with Leff (#7298).

DNV-RP-F105 (February 2006), read from the public PDF
(https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2006-02/RP-F105.pdf):

- Sec. 6.7.2 with Table 6-1 (p. 32-33), single span on seabed: fn with Leff
  (``seabed_span_frequency_for_case``).
- Sec. 6.7.5 with Table 6-1 (p. 33): unit stress amplitude with Leff, C4 =
  14.1 (L/Leff)^2 at the shoulder and 8.6 at mid-span
  (``seabed_span_stress_for_case``).
- Sec. 4.3.3 and 4.4.3: S = 2 A (A/D) psi gamma_s, with psi = 1 as in the
  existing screen.
- Table 2-3 and Sec. 2.6.2: gamma_f divides fn where the response is read;
  the cycle rate is the unfactored fn.

Hand case of test_free_span_seabed_stress_7298.py: bare pipe OD 0.3239 m,
WT 0.0159 m, L 20 m, firm undrained clay. The current is raised to 2.0 m/s so
that both directions respond; pipe, span, current and S-N class are assumed
caller inputs.
"""
import pytest

from digitalmodel.subsea.pipeline.free_span import FreespanVIVFatigue
from digitalmodel.subsea.pipeline.free_span.span_cases import (
    _span_input,
    expand_cases,
    fatigue_screen_case,
    seabed_span_fatigue_screen_case,
    seabed_span_frequency_for_case,
    seabed_span_stress_for_case,
    soil_stiffness_for_case,
    submerged_weight_n_per_m,
    with_soil_stiffness,
)
from digitalmodel.subsea.pipeline.free_span.span_fatigue_damage import SpanFatigueDamage

OD, WT, L, UC = 0.3239, 0.0159, 20.0, 2.0


def _case(current=UC, **overrides):
    case = expand_cases(pipes=[{"name": "p1", "od_m": OD, "wt_m": WT}],
                        span_lengths_m=[L], gaps_m=[0.5], current_velocities_ms=[current],
                        water_depth_m=100.0, content_density_kgm3=0.0)[0]
    case = with_soil_stiffness(case, soil_stiffness_for_case(
        case, soil="clay", soil_class="firm", drainage="undrained"))
    for section, values in overrides.items():
        case = {**case, section: {**case[section], **values}}
    return case


def _screen(case, span_type="well_defined", years=20.0):
    return seabed_span_fatigue_screen_case(case, span_type=span_type, exposure_years=years,
                                           sn_curve_class="F", sn_environment="seawater_cp")


def test_frequencies_are_the_leff_seabed_values():
    case = _case()
    out = _screen(case)
    freq = seabed_span_frequency_for_case(case)
    assert out["fn_CF_hz"] == freq["fn_CF_hz"]
    assert out["fn_IL_hz"] == freq["fn_IL_hz"]
    assert out["leff_CF_m"] == pytest.approx(25.01694, rel=1e-6)
    assert out["leff_IL_m"] == pytest.approx(25.61106, rel=1e-6)
    assert out["boundary_condition"] == "single span on seabed"


def test_design_reduced_velocity_uses_seabed_fn_times_gamma_f():
    case = _case()
    out = _screen(case)
    freq = seabed_span_frequency_for_case(case)
    assert out["design_reduced_velocity_CF"] == pytest.approx(
        UC / (freq["fn_CF_hz"] * OD) * 1.1, rel=1e-12)
    assert out["design_reduced_velocity_IL"] == pytest.approx(
        UC / (freq["fn_IL_hz"] * OD) * 1.1, rel=1e-12)


def test_stress_range_is_twice_the_table_6_1_amplitude_times_a_over_d():
    case = _case()
    out = _screen(case)
    unit = seabed_span_stress_for_case(case)
    assert out["cf_A_over_D"] > 0.0 and out["il_A_over_D"] > 0.0
    # Cross-flow: shoulder 297.354 MPa governs; in-line: mid-span 270.754 MPa.
    assert out["cf_unit_stress_amplitude_mpa"] == pytest.approx(297.354, abs=1e-3)
    assert out["il_unit_stress_amplitude_mpa"] == pytest.approx(270.754, abs=1e-3)
    assert out["cf_governing_location"] == "shoulder"
    assert out["il_governing_location"] == "mid_span"
    inp = _span_input(case)
    # gamma_s 1.3 of Table 2-2 (all safety classes, data/free_span), SCF 1.
    assert inp.gamma_s == 1.3 and inp.stress_concentration_factor == 1.0
    assert out["cf_stress_range_mpa"] == pytest.approx(
        2.0 * unit["cross_flow"]["unit_stress_amplitude_mpa"] * out["cf_A_over_D"] * 1.3,
        rel=1e-12)
    assert out["il_stress_range_mpa"] == pytest.approx(
        2.0 * unit["in_line"]["unit_stress_amplitude_mpa"] * out["il_A_over_D"] * 1.3,
        rel=1e-12)


def test_amplitudes_are_those_of_the_response_model_at_the_design_frequency():
    case = _case()
    out = _screen(case)
    freq = seabed_span_frequency_for_case(case)
    ref = FreespanVIVFatigue(
        _span_input(case), max(submerged_weight_n_per_m(case), 0.0), alpha=1.0, KC=0.0,
        natural_frequencies=(freq["fn_IL_hz"] / 1.1, freq["fn_CF_hz"] / 1.1)).assess()
    assert out["cf_A_over_D"] == ref.cf_A_over_D
    assert out["il_A_over_D"] == ref.il_A_over_D


def test_damage_uses_the_unfactored_seabed_cycle_rate():
    case = _case()
    out = _screen(case)
    inp = _span_input(case)
    d_il = SpanFatigueDamage(inp, out["fn_IL_hz"], out["il_stress_range_mpa"]).damage_per_year()
    d_cf = SpanFatigueDamage(inp, out["fn_CF_hz"], out["cf_stress_range_mpa"]).damage_per_year()
    assert out["damage_per_year"] == pytest.approx(d_il + d_cf, rel=1e-12)
    assert out["utilisation"] == pytest.approx(out["damage_per_year"] * 20.0 / 0.5, rel=1e-12)
    assert out["meets_fatigue_criterion"] == (0.5 * out["fatigue_life_years"] >= 20.0)


def test_below_onset_gives_no_damage():
    out = _screen(_case(current=0.5))
    assert out["cf_stress_range_mpa"] == 0.0 and out["il_stress_range_mpa"] == 0.0
    assert out["damage_per_year"] == 0.0
    assert out["meets_fatigue_criterion"] is True


def test_differs_from_the_caller_boundary_condition_screen():
    case = _case()
    caller = fatigue_screen_case(case, span_type="well_defined", exposure_years=20.0,
                                 sn_curve_class="F", sn_environment="seawater_cp")
    assert _screen(case)["fn_CF_hz"] != caller["fn_CF_hz"]


def test_gaps_drop_the_not_wired_note_and_keep_the_rest():
    out = _screen(_case())
    assert out["status"] == "incomplete"
    assert not any("not yet wired" in gap for gap in out["gaps"])
    assert any("long-term integration" in gap for gap in out["gaps"])
    assert "Sec. 6.7.5" in out["method"] and "Table 6-1" in out["method"]
    stress = seabed_span_stress_for_case(_case())
    assert not any("not yet wired" in gap for gap in stress["gaps"])


def test_refusals_of_the_seabed_frequency_apply():
    with pytest.raises(ValueError):
        _screen(_case(), span_type="unknown")
    with pytest.raises(ValueError, match="exposure_years"):
        _screen(_case(), years=0.0)
    with pytest.raises(ValueError):
        _screen({**_case(), "soil": {**_case()["soil"], "dynamic_stiffness": None}})
