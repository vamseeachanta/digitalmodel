"""#3839 first slice: FE modal input for the DNV-RP-F105 free-span facade.

Hand case from the issue: one CF mode at 0.5 Hz, A_CF = 50 MPa, A_z/D = 0.2, R_k = 1,
gamma_s = 1.0 gives S = 2 x 50 x 0.2 = 20 MPa. DNV-RP-C203 F curve in seawater with CP:
the knee is at 65.8 MPa, so the second segment applies (log a2 = 15.091, m = 5):
N = 10^15.091 / 20^5 = 3.853e8 cycles; cycles per year = 0.5 x 3.15576e7 = 1.578e7;
D = 0.0409 per year, life = 24.4 years.
"""
import datetime
import math

import numpy as np
import pytest

from digitalmodel.subsea.pipeline.free_span import FreespanVIVFatigue
from digitalmodel.subsea.pipeline.free_span.models import PipeSpanInput
from digitalmodel.subsea.pipeline.free_span.span_modes import (
    ModeTableMergeKeyError,
    RepeatedModeFieldError,
    SpanMode,
    load_span_modes,
    modal_fatigue,
    modal_stress_range,
    span_modes,
)
from digitalmodel.subsea.pipeline.free_span.span_natural_frequency import SpanNaturalFrequency
from digitalmodel.subsea.pipeline.free_span.span_viv_response import SpanVIVAmplitude


@pytest.fixture
def inp():
    return PipeSpanInput(od_m=0.2731, wt_m=0.0127, span_length_m=34.0, current_velocity_ms=0.8)


def test_single_cf_mode_matches_hand_calculation(inp):
    mode = SpanMode(0.5, "CF", 50.0, label="CF1")
    assert modal_stress_range(mode, 0.2) == pytest.approx(20.0, rel=1e-12)
    result = modal_fatigue(inp, [mode], [0.2])
    row = result.modes[0]
    assert row.allowable_cycles == pytest.approx(10**15.091 / 20.0**5, rel=1e-9)
    assert row.allowable_cycles == pytest.approx(3.853e8, rel=1e-3)
    assert row.cycles_per_year == pytest.approx(1.578e7, rel=1e-3)
    assert result.damage_per_year == pytest.approx(0.0409, rel=2e-3)
    assert result.fatigue_life_years == pytest.approx(24.4, rel=2e-3)
    assert result.governing_mode == "CF1"


def test_stress_range_factors_follow_direction():
    il = SpanMode(0.4, "il", 50.0)
    cf = SpanMode(0.4, "CF", 50.0)
    # IL takes psi_alpha,IL and ignores R_k; CF takes R_k and ignores psi.
    assert modal_stress_range(il, 0.1, R_k=0.5, psi_alpha_IL=0.8, gamma_s=1.3) == pytest.approx(
        2 * 50 * 0.1 * 0.8 * 1.3)
    assert modal_stress_range(cf, 0.1, R_k=0.5, psi_alpha_IL=0.8, gamma_s=1.3) == pytest.approx(
        2 * 50 * 0.1 * 0.5 * 1.3)


def test_beam_formula_as_mode_table_reproduces_assess(inp):
    """The beam frequencies and stresses fed back as a two-mode table give assess()."""
    facade = FreespanVIVFatigue(inp)
    reference = facade.assess()
    freq = SpanNaturalFrequency(inp).compute()
    amp = SpanVIVAmplitude(inp, reference.Ks, freq.fn_IL_hz, freq.fn_CF_hz, freq.EI_Nm2,
                           freq.m_effective_kgm)
    # stress_from_amplitude returns the range 2 sigma_peak at the given A/D; A is sigma_peak
    # at A/D = 1.
    modes = [
        SpanMode(freq.fn_IL_hz, "IL", amp.stress_from_amplitude(1.0, freq.fn_IL_hz, "IL") / 2),
        SpanMode(freq.fn_CF_hz, "CF", amp.stress_from_amplitude(1.0, freq.fn_CF_hz, "CF") / 2),
    ]
    result = facade.assess_modes(modes)
    assert reference.damage_per_year > 0.0
    assert result.damage_per_year == pytest.approx(reference.damage_per_year, rel=1e-12)
    assert result.modes[0].stress_range_mpa == pytest.approx(reference.il_stress_mpa, rel=1e-12)
    assert result.modes[1].stress_range_mpa == pytest.approx(reference.cf_stress_mpa, rel=1e-12)


def test_mode_table_from_csv_and_yaml(tmp_path):
    csv_path = tmp_path / "modes.csv"
    csv_path.write_text("mode,frequency_hz,direction,unit_stress_mpa\n"
                        "IL1,0.42,IL,61.5\nCF1,0.40,CF,58.0\n", encoding="utf-8")
    yml_path = tmp_path / "modes.yml"
    yml_path.write_text("modes:\n"
                        "  - {mode: IL1, frequency_hz: 0.42, direction: IL, unit_stress_mpa: 61.5}\n"
                        "  - {mode: CF1, frequency_hz: 0.40, direction: CF, unit_stress_mpa: 58.0}\n",
                        encoding="utf-8")
    expected = (SpanMode(0.42, "IL", 61.5, "IL1"), SpanMode(0.40, "CF", 58.0, "CF1"))
    assert load_span_modes(csv_path) == expected
    assert load_span_modes(yml_path) == expected


@pytest.mark.parametrize(
    ("name", "text"),
    [
        ("modes.csv", "frequency_hz,direction,unit_stress_mpa,unit_stress_mpa\n0.40,CF,58,0\n"),
        ("modes.yml",
         "- {frequency_hz: 0.40, direction: CF, unit_stress_mpa: 58, unit_stress_mpa: 0}\n"),
        ("modes.yaml",
         "modes:\n  - {frequency_hz: 0.40, direction: CF, unit_stress_mpa: 58}\nmodes: []\n"),
    ],
    ids=["csv-header", "yaml-row", "yaml-top-level"],
)
def test_repeated_fields_are_refused(tmp_path, name, text):
    """#5740 review 1: both readers keep the last of two equal names, so the CF stress of
    58 MPa became 0 and the span reported zero damage. A repeated name is refused."""
    path = tmp_path / name
    path.write_text(text, encoding="utf-8")
    with pytest.raises(RepeatedModeFieldError, match=r"repeated .*(unit_stress_mpa|modes)"):
        load_span_modes(path)


@pytest.mark.parametrize(
    "text",
    [
        "- <<: {frequency_hz: 0.40, direction: CF, unit_stress_mpa: 58, unit_stress_mpa: 0}\n",
        "- <<: {frequency_hz: 0.40, direction: CF, unit_stress_mpa: 58}\n"
        "  <<: {unit_stress_mpa: 0}\n",
        "- base: &cf {frequency_hz: 0.40, direction: CF, unit_stress_mpa: 58}\n"
        "- <<: *cf\n",
    ],
    ids=["repeat-inside-merged-mapping", "two-merge-keys", "plain-merge"],
)
def test_yaml_merge_keys_are_refused(tmp_path, inp, text):
    """#5740 review r3: PyYAML flattens a merged mapping without the repeated-key check,
    so the 58 MPa CF stress became 0 and the span reported zero damage and infinite life.
    These tables are flat: any ``<<`` is refused before a mode is built or assessed."""
    path = tmp_path / "modes.yml"
    path.write_text(text, encoding="utf-8")
    with pytest.raises(ModeTableMergeKeyError, match=r"modes\.yml: merge key '<<'"):
        load_span_modes(path)
    assert issubclass(ModeTableMergeKeyError, RepeatedModeFieldError)


def test_yaml_alias_without_merge_is_still_read(tmp_path):
    """A plain alias reuses a mapping that was already checked, so it stays accepted."""
    path = tmp_path / "modes.yml"
    path.write_text("- &cf {frequency_hz: 0.40, direction: CF, unit_stress_mpa: 58}\n- *cf\n",
                    encoding="utf-8")
    assert load_span_modes(path) == (SpanMode(0.40, "CF", 58.0, "mode 1"),
                                     SpanMode(0.40, "CF", 58.0, "mode 2"))


def test_review_mode_without_the_repeat_gives_the_hand_result(tmp_path, inp):
    """The review's CSV without the repeated column: one CF mode, 0.40 Hz, 58 MPa, 0.35 m/s.

    V_R 3.20395, onset 2.5, V_R,1 5.43478 (F105 Sec 4.4.4, #5794): A_z/D 0.20303724;
    S = 2 x 58 x 0.20303724 = 23.552320 MPa; D 0.0741877943/yr; life 13.4793 yr.
    """
    from dataclasses import replace

    path = tmp_path / "modes.csv"
    path.write_text("frequency_hz,direction,unit_stress_mpa\n0.40,CF,58\n", encoding="utf-8")
    result = FreespanVIVFatigue(replace(inp, current_velocity_ms=0.35)).assess_modes(
        load_span_modes(path))
    (cf,) = result.modes
    assert cf.A_over_D == pytest.approx(0.20303724, rel=1e-7)
    assert cf.stress_range_mpa == pytest.approx(2 * 58 * cf.A_over_D, rel=1e-12)
    assert cf.stress_range_mpa == pytest.approx(23.552320, rel=1e-7)
    assert result.damage_per_year == pytest.approx(0.0741877943, rel=1e-7)
    assert result.fatigue_life_years == pytest.approx(13.4793, rel=1e-4)


def test_unclosed_csv_quote_is_refused_and_closed_label_reads_both_modes(tmp_path, inp):
    """r4 #1: an unclosed quote must not swallow the active 0.40 Hz row.

    Permissive csv folds row 3 into the 2 Hz label: 1 mode, no damage, infinite life.
    With the quote closed both rows read; 2 Hz is below CF onset (Vr 0.64079 < 2.5),
    0.40 Hz is active (Vr 3.20395): D 0.0741877943/yr, life 13.479306 yr.
    """
    from dataclasses import replace

    header = "frequency_hz,direction,unit_stress_mpa,label\n"
    bad = tmp_path / "modes.csv"
    bad.write_text(header + '2.00,CF,50,"quiet\n0.40,CF,58,active\n', encoding="utf-8")
    # The label opens on physical line 2; the parser reaches EOF after line 3.
    with pytest.raises(ValueError, match=r"modes\.csv: line 3: .*unexpected end of data"):
        load_span_modes(bad)

    good = tmp_path / "good.csv"
    good.write_text(header + '2.00,CF,50,"quiet"\n0.40,CF,58,active\n', encoding="utf-8")
    modes = load_span_modes(good)
    assert len(modes) == 2
    result = FreespanVIVFatigue(replace(inp, current_velocity_ms=0.35)).assess_modes(modes)
    assert result.active_modes == 1
    assert result.damage_per_year == pytest.approx(0.0741877943, rel=1e-7)
    assert result.fatigue_life_years == pytest.approx(13.479306, rel=1e-6)

    multiline = tmp_path / "multiline.csv"
    multiline.write_text(header + '0.40,CF,58,"first\nsecond"\n', encoding="utf-8")
    assert len(load_span_modes(multiline)) == 1  # RFC 4180 closed multiline field


@pytest.mark.parametrize(
    ("row", "message"),
    [
        ({"frequency_hz": 0.4, "direction": "CF"}, "missing unit_stress_mpa"),
        ({"frequency_hz": 0.4, "direction": "XY", "unit_stress_mpa": 50}, "direction"),
        ({"frequency_hz": 0.0, "direction": "CF", "unit_stress_mpa": 50}, "frequency_hz"),
        ({"frequency_hz": math.nan, "direction": "CF", "unit_stress_mpa": 50}, "frequency_hz"),
        ({"frequency_hz": 0.4, "direction": "CF", "unit_stress_mpa": -1}, "unit_stress_mpa"),
        ({"frequency_hz": 0.4, "direction": "CF", "unit_stres_mpa": 50,
          "unit_stress_mpa": 50}, "unknown column"),
    ],
)
def test_invalid_mode_rows_are_refused(row, message):
    with pytest.raises(ValueError, match=message):
        span_modes([row])


def test_empty_table_and_amplitude_count_are_refused(inp):
    with pytest.raises(ValueError, match="at least one"):
        span_modes([])
    with pytest.raises(ValueError, match="one response amplitude"):
        modal_fatigue(inp, [SpanMode(0.5, "CF", 50.0)], [0.1, 0.2])


# -- #1732: SCF and gamma_s on the stress range --------------------------------------------


def test_scf_and_gamma_s_scale_the_stress_range(inp):
    """S_eff = S x SCF x gamma_s; defaults 1.0 leave assess() unchanged."""
    from dataclasses import replace

    base = FreespanVIVFatigue(inp).assess()
    scaled = FreespanVIVFatigue(
        replace(inp, stress_concentration_factor=1.2, gamma_s=1.3)).assess()
    assert base.cf_stress_mpa > 0.0
    assert scaled.cf_stress_mpa == pytest.approx(base.cf_stress_mpa * 1.56, rel=1e-12)
    assert scaled.il_stress_mpa == pytest.approx(base.il_stress_mpa * 1.56, rel=1e-12)
    assert scaled.damage_per_year > base.damage_per_year


def test_scf_and_gamma_s_reach_the_modal_sum(inp):
    """Hand case: 20 MPa x 1.2 x 1.3 = 31.2 MPa, still on the m = 5 segment (< 65.8 MPa)."""
    from dataclasses import replace

    mode = SpanMode(0.5, "CF", 50.0)
    factored = replace(inp, stress_concentration_factor=1.2, gamma_s=1.3)
    # The direct call resolves both factors from the input, as assess_modes() does.
    result = modal_fatigue(factored, [mode], [0.2])
    assert result.modes[0].stress_range_mpa == pytest.approx(31.2, rel=1e-12)
    assert result.modes[0].allowable_cycles == pytest.approx(10**15.091 / 31.2**5, rel=1e-9)
    assert result.damage_per_year == pytest.approx(0.3783092, rel=1e-6)
    assert (result.gamma_s, result.scf) == (1.3, 1.2)
    # An explicit gamma_s replaces the input's gamma_s only; the SCF still applies.
    override = modal_fatigue(factored, [mode], [0.2], gamma_s=1.0)
    assert override.modes[0].stress_range_mpa == pytest.approx(24.0, rel=1e-12)
    # Unfactored input: 20 MPa, the issue's hand case.
    assert modal_fatigue(inp, [mode], [0.2]).modes[0].stress_range_mpa == pytest.approx(20.0)


# Factor paths through the facade with nonzero IL and CF (#5740 review item 3).
# The modes of test_mode_table_from_csv_and_yaml at 0.35 m/s: A_y/D 0.110891, A_z/D 0.203037.
# "none" is the pre-change result (S_IL 13.63962, S_CF 23.552320 MPa, D 0.07926196/yr);
# the other rows scale both stresses by SCF x gamma_s.
CSV_MODES = (SpanMode(0.42, "IL", 61.5, "IL1"), SpanMode(0.40, "CF", 58.0, "CF1"))


@pytest.mark.parametrize(
    ("factors", "gamma_arg", "multiplier", "damage"),
    [
        ({}, None, 1.0, 0.07926195951290375),
        ({"stress_concentration_factor": 1.2}, None, 1.2, 0.19722911909514868),
        ({"gamma_s": 1.3}, None, 1.3, 0.2942941073342457),
        ({"stress_concentration_factor": 1.2, "gamma_s": 1.3}, None, 1.56, 0.73229791316195),
        ({"stress_concentration_factor": 1.2, "gamma_s": 1.3}, 1.5, 1.8, 1.4977086231287848),
    ],
    ids=["none", "scf-only", "gamma-only", "both", "gamma-override"],
)
def test_factor_paths_through_assess_modes(inp, factors, gamma_arg, multiplier, damage):
    from dataclasses import replace

    span = replace(inp, current_velocity_ms=0.35, **factors)
    result = FreespanVIVFatigue(span).assess_modes(CSV_MODES, gamma_s=gamma_arg)
    il, cf = result.modes
    assert il.stress_range_mpa == pytest.approx(13.63962 * multiplier, rel=1e-6)
    assert cf.stress_range_mpa == pytest.approx(23.552320 * multiplier, rel=1e-6)
    assert result.damage_per_year == pytest.approx(damage, rel=1e-9)
    # The facade and the direct call give the same result for the same input.
    direct = modal_fatigue(span, CSV_MODES, [il.A_over_D, cf.A_over_D], gamma_s=gamma_arg)
    assert direct.damage_per_year == pytest.approx(result.damage_per_year, rel=1e-12)


def test_beam_factors_with_nonzero_inline_stress(inp):
    """assess() at 0.35 m/s has IL and CF stress, so each multiplier is exercised on both."""
    from dataclasses import replace

    span = replace(inp, current_velocity_ms=0.35)
    base = FreespanVIVFatigue(span).assess()
    assert base.il_stress_mpa > 0.0 and base.cf_stress_mpa > 0.0
    for factors, multiplier in (({"stress_concentration_factor": 1.2}, 1.2),
                                ({"gamma_s": 1.3}, 1.3),
                                ({"stress_concentration_factor": 1.2, "gamma_s": 1.3}, 1.56)):
        scaled = FreespanVIVFatigue(replace(span, **factors)).assess()
        assert scaled.il_stress_mpa == pytest.approx(base.il_stress_mpa * multiplier, rel=1e-12)
        assert scaled.cf_stress_mpa == pytest.approx(base.cf_stress_mpa * multiplier, rel=1e-12)
        assert scaled.damage_per_year > base.damage_per_year


def test_two_active_modes_are_summed_independently(inp):
    """CF 0.5 Hz, 50 MPa, A/D 0.2 -> 20 MPa, D 0.04094718/yr; IL 0.8 Hz, 40 MPa, A/D 0.1 ->
    8 MPa, N = 10^15.091 / 8^5, D = 0.8 x 31,557,600 / N = 6.708785e-4/yr.

    The total is the independent sum, labelled as an approximation (no F105 Appendix A
    coincidence, weak-mode reduction or combined IL/CF stress).
    """
    result = modal_fatigue(inp, [SpanMode(0.5, "CF", 50.0, "CF1"), SpanMode(0.8, "IL", 40.0, "IL1")],
                           [0.2, 0.1])
    cf, il = result.modes
    assert cf.damage_per_year == pytest.approx(0.04094718, rel=1e-6)
    assert il.stress_range_mpa == pytest.approx(8.0, rel=1e-12)
    assert il.damage_per_year == pytest.approx(0.8 * 31_557_600 * 8.0**5 / 10**15.091, rel=1e-9)
    assert result.damage_per_year == pytest.approx(cf.damage_per_year + il.damage_per_year,
                                                   rel=1e-12)
    assert result.active_modes == 2
    assert result.governing_mode == "CF1"
    assert "Independent-mode approximation" in result.method
    assert "Appendix A" in result.method


@pytest.mark.parametrize("name", ["stress_concentration_factor", "gamma_s"])
@pytest.mark.parametrize("value", [0.0, -1.0, math.nan, math.inf])
def test_scf_and_gamma_s_must_be_finite_and_positive(inp, name, value):
    from dataclasses import replace

    with pytest.raises(ValueError, match=name):
        FreespanVIVFatigue(replace(inp, **{name: value})).assess()


# -- #3839 item 3: F105 (2006) Sec. 2.3 fatigue screens on FE modes -----------------------
# D 0.2731 m, L 34 m, Uc 0.8 m/s (100 year), Uw 0.2 m/s (1 year), e/D 1.83 so psi_prox 1.
# CF: VR_onset 3.0 / 1.2 = 2.5; required fn > 1.4 x 1.0 / (2.5 x 0.2731) = 2.050531 Hz.
# IL: VR_onset 1.0 / 1.1; 1 - (34 / 0.2731) / 250 = 0.502014;
#     required fn > 1.4 x 1.0 x 1.1 / 0.2731 x 0.502014 = 2.830836 Hz.
SCREEN_MODES = (SpanMode(3.5, "IL", 60.0, "IL2"), SpanMode(3.0, "IL", 60.0, "IL1"),
                SpanMode(2.0, "CF", 55.0, "CF1"))


@pytest.fixture
def screen_inp(inp):
    from dataclasses import replace

    return replace(inp, wave_velocity_ms=0.2)


def test_screening_hand_case(screen_inp):
    from digitalmodel.subsea.pipeline.free_span.span_modes import modal_screening

    result = modal_screening(screen_inp, SCREEN_MODES)
    assert (result.fn_IL_hz, result.fn_CF_hz) == (3.0, 2.0)  # lowest mode per direction
    assert result.cross_flow_required_hz == pytest.approx(2.050531, rel=1e-6)
    assert result.in_line_required_hz == pytest.approx(2.830836, rel=1e-6)
    assert result.in_line_pass and not result.cross_flow_pass and not result.passed
    assert "cross-flow" in result.governing  # 2.0 / 2.0505 = 0.975 < 3.0 / 2.8308 = 1.060
    assert not result.wave_fatigue_check_required  # Uc / (Uc + Uw) = 0.8 > 2/3


def test_screening_agrees_with_the_allowable_length(screen_inp):
    """The same screens solved for L: the span passes a screen exactly when its limit is longer."""
    from digitalmodel.subsea.pipeline.free_span.span_allowable_length import SpanAllowableLength
    from digitalmodel.subsea.pipeline.free_span.span_modes import modal_screening

    limits = SpanAllowableLength(screen_inp, 0.0, external_frequencies=(3.0, 2.0)).limits()
    result = modal_screening(screen_inp, SCREEN_MODES)
    assert result.in_line_pass == (limits.in_line_m > screen_inp.span_length_m)
    assert result.cross_flow_pass == (limits.cross_flow_m > screen_inp.span_length_m)


def test_screening_edge_cases(screen_inp):
    from dataclasses import replace

    from digitalmodel.subsea.pipeline.free_span.span_allowable_length import CRITERION_NONE
    from digitalmodel.subsea.pipeline.free_span.span_modes import modal_screening

    # Wave dominated: 0.8 / 1.3 = 0.615 <= 2/3 asks for a direct wave fatigue analysis.
    assert modal_screening(replace(screen_inp, wave_velocity_ms=0.5),
                           SCREEN_MODES).wave_fatigue_check_required
    # No flow: nothing to screen, both pass.
    still = modal_screening(replace(screen_inp, current_velocity_ms=0.0, wave_velocity_ms=0.0),
                            SCREEN_MODES)
    assert still.passed and still.governing == CRITERION_NONE
    # L >= 250 D: the in-line demand term is zero, so the in-line screen passes.
    long_span = modal_screening(replace(screen_inp, span_length_m=250 * 0.2731), SCREEN_MODES)
    assert long_span.in_line_required_hz == 0.0 and long_span.in_line_pass
    # NumPy integer and float types are accepted.
    typed = modal_screening(screen_inp, [SpanMode(np.int32(3), "IL", np.float32(60.0)),
                                         SpanMode(np.int64(2), "CF", 55)])
    assert (typed.fn_IL_hz, typed.fn_CF_hz) == (3.0, 2.0)


def test_failed_in_line_screen_asks_for_the_wave_fatigue_analysis(screen_inp):
    """F105 (2006) Sec. 2.3.6: no wave fatigue analysis only when alpha > 2/3 AND the in-line
    screen holds. Hand case (alpha = 0.8) with an IL mode of 2.0 Hz < 2.830836 Hz required."""
    from digitalmodel.subsea.pipeline.free_span.span_modes import modal_screening

    failing = modal_screening(screen_inp, [SpanMode(2.0, "IL", 60.0), SpanMode(5.0, "CF", 55.0)])
    assert not failing.in_line_pass
    assert failing.wave_fatigue_check_required
    # Both halves hold (IL 3.0 Hz > 2.830836 Hz, alpha 0.8 > 2/3): no wave analysis needed.
    holding = modal_screening(screen_inp, [SpanMode(3.0, "IL", 60.0), SpanMode(5.0, "CF", 55.0)])
    assert holding.in_line_pass and not holding.wave_fatigue_check_required


# Sec. 2.3.3: demand Uc / alpha with alpha = Uc / (Uc + Uw), minimum 0.6, so the velocity is
# min(Uc + Uw, Uc / 0.6). Required = 1.4 x 1.1 / 0.2731 x 0.502014 x velocity
#   0.8 / 0.2: alpha 0.8, velocity 1.0       -> 2.830836 Hz
#   0.6 / 0.4: alpha 0.6, velocity 1.0       -> 2.830836 Hz
#   0.5 / 0.5: alpha 0.5, velocity 0.5 / 0.6 -> 2.359030 Hz
#   0.3 / 0.7: alpha 0.3, velocity 0.3 / 0.6 -> 1.415418 Hz
#   0.0 / 0.5: alpha 0,   velocity 0         -> 0 Hz
#   int32 1 / 1: alpha 0.5, velocity 1 / 0.6 -> 2.830836 / 0.6 = 4.718061 Hz
@pytest.mark.parametrize("uc, uw, required", [
    (0.8, 0.2, 2.830836), (0.6, 0.4, 2.830836), (0.5, 0.5, 2.359030), (0.3, 0.7, 1.415418),
    (0.0, 0.5, 0.0), (np.int32(1), np.int32(1), 4.718061)])
def test_in_line_demand_takes_the_alpha_floor_of_0_6(screen_inp, uc, uw, required):
    from dataclasses import replace

    from digitalmodel.subsea.pipeline.free_span.span_modes import modal_screening

    result = modal_screening(replace(screen_inp, current_velocity_ms=uc, wave_velocity_ms=uw),
                             [SpanMode(2.0, "IL", 60.0), SpanMode(5.0, "CF", 55.0)])
    assert result.in_line_required_hz == pytest.approx(required, rel=1e-6, abs=1e-12)
    assert result.in_line_pass == (2.0 > required)
    # The cross-flow demand of Sec. 2.3.4 keeps Uc + Uw: 1.4 (Uc + Uw) / (2.5 x 0.2731).
    assert result.cross_flow_required_hz == pytest.approx(1.4 * (uc + uw) / (2.5 * 0.2731))


def test_screening_needs_both_directions_and_a_resolved_wave(screen_inp):
    from dataclasses import replace

    from digitalmodel.subsea.pipeline.free_span.span_modes import modal_screening

    with pytest.raises(ValueError, match="IL mode"):
        modal_screening(screen_inp, [SpanMode(2.0, "CF", 55.0)])
    with pytest.raises(ValueError, match="CF mode"):
        modal_screening(screen_inp, [SpanMode(3.0, "IL", 60.0)])
    sea = replace(screen_inp, wave_velocity_ms=None, Hs_m=3.0, Tp_s=9.0, water_depth_m=60.0)
    with pytest.raises(ValueError, match="wave_velocity_ms"):
        modal_screening(sea, SCREEN_MODES)
    # The facade resolves Uw from the sea state first.
    facade = FreespanVIVFatigue(sea)
    assert facade.screen_modes(SCREEN_MODES) == modal_screening(facade.resolved_input(),
                                                                SCREEN_MODES)


_BAD_VALUES = [True, np.True_, None, math.nan, math.inf, 1 + 0j, "abc",
               datetime.timedelta(seconds=1), datetime.datetime(2026, 1, 1), np.ma.masked,
               np.timedelta64(1, "s")]


@pytest.mark.parametrize("value", _BAD_VALUES, ids=repr)
@pytest.mark.parametrize("field", ["frequency_hz", "unit_stress_mpa"])
def test_mode_rows_refuse_non_numbers(field, value):
    row = {"frequency_hz": 0.4, "direction": "CF", "unit_stress_mpa": 50.0, field: value}
    with pytest.raises(ValueError, match=field):
        span_modes([row])


@pytest.mark.parametrize("value", _BAD_VALUES, ids=repr)
@pytest.mark.parametrize("field", ["current_velocity_ms", "wave_velocity_ms", "od_m",
                                   "span_length_m", "gamma_IL", "gamma_CF"])
def test_screening_refuses_non_numbers_in_the_input(screen_inp, field, value):
    from dataclasses import replace

    from digitalmodel.subsea.pipeline.free_span.span_modes import modal_screening

    if field == "wave_velocity_ms" and value is None:
        pytest.skip("None means no waves when no sea state is given")
    with pytest.raises((TypeError, ValueError), match=field):
        modal_screening(replace(screen_inp, **{field: value}), SCREEN_MODES)
