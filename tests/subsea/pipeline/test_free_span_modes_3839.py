"""#3839 first slice: FE modal input for the DNV-RP-F105 free-span facade.

Hand case from the issue: one CF mode at 0.5 Hz, A_CF = 50 MPa, A_z/D = 0.2, R_k = 1,
gamma_s = 1.0 gives S = 2 x 50 x 0.2 = 20 MPa. DNV-RP-C203 F curve in seawater with CP:
the knee is at 65.8 MPa, so the second segment applies (log a2 = 15.091, m = 5):
N = 10^15.091 / 20^5 = 3.853e8 cycles; cycles per year = 0.5 x 3.15576e7 = 1.578e7;
D = 0.0409 per year, life = 24.4 years.
"""
import math

import pytest

from digitalmodel.subsea.pipeline.free_span import FreespanVIVFatigue
from digitalmodel.subsea.pipeline.free_span.models import PipeSpanInput
from digitalmodel.subsea.pipeline.free_span.span_modes import (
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
    result = modal_fatigue(replace(inp, stress_concentration_factor=1.2, gamma_s=1.3),
                           [mode], [0.2], gamma_s=1.2 * 1.3)
    assert result.modes[0].stress_range_mpa == pytest.approx(31.2, rel=1e-12)
    assert result.modes[0].allowable_cycles == pytest.approx(10**15.091 / 31.2**5, rel=1e-9)


@pytest.mark.parametrize("name", ["stress_concentration_factor", "gamma_s"])
@pytest.mark.parametrize("value", [0.0, -1.0, math.nan, math.inf])
def test_scf_and_gamma_s_must_be_finite_and_positive(inp, name, value):
    from dataclasses import replace

    with pytest.raises(ValueError, match=name):
        FreespanVIVFatigue(replace(inp, **{name: value})).assess()
