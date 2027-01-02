"""Long-term free-span damage summed over FE modes (#3839, modal long-term slice).

Comparators: the existing single-state modal engine (``assess_modes``) at each state,
the existing beam-formula long-term sum (``assess_long_term`` without modes) fed the
beam frequencies and stresses as a mode table, and a DNV-RP-C203 hand calculation of
the probability-weighted Miner sum of DNV-RP-F105 (2006) Sec. 2.6.2. Pipe, span,
currents, sea states and modes are synthetic test inputs.
"""
import math
from dataclasses import replace

import pytest

from digitalmodel.subsea.pipeline.free_span import FreespanVIVFatigue, PipeSpanInput
from digitalmodel.subsea.pipeline.free_span.models import EnvironmentType
from digitalmodel.subsea.pipeline.free_span.span_modes import SpanMode
from digitalmodel.subsea.pipeline.free_span.span_natural_frequency import SpanNaturalFrequency
from digitalmodel.subsea.pipeline.free_span.span_viv_response import SpanVIVAmplitude

CURRENTS = [(0.2, 0.5), (0.4, 0.3), (0.6, 0.2)]
SEAS = [{"hs_m": 1.0, "tp_s": 6.0, "probability": 0.75},
        {"hs_m": 3.0, "tp_s": 9.0, "probability": 0.25}]
MODES = [SpanMode(0.55, "IL", 40.0, label="IL1"),
         SpanMode(0.60, "CF", 50.0, label="CF1"),
         SpanMode(1.70, "CF", 120.0, label="CF2")]


@pytest.fixture
def pipe():
    """Synthetic 0.5 m pipe on a 30 m span in 40 m of water."""
    return PipeSpanInput(od_m=0.5, wt_m=0.02, span_length_m=30.0,
                         current_velocity_ms=0.3, seabed_gap_m=0.25, water_depth_m=40.0)


def modal_single(pipe, uc, hs, tp, **kw):
    inp = replace(pipe, current_velocity_ms=uc, Hs_m=hs, Tp_s=tp)
    return FreespanVIVFatigue(inp).assess_modes(MODES, **kw)


def test_one_state_with_probability_one_equals_assess_modes(pipe):
    out = FreespanVIVFatigue(pipe).assess_long_term(
        [{"current_ms": 0.6, "hs_m": 3.0, "tp_s": 9.0, "probability": 1.0}], modes=MODES)
    expected = modal_single(pipe, 0.6, 3.0, 9.0)
    assert expected.damage_per_year > 0.0
    assert out.damage_per_year == pytest.approx(expected.damage_per_year, rel=1e-12)
    assert out.states[0].governing_mode == expected.governing_mode
    assert "assess_modes" in out.method and "3 FE mode(s)" in out.method
    assert "not the Appendix A" in out.method


def test_independent_modal_sum_is_the_weighted_sum_of_assess_modes(pipe):
    out = FreespanVIVFatigue(pipe).assess_long_term(
        current_bins=CURRENTS, sea_states=SEAS, modes=MODES, gamma_s=1.3, psi_alpha_IL=0.8)
    terms = [pc * s["probability"]
             * modal_single(pipe, uc, s["hs_m"], s["tp_s"], gamma_s=1.3,
                            psi_alpha_IL=0.8).damage_per_year
             for uc, pc in CURRENTS for s in SEAS]
    assert len(out.states) == 6
    assert math.fsum(terms) > 0.0
    assert [s.weighted_damage_per_year for s in out.states] == pytest.approx(terms, rel=1e-12)
    assert out.damage_per_year == pytest.approx(math.fsum(terms), rel=1e-12)
    assert out.governing.weighted_damage_per_year == max(terms)
    assert out.combination == "independent"


def test_beam_formula_as_mode_table_reproduces_the_beam_long_term_sum(pipe):
    """The beam frequencies and unit stresses fed back as a two-mode table.

    The beam frequency and the stress at A/D = 1 do not depend on the current or the
    sea state, so the modal long-term sum must equal the beam-formula long-term sum.
    """
    freq = SpanNaturalFrequency(pipe).compute()
    amp = SpanVIVAmplitude(pipe, 1.0, freq.fn_IL_hz, freq.fn_CF_hz, freq.EI_Nm2,
                           freq.m_effective_kgm)
    modes = [
        SpanMode(freq.fn_IL_hz, "IL", amp.stress_from_amplitude(1.0, freq.fn_IL_hz, "IL") / 2),
        SpanMode(freq.fn_CF_hz, "CF", amp.stress_from_amplitude(1.0, freq.fn_CF_hz, "CF") / 2),
    ]
    facade = FreespanVIVFatigue(pipe)
    beam = facade.assess_long_term(current_bins=CURRENTS, sea_states=SEAS)
    modal = facade.assess_long_term(current_bins=CURRENTS, sea_states=SEAS, modes=modes)
    assert beam.damage_per_year > 0.0
    assert modal.damage_per_year == pytest.approx(beam.damage_per_year, rel=1e-12)
    assert [s.damage_per_year for s in modal.states] == pytest.approx(
        [s.damage_per_year for s in beam.states], rel=1e-12)
    assert all(s.governing_mode is None for s in beam.states)


def test_modal_long_term_sum_matches_a_dnv_rp_c203_hand_calculation(pipe, monkeypatch):
    """Closed-form comparator (not captured from the code).

    One CF mode, 0.5 Hz, A_CF = 50 MPa, gamma_s = 1, SCF = 1. The cross-flow response
    is fixed per state: A_z/D = 0.2 at Uc = 0.6 m/s and 0.1 at Uc = 0.4 m/s, so
    S = 2 x 50 x A_z/D = 20 MPa and 10 MPa (F105 2006 Sec. 4 with R_k = 1). DNV-RP-C203
    (October 2011) curve F in seawater with CP, Table 2-2: both lie below the 65.82 MPa
    knee, so log a2 = 15.091, m2 = 5; T_year = 3.15576e7 s, f_n T_year = 1.57788e7:

    * N(20) = 10^15.091 / 20^5 = 3.85345e8;  D = 0.0409472 /yr
    * N(10) = 10^15.091 / 10^5 = 1.23310e10; D = 0.00127960 /yr

    With P = 0.25 and 0.75 (Sec. 2.6.2): D_year = 0.25 x 0.0409472 + 0.75 x 0.00127960
    = 0.0111965 /yr; life = 89.314 yr. Tolerance rel 1e-5, set before the run.
    """
    response = {0.6: 0.2, 0.4: 0.1}

    def fixed(self, alpha=1.0, KC=30.0):
        return response[self._inp.current_velocity_ms]

    monkeypatch.setattr(SpanVIVAmplitude, "cf_amplitude_over_D", fixed)
    inp = replace(pipe, sn_curve_class="F", environment=EnvironmentType.SEAWATER_CP)
    out = FreespanVIVFatigue(inp).assess_long_term([
        {"current_ms": 0.6, "hs_m": 3.0, "tp_s": 9.0, "probability": 0.25},
        {"current_ms": 0.4, "hs_m": 1.0, "tp_s": 6.0, "probability": 0.75},
    ], modes=[SpanMode(0.5, "CF", 50.0, label="CF1")], gamma_s=1.0)
    assert [s.damage_per_year for s in out.states] == pytest.approx(
        [0.0409472, 0.00127960], rel=1e-5)
    assert out.damage_per_year == pytest.approx(0.0111965, rel=1e-5)
    assert out.fatigue_life_years == pytest.approx(89.314, rel=1e-5)
    assert out.governing.current_ms == 0.6  # 0.25 x 0.0409 = 0.0102 > 0.75 x 0.00128
    assert [s.governing_mode for s in out.states] == ["CF1", "CF1"]


def test_mode_table_rows_are_accepted_as_mappings(pipe):
    rows = [{"frequency_hz": m.frequency_hz, "direction": m.direction,
             "unit_stress_mpa": m.unit_stress_mpa, "mode": m.label} for m in MODES]
    facade = FreespanVIVFatigue(pipe)
    a = facade.assess_long_term(current_bins=CURRENTS, sea_states=SEAS, modes=rows)
    b = facade.assess_long_term(current_bins=CURRENTS, sea_states=SEAS, modes=MODES)
    assert a.damage_per_year == pytest.approx(b.damage_per_year, rel=1e-15)


def test_modal_options_and_conflicts_are_refused(pipe):
    table = [{"current_ms": 0.4, "hs_m": 1.0, "tp_s": 6.0, "probability": 1.0}]
    with pytest.raises(ValueError, match="give modes"):
        FreespanVIVFatigue(pipe).assess_long_term(table, gamma_s=1.3)
    with pytest.raises(ValueError, match="give modes"):
        FreespanVIVFatigue(pipe).assess_long_term(table, psi_alpha_IL=0.5)
    with pytest.raises(ValueError, match="natural_frequencies and modes"):
        FreespanVIVFatigue(pipe, natural_frequencies=(0.5, 0.5)).assess_long_term(
            table, modes=MODES)
    with pytest.raises(ValueError, match="at least one span mode"):
        FreespanVIVFatigue(pipe).assess_long_term(table, modes=[])
    with pytest.raises(ValueError, match="direction"):
        FreespanVIVFatigue(pipe).assess_long_term(
            table, modes=[{"frequency_hz": 0.5, "direction": "XX", "unit_stress_mpa": 1.0}])
