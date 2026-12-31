"""Long-term free-span damage over current and wave states (#3839 item 4).

Comparators: the existing single-state engine (``FreespanVIVFatigue.assess``)
for each state, the existing current-only sum (``assess_multi_current``), and
the arithmetic of the probability-weighted Miner sum of DNV-RP-F105 (2006)
Sec. 2.6.2, D_year = sum P_i D_i. Pipe, span, currents and sea states are
synthetic test inputs. The scatter test reads the cited ``data/wave_scatter``
row ``ndbc-44008-2023`` (NDBC station 44008, 2023; 133 non-empty bins).
"""
import math
from dataclasses import replace

import pytest

from digitalmodel.subsea.pipeline.free_span import FreespanVIVFatigue, PipeSpanInput
from digitalmodel.subsea.pipeline.free_span.span_cases import scatter_sea_states
from digitalmodel.subsea.pipeline.free_span.span_long_term import (
    LongTermDamageResult,
    independent_states,
)

CURRENTS = [(0.2, 0.5), (0.4, 0.3), (0.6, 0.2)]
SEAS = [{"hs_m": 1.0, "tp_s": 6.0, "probability": 0.75},
        {"hs_m": 3.0, "tp_s": 9.0, "probability": 0.25}]


@pytest.fixture
def pipe():
    """Synthetic 0.5 m pipe on a 30 m span in 40 m of water."""
    return PipeSpanInput(od_m=0.5, wt_m=0.02, span_length_m=30.0,
                         current_velocity_ms=0.3, seabed_gap_m=0.25, water_depth_m=40.0)


def single(pipe, uc, hs, tp):
    inp = replace(pipe, current_velocity_ms=uc, Hs_m=hs, Tp_s=tp)
    return FreespanVIVFatigue(inp).assess().damage_per_year


def test_one_state_with_probability_one_equals_the_single_state_engine(pipe):
    out = FreespanVIVFatigue(pipe).assess_long_term(
        [{"current_ms": 0.6, "hs_m": 3.0, "tp_s": 9.0, "probability": 1.0}])
    assert isinstance(out, LongTermDamageResult)
    expected = single(pipe, 0.6, 3.0, 9.0)
    assert expected > 0.0
    assert out.damage_per_year == pytest.approx(expected, rel=1e-12)
    assert out.fatigue_life_years == pytest.approx(1.0 / expected, rel=1e-12)
    assert out.combination == "joint"
    assert out.governing_index == 0 and out.governing_share() == 1.0


def test_independent_sum_is_the_probability_weighted_sum_of_single_states(pipe):
    out = FreespanVIVFatigue(pipe).assess_long_term(current_bins=CURRENTS, sea_states=SEAS)
    terms = [pc * s["probability"] * single(pipe, uc, s["hs_m"], s["tp_s"])
             for uc, pc in CURRENTS for s in SEAS]
    assert len(out.states) == 6
    assert math.fsum(s.probability for s in out.states) == pytest.approx(1.0, abs=1e-15)
    assert out.damage_per_year == pytest.approx(math.fsum(terms), rel=1e-12)
    assert [s.weighted_damage_per_year for s in out.states] == pytest.approx(terms, rel=1e-12)
    # Governing state: largest weighted share, here 0.6 m/s with Hs 3 m.
    g = out.governing
    assert (g.current_ms, g.hs_m, g.tp_s) == (0.6, 3.0, 9.0)
    assert g.weighted_damage_per_year == max(terms)
    assert out.combination == "independent"
    assert "independent" in out.method and "Sec. 2.6.2" in out.method


def test_independent_equals_the_same_product_given_as_a_joint_table(pipe):
    joint = [{"current_ms": uc, "hs_m": s["hs_m"], "tp_s": s["tp_s"],
              "probability": pc * s["probability"]} for uc, pc in CURRENTS for s in SEAS]
    facade = FreespanVIVFatigue(pipe)
    a = facade.assess_long_term(joint)
    b = facade.assess_long_term(current_bins=CURRENTS, sea_states=SEAS)
    assert a.damage_per_year == pytest.approx(b.damage_per_year, rel=1e-12)


def test_one_sea_state_reduces_to_the_existing_current_only_sum(pipe):
    inp = replace(pipe, Hs_m=3.0, Tp_s=9.0)
    multi = FreespanVIVFatigue(inp).assess_multi_current(CURRENTS)
    out = FreespanVIVFatigue(inp).assess_long_term(
        current_bins=CURRENTS, sea_states=[{"hs_m": 3.0, "tp_s": 9.0, "probability": 1.0}])
    assert out.damage_per_year == pytest.approx(multi.damage_per_year, rel=1e-12)


def test_waves_raise_the_damage_of_a_current_alone_case(pipe):
    """Adding a scatter on top of the same currents changes D (wave enters Uc+Uw)."""
    calm = FreespanVIVFatigue(pipe).assess_long_term(
        current_bins=CURRENTS, sea_states=[{"hs_m": 1.0, "tp_s": 6.0, "probability": 1.0}])
    rough = FreespanVIVFatigue(pipe).assess_long_term(current_bins=CURRENTS, sea_states=SEAS)
    assert rough.damage_per_year > calm.damage_per_year


def test_no_damage_gives_infinite_life_and_no_governing_state(pipe):
    out = FreespanVIVFatigue(pipe).assess_long_term(
        [{"current_ms": 0.2, "hs_m": 1.0, "tp_s": 6.0, "probability": 1.0}])
    assert out.damage_per_year == 0.0
    assert out.fatigue_life_years == math.inf
    assert out.governing is None and out.governing_share() == 0.0


def test_scatter_rows_combine_with_a_current_distribution():
    scatter = scatter_sea_states("ndbc-44008-2023")
    states = independent_states([(0.3, 0.6), (0.5, 0.4)], scatter["sea_states"])
    assert len(states) == 2 * 133
    assert math.fsum(s["probability"] for s in states) == pytest.approx(1.0, abs=1e-9)
    labels = dict(states[0]["labels"])
    assert labels["scatter_case"].startswith("seastate-ndbc-44008-2023-")
    assert labels["current_bin"] == 0


@pytest.mark.parametrize("kwargs, message", [
    ({"states": [{"current_ms": 0.4, "hs_m": 1.0, "tp_s": 6.0, "probability": 0.9}]}, "sum"),
    ({"states": [{"current_ms": 0.4, "hs_m": 0.0, "tp_s": 6.0, "probability": 1.0}]}, "hs_m"),
    ({"states": [{"current_ms": 0.4, "hs_m": 1.0, "tp_s": 6.0, "probability": 1.0,
                  "direction_deg": 90.0}]}, "unknown key"),
    ({"states": [{"current_ms": 0.4, "hs_m": 1.0, "probability": 1.0}]}, "tp_s"),
    ({"current_bins": CURRENTS}, "both"),
    ({"current_bins": [(0.4, 0.5)], "sea_states": SEAS}, "current_bins"),
    ({"current_bins": CURRENTS, "sea_states": SEAS[:1]}, "sea_states"),
    ({"current_bins": CURRENTS, "sea_states": [{**SEAS[0], "probability": 1.0,
                                                "current_ms": 0.4}]}, "unknown key"),
    ({"states": [{"current_ms": 0.4, "hs_m": 1.0, "tp_s": 6.0, "probability": 1.0}],
      "current_bins": CURRENTS, "sea_states": SEAS}, "not both"),
])
def test_bad_tables_are_refused(pipe, kwargs, message):
    with pytest.raises(ValueError, match=message):
        FreespanVIVFatigue(pipe).assess_long_term(**kwargs)


def test_fixed_alpha_kc_and_missing_depth_are_refused(pipe):
    table = [{"current_ms": 0.4, "hs_m": 1.0, "tp_s": 6.0, "probability": 1.0}]
    with pytest.raises(ValueError, match="alpha and KC"):
        FreespanVIVFatigue(pipe, alpha=0.5).assess_long_term(table)
    with pytest.raises(ValueError, match="water_depth_m"):
        FreespanVIVFatigue(replace(pipe, water_depth_m=None)).assess_long_term(table)


def test_the_input_is_not_changed(pipe):
    before = replace(pipe)
    FreespanVIVFatigue(pipe).assess_long_term(current_bins=CURRENTS, sea_states=SEAS)
    assert pipe == before


def test_long_term_sum_matches_a_dnv_rp_c203_hand_calculation(pipe, monkeypatch):
    """Closed-form comparator for the annual damage basis (not captured from the code).

    The cycle rate is fixed by external natural frequencies (0.5 Hz IL and CF) and
    the stress range per state is fixed: CF 100 MPa at Uc = 0.6 m/s, CF 80 MPa at
    Uc = 0.4 m/s, IL 0 MPa. Each state's damage is then DNV-RP-F105 Eq. (7.3-1),
    D = f_n T_year / N(S), on DNV-RP-C203 (October 2011) curve F in seawater with
    CP (Table 2-2: log a1 = 11.455, m1 = 3, knee 65.82 MPa, so both stresses lie
    on the first segment), T_year = 3.15576e7 s:

    * N(100) = 10^11.455 / 100^3 = 2.85102e5;  D = 1.57788e7 / 2.85102e5 = 55.344 /yr
    * N(80)  = 10^11.455 / 80^3  = 5.56840e5;  D = 1.57788e7 / 5.56840e5 = 28.336 /yr

    With P = 0.25 and 0.75 (Sec. 2.6.2 weighting):
    D_year = 0.25 * 55.344 + 0.75 * 28.336 = 35.088 /yr; life = 0.028499 yr.
    Tolerance rel 1e-4, set before the run (the hand values carry five figures).
    """
    from digitalmodel.subsea.pipeline.free_span.models import EnvironmentType
    from digitalmodel.subsea.pipeline.free_span.span_viv_response import SpanVIVAmplitude

    stress = {0.6: 100.0, 0.4: 80.0}

    def fixed(self, A_over_D, fn, mode="IL"):
        return 0.0 if mode == "IL" else stress[self._inp.current_velocity_ms]

    monkeypatch.setattr(SpanVIVAmplitude, "stress_from_amplitude", fixed)
    inp = replace(pipe, sn_curve_class="F", environment=EnvironmentType.SEAWATER_CP)
    out = FreespanVIVFatigue(inp, natural_frequencies=(0.5, 0.5)).assess_long_term([
        {"current_ms": 0.6, "hs_m": 3.0, "tp_s": 9.0, "probability": 0.25},
        {"current_ms": 0.4, "hs_m": 1.0, "tp_s": 6.0, "probability": 0.75},
    ])
    assert [s.damage_per_year for s in out.states] == pytest.approx([55.344, 28.336], rel=1e-4)
    assert out.damage_per_year == pytest.approx(35.088, rel=1e-4)
    assert out.fatigue_life_years == pytest.approx(0.028499, rel=1e-4)
    assert out.governing.current_ms == 0.4  # 0.75 * 28.336 = 21.25 > 0.25 * 55.344 = 13.84
