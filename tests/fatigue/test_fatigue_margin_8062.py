"""Fatigue margin screen and rainflow Miner damage (issue #8062).

Reference values:

* Mean-stress factors of safety are evaluated by hand from the published
  closed forms (Shigley's Mechanical Engineering Design, 10th ed., Ch. 6,
  fluctuating-stress criteria): Se = 0.8 x 300 = 240 MPa, Sut = 600 MPa, Sy = 400 MPa,
  sigma_a = 100 MPa, sigma_m = 50 MPa.
    Goodman   1 / (100/240 + 50/600)                     = 2.000000
    Soderberg 1 / (100/240 + 50/400)                     = 1.846154
    Gerber    0.5 (600/50)^2 (100/240) (-1 + sqrt(1.16)) = 2.310989
* The Basquin line runs from f Sut at 1e3 cycles to Se at 1e6 cycles
  (Shigley Ch. 6 idealised S-N line, f = 0.9): a = 540^2/240 = 1215 MPa,
  b = -log10(540/240)/3 = -0.117394. For a fully reversed 250 MPa,
  N = (250/1215)^(1/b) = 706 286 cycles; at 1e5 cycles Sf = 314.489 MPa.
* Rainflow: ASTM E1049-85 (R2017) Sec. 5.4.4, Fig. 6 history
  -2, 1, -3, 5, -1, 3, -4, 4, -2 counts range 3: 0.5, 4: 1.5, 6: 0.5,
  8: 1.0, 9: 0.5 cycles. With N = (S/1000)^-3 the Miner sum is
  (0.5*27 + 1.5*64 + 0.5*216 + 512 + 0.5*729) / 1e9 = 1.094e-6. That history
  keeps residual half cycles, so it does not close on itself and no repeats to
  failure are reported for it.
"""

import json
import math

import pytest

from digitalmodel.fatigue.fatigue_margin import (
    fatigue_margin_screen,
    rainflow_miner_damage,
)

REL = 1e-6


def _base(**kw):
    args = dict(
        stress_amplitude_mpa=100.0,
        mean_stress_mpa=50.0,
        ultimate_strength_mpa=600.0,
        endurance_limit_mpa=300.0,
        kt=1.0,
        surface_and_size_factors={"ka": 0.8},
        cycles=1e7,
        yield_strength_mpa=400.0,
    )
    args.update(kw)
    return fatigue_margin_screen(**args)


@pytest.mark.parametrize("amplitude, mean, kt", [(350, 350, 1), (300, 300, 1), (300, 300, 3)])
def test_tensile_peak_reaches_ultimate_strength(amplitude, mean, kt):
    with pytest.raises(ValueError, match="Sut"):
        _base(stress_amplitude_mpa=amplitude, mean_stress_mpa=mean, kt=kt, notch_sensitivity=0)
    # Reversing the mean puts the large peak in compression.
    _base(stress_amplitude_mpa=amplitude, mean_stress_mpa=-mean, kt=kt)


def test_notched_peak_warns_of_local_yield_and_keeps_goodman_margin():
    # Shigley Ch. 6: Kf = 1 + 0.6 (3 - 1) = 2.2. The nominal peak is 145 MPa.
    result = fatigue_margin_screen(
        stress_amplitude_mpa=25, mean_stress_mpa=120, ultimate_strength_mpa=430,
        yield_strength_mpa=275, endurance_limit_mpa=172, kt=3, notch_sensitivity=0.6,
    )
    assert result["factor_of_safety"]["goodman"] == pytest.approx(1 / (55 / 172 + 264 / 430))
    assert result["factor_of_safety"]["goodman"] == pytest.approx(1.070984, abs=1e-6)
    # The 435 MPa elastic peak exceeds Sut 430 MPa but is checked only against
    # Sy; the nominal 145 MPa peak and the 264 MPa Kf mean are below Sut.
    assert result["elastic_peak_stress_mpa"] == 435
    assert result["infinite_life"] and result["life_cycles"] is None
    assert any("local yielding" in warning for warning in result["warnings"])


def test_notched_mean_reaching_sut_invalidates_goodman_correction():
    # The nominal peak is 300 MPa, but Kf x mean = 3 x 200 = Sut.
    with pytest.raises(ValueError, match="Sut"):
        _base(mean_stress_mpa=200, kt=3)


@pytest.mark.parametrize("history", [[0, 700, 0], [600, 600], [600]])
@pytest.mark.parametrize("correction", ["goodman", "gerber", "none"])
def test_history_peak_reaches_ultimate_strength(history, correction):
    with pytest.raises(ValueError, match="Sut"):
        rainflow_miner_damage(history, 3, 10000, ultimate_strength_mpa=600,
                              mean_stress_correction=correction)


def test_exact_goodman_endurance_boundary():
    # Se (1 - Sm / Sut) = 240 (1 - 65 / 600) = 214 MPa.
    at = _base(stress_amplitude_mpa=214, mean_stress_mpa=65)
    assert at["infinite_life"] and at["life_cycles"] is None
    assert not _base(stress_amplitude_mpa=214.001, mean_stress_mpa=65)["infinite_life"]


def test_mean_stress_factors_of_safety_match_hand_values():
    r = _base()
    assert r["corrected_endurance_limit_mpa"] == pytest.approx(240.0, rel=REL)
    fos = r["factor_of_safety"]
    assert fos["goodman"] == pytest.approx(2.0, rel=REL)
    assert fos["soderberg"] == pytest.approx(1.846154, rel=REL)
    assert fos["gerber"] == pytest.approx(2.310989, rel=REL)
    assert r["governing_criterion"] == "soderberg"
    assert r["governing_factor_of_safety"] == pytest.approx(1.846154, rel=REL)
    # first-cycle yield: 400 / (100 + 50)
    assert r["first_cycle_yield_factor_of_safety"] == pytest.approx(400 / 150, rel=REL)


def test_gerber_root_satisfies_its_parabola():
    r = _base(stress_amplitude_mpa=80.0, mean_stress_mpa=200.0)
    n = r["factor_of_safety"]["gerber"]
    assert n * 80.0 / 240.0 + (n * 200.0 / 600.0) ** 2 == pytest.approx(1.0, rel=1e-12)


def test_basquin_life_and_margin_at_given_cycles():
    r = _base(stress_amplitude_mpa=250.0, mean_stress_mpa=0.0, cycles=1e5)
    assert r["basquin"]["a_mpa"] == pytest.approx(1215.0, rel=REL)
    assert r["basquin"]["b"] == pytest.approx(-0.117394, rel=1e-5)
    assert r["life_cycles"] == pytest.approx(706286.4, rel=REL)
    assert r["fatigue_strength_at_cycles_mpa"] == pytest.approx(314.4890, rel=REL)
    assert r["margin_of_safety"] == pytest.approx(314.4890 / 250.0 - 1.0, rel=REL)


def test_below_endurance_limit_life_is_unbounded_and_json_safe():
    r = _base()
    assert r["life_cycles"] is None
    assert r["infinite_life"] is True
    # Goodman equivalent reversed stress 100 / (1 - 50/600) < 240 MPa
    assert r["equivalent_reversed_stress_mpa"] == pytest.approx(109.090909, rel=REL)
    json.dumps(r, allow_nan=False)
    assert r["review"] == {}


def test_kt_scales_both_stress_components():
    r = _base(kt=2.0)
    assert r["fatigue_stress_concentration_kf"] == 2.0
    assert r["factor_of_safety"]["goodman"] == pytest.approx(1.0, rel=REL)


def test_soderberg_not_established_without_yield():
    r = _base(yield_strength_mpa=None)
    assert r["factor_of_safety"]["soderberg"] is None
    assert any("Soderberg" in s for s in r["not_established"])
    assert r["governing_criterion"] == "goodman"


@pytest.mark.parametrize(
    "bad",
    [dict(stress_amplitude_mpa=-1.0), dict(ultimate_strength_mpa=0.0), dict(kt=0.5),
     dict(surface_and_size_factors={"ka": 1.5}), dict(cycles=0)],
)
def test_bad_inputs_refused(bad):
    with pytest.raises(ValueError):
        _base(**bad)


ASTM = [-2, 1, -3, 5, -1, 3, -4, 4, -2]


def test_rainflow_reproduces_astm_e1049_example_cycle_for_cycle():
    r = rainflow_miner_damage(ASTM, sn_slope_m=3.0, sn_intercept=1000.0,
                              mean_stress_correction="none")
    counts = {}
    for c in r["cycles"]:
        counts[c["range"]] = counts.get(c["range"], 0.0) + c["count"]
    assert counts == {3.0: 0.5, 4.0: 1.5, 6.0: 0.5, 8.0: 1.0, 9.0: 0.5}
    assert r["damage"] == pytest.approx(1.094e-6, rel=1e-12)
    # The standard's history leaves residual half cycles, so it does not close on
    # itself: the repeat count comes from the repeated-block damage, not from the
    # one-pass damage (Codex P2 on PR #8070). 1 / 1.094e-6 = 914 077 would be the
    # one-pass figure; counting the repeated block gives fewer repeats.
    assert r["block_closed"] is False
    assert r["steady_state_damage_per_block"] == pytest.approx(1.163e-6, rel=1e-12)
    assert r["equivalent_blocks_to_failure"] == pytest.approx(859845.287188, rel=1e-9)
    assert r["equivalent_blocks_to_failure"] < 1 / 1.094e-6
    assert sum(row["count"] for row in r["cycle_matrix"]) == pytest.approx(4.0)
    json.dumps(r, allow_nan=False)


def test_single_amplitude_matches_closed_form():
    # five reversals of +-100: two full cycles of range 200
    history = [-100, 100, -100, 100, -100]
    m, a = 4.0, 5000.0
    r = rainflow_miner_damage(history, sn_slope_m=m, sn_intercept=a,
                              mean_stress_correction="none")
    assert r["damage"] == pytest.approx(2.0 / (200.0 / a) ** (-m), rel=1e-12)


def test_goodman_correction_raises_range_for_tensile_mean():
    history = [0, 200, 0, 200, 0]  # range 200, mean 100
    r = rainflow_miner_damage(history, sn_slope_m=3.0, sn_intercept=1000.0,
                              ultimate_strength_mpa=600.0)
    s_eq = 200.0 / (1.0 - 100.0 / 600.0)
    assert r["cycles"][0]["corrected_range"] == pytest.approx(s_eq, rel=1e-12)
    assert r["damage"] == pytest.approx(2.0 * (s_eq / 1000.0) ** 3, rel=1e-12)


def test_goodman_correction_needs_ultimate_strength():
    with pytest.raises(ValueError, match="ultimate_strength_mpa"):
        rainflow_miner_damage(ASTM, sn_slope_m=3.0, sn_intercept=1000.0)


def test_constant_history_gives_zero_damage():
    r = rainflow_miner_damage([5, 5, 5], 3.0, 1000.0, mean_stress_correction="none")
    assert r["damage"] == 0.0
    assert r["repeats_to_failure"] is None
    assert math.isfinite(r["damage"])


# Codex review findings on PR #8070, fixed after it merged.

def test_gerber_is_continuous_as_the_mean_approaches_zero():
    """The subtractive form of the Gerber root cancels for a tiny positive mean
    and returned zero, which then governed. Reference: as sigma_m -> 0 the
    Gerber factor approaches Se / sigma_a = 240 / 100 = 2.4."""
    r = _base(mean_stress_mpa=1e-6)
    assert r["factor_of_safety"]["gerber"] == pytest.approx(2.4, rel=1e-6)
    assert r["governing_criterion"] != "gerber"
    for mean in (1e-12, 1e-9, 1e-6, 1e-3):
        n = _base(mean_stress_mpa=mean)["factor_of_safety"]["gerber"]
        assert 2.39 < n <= 2.4 + 1e-9


def test_elastic_peak_yield_uses_kt_not_kf():
    """With q = 0 the fatigue stresses carry Kf = 1, so a Langer check on them
    misses yielding. Kt = 3 on 100 +- 50 MPa gives an elastic peak of 450 MPa
    against Sy = 400 MPa, so the elastic factor is 400 / 450 = 0.888889."""
    r = _base(kt=3.0, notch_sensitivity=0.0)
    assert r["fatigue_stress_concentration_kf"] == 1.0
    assert r["elastic_peak_stress_mpa"] == pytest.approx(450.0, rel=REL)
    assert r["elastic_peak_yield_factor_of_safety"] == pytest.approx(400 / 450, rel=REL)
    assert any("elastic peak" in w for w in r["warnings"])


def test_langer_yield_factor_is_still_reported_on_the_fatigue_stresses():
    r = _base(kt=3.0, notch_sensitivity=0.0)
    assert r["first_cycle_yield_factor_of_safety"] == pytest.approx(400 / 150, rel=REL)


def test_repeats_come_from_the_repeated_block_when_it_does_not_close():
    """Concatenating an unclosed history creates boundary reversals, so the
    damage of one pass does not scale by the repeat count. For [0, 100, 50],
    m = 3 and a = 1000 the counted damage of n passes is 0.001 n - 0.0004375,
    so D = 1 corresponds to 1000.4375 equivalent blocks, not the 1777.78 that the
    one-pass damage of 0.0005625 would give."""
    r = rainflow_miner_damage([0, 100, 50], sn_slope_m=3.0, sn_intercept=1000.0,
                              mean_stress_correction="none")
    assert r["damage"] == pytest.approx(0.5 * 0.1 ** 3 + 0.5 * 0.05 ** 3, rel=1e-12)
    assert r["block_closed"] is False
    assert r["residual_half_cycles"] == 2
    assert r["steady_state_damage_per_block"] == pytest.approx(0.001, rel=1e-12)
    assert r["equivalent_blocks_to_failure"] == pytest.approx(1000.4375, rel=1e-12)
    assert any("does not close" in w for w in r["warnings"])


def test_repeated_block_damage_matches_a_counted_concatenation():
    history = [-2, 1, -3, 5, -1, 3, -4, 4, -2]
    one = rainflow_miner_damage(history, 3.0, 1000.0, mean_stress_correction="none")
    per_block = one["steady_state_damage_per_block"]
    for n in (2, 3, 5):
        many = rainflow_miner_damage(history * n, 3.0, 1000.0,
                                     mean_stress_correction="none")["damage"]
        expected = one["damage"] + (n - 1) * per_block
        assert many == pytest.approx(expected, rel=1e-12)


def test_a_single_loop_block_repeats_once_per_pass():
    """[0, 100, 0] counts as two half cycles of range 100 in one pass; repeated,
    each pass closes one full cycle of range 100, so N = (100/1000)^-3 = 1000
    passes reach D = 1."""
    r = rainflow_miner_damage([0, 100, 0], sn_slope_m=3.0, sn_intercept=1000.0,
                              mean_stress_correction="none")
    assert r["steady_state_damage_per_block"] == pytest.approx(1e-3, rel=1e-12)
    assert r["repeats_to_failure"] == pytest.approx(1000.0, rel=1e-12)


@pytest.mark.parametrize("cycles,intercept", [(1000, 1000), (27, 300)])
def test_unit_damage_stops_in_first_pass(cycles, intercept):
    # cycles * (100/intercept)^3 = 1. Even a precise sum of 27 rounded
    # contributions of (1/3)^3 can fall just short of unity.
    r = rainflow_miner_damage([0, 100] * cycles + [0] * 8000, 3, intercept, "none")
    assert r["damage"] == pytest.approx(1.0, abs=1e-15)
    assert r["repeats_to_failure"] is None
    assert any("first pass" in w for w in r["warnings"])


def test_equivalent_blocks_do_not_locate_failure_within_a_pass():
    history = [0, 100] * 3071 + [0] * 34817 + [100]
    r = rainflow_miner_damage(history, 3, 1600, "none")
    # Each cycle consumes 1/4096. The next 2049 samples add 1024.5 cycles.
    assert r["damage"] == 3071.5 / 4096
    assert r["repeats_to_failure"] is None
    assert r["equivalent_blocks_to_failure"] == 1 + 1024.5 / 3072
    assert any("within" in item for item in r["not_established"])


def test_failure_inside_the_first_pass_reports_no_repeat_count():
    """Extrapolating the affine repeated-block relation backwards gave a negative
    repeat count once the first pass alone passed unit damage (Codex P2 on #8104)."""
    r = rainflow_miner_damage([0, 90, -100, 50], 3, 50, ultimate_strength_mpa=100)
    assert r["damage"] > 1.0
    assert r["repeats_to_failure"] is None
    assert any("first pass" in w for w in r["warnings"])
    assert any("repeats to failure" in n for n in r["not_established"])


def test_closure_is_judged_by_the_repeated_damage_not_by_half_cycles():
    """The kernel leaves residual half cycles even for a block that repeats
    linearly, so half cycles alone must not mark a block unclosed (Codex P2
    on #8104). [0, 100, 0] repeats at exactly 1e-3 damage a pass."""
    r = rainflow_miner_damage([0, 100, 0], 3.0, 1000.0, mean_stress_correction="none")
    assert r["residual_half_cycles"] == 2
    assert r["block_closed"] is True
    assert r["steady_state_damage_per_block"] == pytest.approx(1e-3, rel=1e-12)
    assert r["repeats_to_failure"] == pytest.approx(1000.0, rel=1e-12)
    assert not any("does not close" in w for w in r["warnings"])


def test_a_long_linear_history_still_reports_its_repeat_count():
    history = [0, 100] + [0] * 1999
    r = rainflow_miner_damage(history, 3.0, 1000.0, mean_stress_correction="none")
    assert r["block_closed"] is True
    assert r["repeats_to_failure"] == pytest.approx(1000.0, rel=1e-9)


def test_an_unclosed_block_is_still_named_as_such():
    r = rainflow_miner_damage([0, 100, 50], 3.0, 1000.0, mean_stress_correction="none")
    assert r["block_closed"] is False
    assert any("does not close" in w for w in r["warnings"])
