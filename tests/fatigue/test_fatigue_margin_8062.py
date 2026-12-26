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
  (0.5*27 + 1.5*64 + 0.5*216 + 512 + 0.5*729) / 1e9 = 1.094e-6.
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
    assert r["repeats_to_failure"] == pytest.approx(1 / 1.094e-6, rel=1e-12)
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
