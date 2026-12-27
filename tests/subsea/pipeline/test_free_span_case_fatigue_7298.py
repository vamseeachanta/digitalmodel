"""Fatigue screen of a free-span case spec with eta and gamma_f (#7298).

DNV-RP-F105 (February 2006), read from the public PDF:

- Sec. 2.4.1: the fatigue criterion is eta * T_life >= T_exposure.
- Table 2-2 (p. 18): eta = 0.5 for safety class normal.
- Table 2-3 (p. 18): gamma_f = 1.1 for a well-defined span, safety class
  normal; the table comments apply gamma_f to the natural frequency (fn/gamma_f).
- Sec. 4.3.4 and 4.4 guidance notes: the response amplitude is read at the
  design reduced velocity V_Rd = V_R * gamma_f.
- Sec. 2.6.2: D_fat = T_exposure * sum f_v (gamma_s S(gamma_f, gamma_k, gamma_on))^m / a;
  gamma_f enters the stress range, not the cycle rate f_v (Sec. 4.2.3: f_v = fn).

Pipe, span, gap, current, exposure and S-N class are assumed caller inputs.
"""
import copy

import pytest

from digitalmodel.subsea.pipeline.free_span import FreespanVIVFatigue
from digitalmodel.subsea.pipeline.free_span.span_cases import (
    _span_input,
    evaluate_case,
    expand_cases,
    fatigue_screen_case,
    submerged_weight_n_per_m,
)
from digitalmodel.subsea.pipeline.free_span.span_fatigue_damage import SpanFatigueDamage

SECONDS_PER_YEAR = 3.15576e7
OD, WT = 0.3239, 0.0159


def _case(span=40.0, current=0.6):
    return expand_cases(pipes=[{"name": "p1", "od_m": OD, "wt_m": WT}],
                        span_lengths_m=[span], gaps_m=[0.5],
                        current_velocities_ms=[current])[0]


def _screen(case, span_type="well_defined", years=20.0):
    return fatigue_screen_case(case, span_type=span_type, exposure_years=years,
                               sn_curve_class="F", sn_environment="seawater_cp")


def test_criteria_are_the_catalogue_eta_and_gamma_f():
    out = _screen(_case())
    assert out["criteria"]["eta"]["value"] == 0.5
    assert "Table 2-2" in out["criteria"]["eta"]["source"]
    assert out["criteria"]["gamma_f"]["value"] == 1.1
    assert "Table 2-3" in out["criteria"]["gamma_f"]["source"]
    assert out["status"] == "incomplete"


def test_design_reduced_velocity_is_vr_times_gamma_f():
    case = _case()
    fn = evaluate_case(case)
    out = _screen(case)
    vr_cf = 0.6 / (fn["fn_CF_hz"] * OD)
    vr_il = 0.6 / (fn["fn_IL_hz"] * OD)
    assert out["design_reduced_velocity_CF"] == pytest.approx(vr_cf * 1.1, rel=1e-12)
    assert out["design_reduced_velocity_IL"] == pytest.approx(vr_il * 1.1, rel=1e-12)


def test_cycle_rate_is_the_unfactored_natural_frequency():
    case = _case()
    fn = evaluate_case(case)
    out = _screen(case)
    inp = _span_input(case)
    assert out["cf_stress_range_mpa"] > 0.0
    d_il = SpanFatigueDamage(inp, fn["fn_IL_hz"], out["il_stress_range_mpa"]).damage_per_year()
    d_cf = SpanFatigueDamage(inp, fn["fn_CF_hz"], out["cf_stress_range_mpa"]).damage_per_year()
    assert out["damage_per_year"] == pytest.approx(d_il + d_cf, rel=1e-12)
    n_cf = SpanFatigueDamage(inp, fn["fn_CF_hz"], 1.0).allowable_cycles(out["cf_stress_range_mpa"])
    assert d_cf == pytest.approx(fn["fn_CF_hz"] * SECONDS_PER_YEAR / n_cf, rel=1e-12)


def test_gamma_f_one_matches_the_existing_assessment():
    case = _case()
    out = _screen(case, span_type="very_well_defined")
    ref = FreespanVIVFatigue(_span_input(case), submerged_weight_n_per_m(case),
                             alpha=1.0, KC=0.0).assess()
    assert out["criteria"]["gamma_f"]["value"] == 1.0
    assert out["damage_per_year"] == pytest.approx(ref.damage_per_year, rel=1e-12)
    assert out["cf_stress_range_mpa"] == pytest.approx(ref.cf_stress_mpa, rel=1e-12)


def test_fatigue_criterion_eta_t_life_against_t_exposure():
    out = _screen(_case(), years=20.0)
    damage = out["damage_per_year"] * 20.0
    assert out["exposure_damage"] == pytest.approx(damage, rel=1e-12)
    assert out["utilisation"] == pytest.approx(damage / 0.5, rel=1e-12)
    life = 1.0 / out["damage_per_year"]
    assert out["fatigue_life_years"] == pytest.approx(life, rel=1e-12)
    assert out["meets_fatigue_criterion"] is (0.5 * life >= 20.0)


def test_no_response_gives_no_damage_and_meets_the_criterion():
    out = _screen(_case(span=10.0, current=0.05))
    assert out["damage_per_year"] == 0.0
    assert out["meets_fatigue_criterion"] is True


@pytest.mark.parametrize("kwargs", [
    {"span_type": "unknown"},
    {"exposure_years": 0.0},
    {"exposure_years": float("nan")},
    {"exposure_years": True},
    {"sn_environment": "fresh_water"},
    {"sn_curve_class": ""},
])
def test_refuses_bad_inputs(kwargs):
    args = {"span_type": "well_defined", "exposure_years": 20.0,
            "sn_curve_class": "F", "sn_environment": "seawater_cp", **kwargs}
    with pytest.raises(ValueError):
        fatigue_screen_case(_case(), **args)


def test_case_is_not_changed():
    case = _case()
    before = copy.deepcopy(case)
    _screen(case)
    assert case == before


def test_coating_and_csf_gaps_are_carried_as_in_evaluate_case():
    coated = expand_cases(
        pipes=[{"name": "p1", "od_m": OD, "wt_m": WT,
                "coatings": [{"name": "concrete", "thickness_m": 0.05,
                              "density_kgm3": 3040.0}]}],
        span_lengths_m=[40.0], gaps_m=[0.5], current_velocities_ms=[0.6])[0]
    stiff = copy.deepcopy(coated)
    stiff["geometry"]["concrete_stiffness_factor"] = 0.3
    for case in (coated, stiff):
        gaps = _screen(case)["gaps"]
        for gap in evaluate_case(case)["gaps"]:
            assert gap in gaps
    assert "field-joint bending stress" in " ".join(_screen(stiff)["gaps"])
    assert "Sec. 6.2" not in " ".join(_screen(_case())["gaps"])
