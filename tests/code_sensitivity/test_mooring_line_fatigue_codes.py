"""code_sensitivity: mooring line tension fatigue, API RP 2SK (2005) against DNV-OS-E301 (#5703).

Worked case: 84 mm studless chain, tension range 100 kN, 1e6 cycles per year, 20 years.
Hand working:
- API RP 2SK (2005) 6.2.1, Table 3 (p. 25): RBS = ORQ of 84 mm = 0.0211 x 84^2 x (44 - 0.08 x 84)
  = 5550.306 kN; R = 100 / 5550.306 = 0.0180170; N = 316 R^-3 = 5.40304e7; D = 2e7 / N = 0.370162;
  utilisation = 3 D = 1.110487 (7.5, p. 31).
- DNV-OS-E301 (2008/2009) F102, F201, Table F1 (p. 36): A = 2 pi 84^2 / 4 = 11083.54 mm2;
  s = 100e3 / A = 9.022389 MPa; N = 6.0e10 s^-3 = 8.16933e7; D = 0.244818.
  d_F = 0.9: gamma_F = 5 + 3 (0.9 - 0.8) / 0.2 = 6.5 (F402, p. 38); utilisation = 1.591317.
  Inspected ashore: gamma_F = 3 (F404); utilisation = 0.734454.
"""

import pytest

from digitalmodel.code_sensitivity import REGISTRY, code_sensitivity
from digitalmodel.code_sensitivity.mooring_line_fatigue import API, E301_2009, E301_2018, gamma_f_e301_2009
from digitalmodel.mooring_fatigue.curves import MOORING_CURVES

MODULE = "mooring_line_fatigue"
CASE = dict(component="studless_chain", diameter_mm=84.0, tension_range_kn=100.0, cycles_per_year=1.0e6,
            service_life_years=20.0)


def test_registered():
    assert MODULE in REGISTRY
    assert [c.code for c in REGISTRY[MODULE].codes] == [API, E301_2009, E301_2018]


def test_worked_case_not_inspected():
    r = code_sensitivity(MODULE, {**CASE, "adjacent_damage_ratio": 0.9}, API)
    api, e301, e2018 = r["codes"]
    assert api["steps"]["reference breaking strength"]["value"] == pytest.approx(5550.306048, rel=1e-9)
    assert api["steps"]["cycles to failure"]["value"] == pytest.approx(5.40304e7, rel=1e-5)
    assert api["value"] == pytest.approx(1.110487, rel=1e-6)
    assert api["verdict"] is False
    assert e301["steps"]["load variable"]["value"] == pytest.approx(9.022389, rel=1e-6)
    assert e301["steps"]["fatigue safety factor"]["value"] == pytest.approx(6.5)
    assert e301["value"] == pytest.approx(1.591317, rel=1e-6)
    assert e2018["available"] is False and "gamma_f_dnvgl_2018" in e2018["reason"]


def test_worked_case_inspected_ashore():
    r = code_sensitivity(MODULE, {**CASE, "inspected_ashore": True, "gamma_f_dnvgl_2018": 3.0}, API)
    _, e301, e2018 = r["codes"]
    assert e301["value"] == pytest.approx(0.734454, rel=1e-6)
    assert e301["verdict"] is True
    assert "F404" in e301["basis"]
    assert e2018["value"] == pytest.approx(e301["value"], rel=1e-12)  # same curve, same factor


@pytest.mark.parametrize("d_f,gamma", [(0.0, 5.0), (0.8, 5.0), (0.9, 6.5), (1.0, 8.0)])
def test_gamma_f_f402(d_f, gamma):
    assert gamma_f_e301_2009(d_f, False) == pytest.approx(gamma)


def test_e301_without_damage_ratio_is_not_available():
    r = code_sensitivity(MODULE, CASE, API)
    assert r["codes"][1]["available"] is False and "F402" in r["codes"][1]["reason"]


def test_connecting_link_api_only():
    """API RP 2SK (2005) Table 3, p. 25: Baldt and Kenter connecting link M = 3.0, K = 178."""
    curve = MOORING_CURVES["API-RP-2SK:connecting_link"]
    assert (curve.m, curve.intercept, curve.clause) == (3.0, 178.0, "6.2.1, Table 3")
    r = code_sensitivity(MODULE, {**CASE, "component": "connecting_link", "inspected_ashore": True}, API)
    assert r["codes"][0]["value"] == pytest.approx(1.971426, rel=1e-6)
    assert r["codes"][1]["available"] is False and "F202" in r["codes"][1]["reason"]


def test_spiral_rope():
    """100 mm spiral rope, MBS 10000 kN, L_m = 0.3, range 1000 kN: API K = 10^(3.25 - 3.43 x 0.3)."""
    case = dict(component="spiral_rope", diameter_mm=100.0, tension_range_kn=1000.0, cycles_per_year=1.0e6,
                service_life_years=20.0, mbs_kn=10000.0, mean_load_ratio=0.3, inspected_ashore=True)
    r = code_sensitivity(MODULE, case, API)
    assert r["codes"][0]["value"] == pytest.approx(3.214780, rel=1e-6)
    assert r["codes"][1]["value"] == pytest.approx(4.479927, rel=1e-6)


def test_rope_needs_mbs_for_api():
    case = {**CASE, "component": "stranded_rope", "inspected_ashore": True}
    r = code_sensitivity(MODULE, case, E301_2009)
    assert r["codes"][0]["available"] is False and "mbs_kn" in r["codes"][0]["reason"]


@pytest.mark.parametrize("bad", [dict(component="wire"), dict(diameter_mm=0.0), dict(adjacent_damage_ratio=1.2),
                                 dict(inspected_ashore="no"), dict(mean_load_ratio=1.0)])
def test_bad_inputs_are_refused(bad):
    with pytest.raises(ValueError):
        code_sensitivity(MODULE, {**CASE, **bad}, API)


@pytest.mark.parametrize("mean", [.01, .99])
def test_rope_extrema_outside_tension_domain(mean):
    # Mean +/- half range gives -200 or 5200 kN against [0, 5000].
    case = dict(CASE, component="stranded_rope", mbs_kn=5000, tension_range_kn=500,
                cycles_per_year=100, mean_load_ratio=mean, adjacent_damage_ratio=.9)
    with pytest.raises(ValueError, match="tension"):
        code_sensitivity(MODULE, case, API)


@pytest.mark.parametrize("code", [API, E301_2009])
def test_rope_range_above_mbs_refused_without_mean(code):
    # 5,200 kN range against 5,000 kN MBS: mean +/- 2,600 kN cannot stay in [0, 5,000] for any mean.
    case = dict(CASE, component="stranded_rope", mbs_kn=5000, tension_range_kn=5200, cycles_per_year=1,
                adjacent_damage_ratio=.9)
    with pytest.raises(ValueError, match="exceeds mbs_kn"):
        code_sensitivity(MODULE, case, code)


def test_rope_range_equal_to_mbs_still_runs_without_mean():
    # Range = MBS fits with mean 2,500 kN, so the missing mean leaves API unavailable, not refused.
    case = dict(CASE, component="stranded_rope", mbs_kn=5000, tension_range_kn=5000, cycles_per_year=1,
                adjacent_damage_ratio=.9)
    api = code_sensitivity(MODULE, case, E301_2009)["codes"][0]
    assert api["available"] is False

def test_factor_cannot_reduce_unfactored_damage():
    case = dict(CASE, tension_range_kn=180, adjacent_damage_ratio=.9, gamma_f_dnvgl_2018=.5)
    with pytest.raises(ValueError, match="gamma_f_dnvgl_2018"):
        code_sensitivity(MODULE, case, E301_2018)


def test_incompatible_load_and_intercept_units_are_separate():
    api, e301, _ = code_sensitivity(MODULE, dict(CASE, adjacent_damage_ratio=.9), E301_2009)["codes"]
    assert api["steps"]["tension range ratio"]["value"] == pytest.approx(100 / 5550.306048)
    assert e301["steps"]["load variable"]["value"] == pytest.approx(9.022389)
    assert not {"curve intercept", "load variable"} & {d["step"] for d in api["differences"]}


def test_direct_runner_rejects_text_inspection():
    from digitalmodel.code_sensitivity.mooring_line_fatigue import run_e301_2009

    with pytest.raises(ValueError, match="inspected_ashore"):
        run_e301_2009(dict(CASE, adjacent_damage_ratio=.9, inspected_ashore="False"))
