"""Follow-up to #7338 (after-merge read): zero-demand sliding and the governing mode."""
import math

import numpy as np
import pytest

from digitalmodel.geotechnical.mudmat_vhm import (
    FACTORED_SLIDES_NOTE, SLIDES_NOTE, evaluate_case, expand_cases)

CLAY = {"name": "c", "status": "synthetic", "condition": "undrained",
        "submerged_unit_weight_kn_m3": 6.0, "undrained_shear_strength_kpa": 20.0}
SAND = {"name": "s", "status": "synthetic", "condition": "drained",
        "submerged_unit_weight_kn_m3": 9.0, "friction_angle_deg": 30.0}
SAND_SMOOTH = {**SAND, "interface_friction_angle_deg": 0.0}
FACTORS = {"bearing": 1.5, "sliding": 1.3, "source": "illustrative factors, not a code value"}


def _case(soil, vertical, horizontal, moment=0.0, **extra):
    load = {"name": "x", "vertical_kn": vertical, "horizontal_kn": horizontal,
            "moment_knm": moment}
    case = expand_cases(widths_m=[5.0], lengths_m=[5.0], embedments_m=[0.0],
                        soil_profiles=[soil], load_cases=[load])[0]
    return {**case, **extra}


# --- review point 1: no horizontal load means no sliding -----------------------------

def test_zero_horizontal_load_on_zero_sliding_resistance_does_not_slide():
    # Drained, c' = 0, delta = 0: H_slide = V tan 0 = 0. With H = 0 the base cannot slide.
    # Bearing: Nq = e^(pi tan 30) tan^2 60 = 18.401, Ngamma = 1.5 (Nq - 1) tan 30 = 15.07,
    # s_gamma = 0.6, V_ult = 0.5 * 9 * 5 * 15.07 * 0.6 * 25 = 5086.06; 100 / 5086.06 = 0.01966.
    out = evaluate_case(_case(SAND_SMOOTH, 100.0, 0.0))
    assert out["sliding_utilisation"] == 0.0
    assert out["bearing_utilisation"] == pytest.approx(100.0 / 5086.06, rel=1e-5)
    assert out["status"] == "pass"
    assert out["governing"] == "bearing"


@pytest.mark.parametrize("zero", [0, 0.0, np.int64(0), np.float32(0.0)])
def test_zero_horizontal_load_any_real_type(zero):
    out = evaluate_case(_case(SAND_SMOOTH, 100.0, zero))
    assert out["sliding_utilisation"] == 0.0 and out["status"] == "pass"


def test_zero_horizontal_load_factored_does_not_slide():
    out = evaluate_case(_case(SAND_SMOOTH, 100.0, 0.0, resistance_factors=FACTORS))
    assert out["sliding_utilisation_factored"] == 0.0
    assert out["bearing_utilisation_factored"] == pytest.approx(1.5 * 100.0 / 5086.06, rel=1e-5)
    assert out["status_factored"] == "pass"


def test_zero_capacity_with_zero_horizontal_load_fails_on_bearing():
    # su = 0: no bearing and no sliding resistance. H = 0 cannot slide; bearing fails.
    out = evaluate_case(_case({**CLAY, "undrained_shear_strength_kpa": 0.0}, 100.0, 0.0))
    assert out["sliding_utilisation"] == 0.0
    assert out["bearing_utilisation"] == math.inf
    assert out["status"] == "fail" and out["governing"] == "bearing"


# --- review point 2: a base that slides is governed by sliding -------------------------

@pytest.mark.parametrize("soil, horizontal, sliding", [
    # Clay: A su = 25 * 20 = 500 kN; 510 / 500 = 1.02.
    (CLAY, 510.0, 1.02),
    # Sand: V tan 30 = 100 * 0.57735 = 57.735 kN; 60 / 57.735 = 1.03923.
    (SAND, 60.0, 60.0 / (100.0 * math.tan(math.radians(30.0)))),
])
def test_sliding_base_is_governed_by_sliding(soil, horizontal, sliding):
    out = evaluate_case(_case(soil, 100.0, horizontal))
    assert out["sliding_utilisation"] == pytest.approx(sliding, rel=1e-12)
    assert out["governing"] == "sliding"
    assert math.isnan(out["bearing_utilisation"])
    assert out["status"] == "fail"
    assert any("slides" in note for note in out["notes"])


def test_governing_matches_calculator_slide_note():
    # Whenever the calculator notes that the base slides, governing must say sliding.
    for soil, h in ((CLAY, 500.0 * (1 + 1e-6)), (SAND, 57.8), (CLAY, 499.0), (SAND, 57.0)):
        out = evaluate_case(_case(soil, 100.0, h))
        # The calculator's own note, not the SLIDES_NOTE that evaluate_case appends.
        slides = any("slides" in note for note in out["notes"] if note != SLIDES_NOTE)
        assert slides == (out["governing"] == "sliding" and math.isnan(out["bearing_utilisation"]))


def test_at_the_sliding_limit_still_passes():
    out = evaluate_case(_case(CLAY, 100.0, 500.0))
    assert out["sliding_utilisation"] == 1.0
    assert math.isfinite(out["bearing_utilisation"])
    assert out["status"] == "pass"


def test_sliding_base_factored_bearing_not_applicable():
    # gamma_s H = 1.3 * 400 = 520 > 500 kN: the factored base slides.
    out = evaluate_case(_case(CLAY, 100.0, 400.0, resistance_factors=FACTORS))
    assert out["status"] == "pass"  # unfactored: 400 / 500 = 0.8
    assert out["sliding_utilisation_factored"] == pytest.approx(520.0 / 500.0, rel=1e-12)
    assert math.isnan(out["bearing_utilisation_factored"])
    assert out["status_factored"] == "fail"
    assert FACTORED_SLIDES_NOTE in out["notes"]


@pytest.mark.parametrize("vertical", [2000.0, 2200.0, np.int32(2000)])
def test_factored_slide_noted_when_unfactored_governing_is_bearing(vertical):
    # Unfactored: H / (A su) = 400 / (25 * 20) = 0.8 < 1, and bearing governs.
    # Factored: gamma_s H = 1.3 * 400 = 520 > 500 kN, so the factored base slides:
    # bearing_utilisation_factored is nan and the notes say so, while governing stays
    # the unfactored mode.
    out = evaluate_case(_case(CLAY, vertical, 400.0, resistance_factors=FACTORS))
    assert out["sliding_utilisation"] == pytest.approx(0.8, rel=1e-12)
    assert out["governing"] == "bearing"
    assert 0.8 < out["bearing_utilisation"] <= 1.0
    assert SLIDES_NOTE not in out["notes"]
    assert out["sliding_utilisation_factored"] == pytest.approx(1.04, rel=1e-12)
    assert math.isnan(out["bearing_utilisation_factored"])
    assert out["status_factored"] == "fail"
    assert out["notes"].count(FACTORED_SLIDES_NOTE) == 1


def test_factored_within_sliding_resistance_has_no_factored_note():
    # gamma_s H = 1.3 * 300 = 390 <= 500 kN: no factored slide.
    out = evaluate_case(_case(CLAY, 2000.0, 300.0, resistance_factors=FACTORS))
    assert math.isfinite(out["bearing_utilisation_factored"])
    assert FACTORED_SLIDES_NOTE not in out["notes"]


def test_unfactored_case_has_no_factored_note():
    out = evaluate_case(_case(CLAY, 100.0, 510.0))
    assert FACTORED_SLIDES_NOTE not in out["notes"]


def test_sliding_base_with_torsion_still_fails():
    # Torsion utilisation is compared with the sliding utilisation when bearing is n/a.
    case = _case(CLAY, 100.0, 510.0)
    out = evaluate_case({**case, "load_case": {**case["load_case"], "torsion_knm": 10.0}})
    assert out["status"] == "fail"
    assert out["governing"] in ("sliding", "sliding with torsion")
    assert out["torsion_sliding_utilisation"] > 0.0


# --- the input domain still refuses unusual values -------------------------------------

@pytest.mark.parametrize("bad", [math.nan, None, True, np.bool_(False), np.timedelta64(1, "s"),
                                 1 + 0j, "0", np.ma.masked])
def test_horizontal_load_domain(bad):
    case = _case(SAND_SMOOTH, 100.0, 0.0)
    case["load_case"] = {**case["load_case"], "horizontal_kn": bad}
    with pytest.raises((TypeError, ValueError)):
        evaluate_case(case)


def test_missing_horizontal_key_refused():
    case = _case(SAND_SMOOTH, 100.0, 0.0)
    load = dict(case["load_case"])
    del load["horizontal_kn"]
    with pytest.raises(KeyError):
        evaluate_case({**case, "load_case": load})
