"""Weld carbon equivalents and CET-method minimum preheat (aceengineer-website#546).

Reference values are the published formulas evaluated by hand in the comments,
not by calling the code under test.
"""

import math

import pytest

from digitalmodel.materials.weld_preheat import (
    carbon_equivalent_iiw,
    carbon_equivalent_cet,
    pcm,
    weld_preheat,
)

# Generic C-Mn structural steel composition, weight %.
COMP = {
    "C": 0.15, "Mn": 1.40, "Cr": 0.05, "Mo": 0.02, "V": 0.01,
    "Ni": 0.10, "Cu": 0.10, "Si": 0.30,
}


def test_ce_iiw_hand_value():
    # 0.15 + 1.40/6 + (0.05 + 0.02 + 0.01)/5 + (0.10 + 0.10)/15
    # = 0.15 + 0.233333 + 0.016 + 0.013333 = 0.412667
    assert carbon_equivalent_iiw(COMP) == pytest.approx(0.4126667, abs=1e-6)


def test_pcm_hand_value_without_boron():
    # 0.15 + 0.30/30 + (1.40 + 0.10 + 0.05)/20 + 0.10/60 + 0.02/15 + 0.01/10
    # = 0.15 + 0.010 + 0.0775 + 0.0016667 + 0.0013333 + 0.001 = 0.2415
    assert pcm(COMP) == pytest.approx(0.2415, abs=1e-9)


def test_pcm_boron_term_is_5b():
    assert pcm({**COMP, "B": 0.002}) == pytest.approx(0.2415 + 0.010, abs=1e-9)


def test_cet_hand_value():
    # 0.15 + (1.40 + 0.02)/10 + (0.05 + 0.10)/20 + 0.10/40 = 0.302
    assert carbon_equivalent_cet(COMP) == pytest.approx(0.302, abs=1e-9)


def test_preheat_hand_value():
    # Tp = 697 CET + 160 tanh(d/35) + 62 HD^0.35 + (53 CET - 32) Q - 328
    # CET 0.302, d 30 mm, HD 5 ml/100 g, Q 1.5 kJ/mm:
    # 210.494 + 111.165 + 108.901 - 23.991 - 328 = 78.569 degC
    r = weld_preheat(COMP, plate_thickness_mm=30.0, heat_input_kj_per_mm=1.5,
                     diffusible_hydrogen_ml_per_100g=5.0)
    assert r.min_preheat_c == pytest.approx(78.569, abs=1e-3)
    assert r.cet == pytest.approx(0.302, abs=1e-9)
    assert r.ce_iiw == pytest.approx(0.4126667, abs=1e-6)
    assert r.pcm == pytest.approx(0.2415, abs=1e-9)
    assert r.terms_c["thickness"] == pytest.approx(160.0 * math.tanh(30.0 / 35.0))
    assert sum(r.terms_c.values()) - 328.0 == pytest.approx(r.min_preheat_c)
    assert r.within_validity is True
    assert r.warnings == ()
    assert "not established" in r.interpass_range


def test_preheat_rises_with_hydrogen_and_thickness_falls_with_heat_input():
    base = dict(composition=COMP, plate_thickness_mm=30.0, heat_input_kj_per_mm=1.5,
                diffusible_hydrogen_ml_per_100g=5.0)
    t0 = weld_preheat(**base).min_preheat_c
    assert weld_preheat(**{**base, "diffusible_hydrogen_ml_per_100g": 10.0}).min_preheat_c > t0
    assert weld_preheat(**{**base, "plate_thickness_mm": 60.0}).min_preheat_c > t0
    assert weld_preheat(**{**base, "heat_input_kj_per_mm": 2.5}).min_preheat_c < t0


def test_out_of_range_inputs_warn_not_clip():
    hi = {**COMP, "C": 0.20, "Mn": 1.60, "Cr": 0.5, "Mo": 0.5}
    r = weld_preheat(hi, plate_thickness_mm=100.0, heat_input_kj_per_mm=1.5,
                     diffusible_hydrogen_ml_per_100g=5.0)
    assert r.within_validity is False
    text = " ".join(r.warnings)
    assert "plate_thickness_mm" in text
    assert "CE(IIW)" in text  # 0.20 + 1.6/6 + 1.01/5 + 0.2/15 = 0.68 > 0.45
    # The formula is still evaluated at the given thickness (no clipping).
    assert r.terms_c["thickness"] == pytest.approx(160.0 * math.tanh(100.0 / 35.0))


def test_composition_limit_warning():
    r = weld_preheat({**COMP, "Ni": 3.0}, plate_thickness_mm=30.0,
                     heat_input_kj_per_mm=1.5, diffusible_hydrogen_ml_per_100g=5.0)
    assert any("Ni" in w for w in r.warnings)
    assert r.within_validity is False


@pytest.mark.parametrize("bad", [
    {"C": 0.15},  # Mn and others missing: no hidden zero defaults
    {**COMP, "C": -0.1},
    {**COMP, "C": float("nan")},
    {**COMP, "Zr": 0.01},
])
def test_rejects_bad_composition(bad):
    with pytest.raises(ValueError):
        weld_preheat(bad, plate_thickness_mm=30.0, heat_input_kj_per_mm=1.5,
                     diffusible_hydrogen_ml_per_100g=5.0)


@pytest.mark.parametrize("kw", [
    {"plate_thickness_mm": 0.0},
    {"heat_input_kj_per_mm": -1.0},
    {"diffusible_hydrogen_ml_per_100g": 0.0},
    {"method": "aws-d1.1-annex-h"},
])
def test_rejects_bad_inputs(kw):
    args = dict(composition=COMP, plate_thickness_mm=30.0, heat_input_kj_per_mm=1.5,
                diffusible_hydrogen_ml_per_100g=5.0)
    args.update(kw)
    with pytest.raises(ValueError):
        weld_preheat(**args)


def test_notes_name_omitted_boron_and_unchecked_elements():
    r = weld_preheat(COMP, plate_thickness_mm=30.0, heat_input_kj_per_mm=1.5,
                     diffusible_hydrogen_ml_per_100g=5.0)
    assert any("5 B term" in n for n in r.notes)
    assert any("Nb, Ti" in n for n in r.notes)


def test_interpass_minimum_rounds_up():
    # Dillinger CET formula, CET = 0.282.
    result = weld_preheat(dict(COMP, C=.13, B=0, Nb=0, Ti=0), 20, 1.5, 5)
    assert result.min_preheat_c == pytest.approx(34.4991, abs=.001)
    assert "minimum 35 degC" in result.interpass_range
