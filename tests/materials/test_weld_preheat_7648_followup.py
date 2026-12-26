"""Follow-up to #7648 (after-merge read): boundary flags, the boron limit and
the input domain of the weld preheat functions.

Exact values are worked with fractions in the comments, not by calling the code.
"""

import datetime
from decimal import Decimal
from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.materials.weld_preheat import (
    CET_COMPOSITION_LIMITS,
    REFERENCES,
    carbon_equivalent_cet,
    carbon_equivalent_iiw,
    pcm,
    weld_preheat,
)

COMP = {
    "C": 0.15, "Mn": 1.40, "Cr": 0.05, "Mo": 0.02, "V": 0.01,
    "Ni": 0.10, "Cu": 0.10, "Si": 0.30,
}
# Exact CET = 0.06 + 1.38/10 + 0.04/20 = 0.06 + 0.138 + 0.002 = 0.200.
CET_AT_LOW_WALL = {"C": 0.06, "Mn": 1.38, "Cr": 0.04, "Mo": 0, "V": 0, "Ni": 0, "Cu": 0, "Si": 0.2}
# Exact CE(IIW) = 0.09 + 1.84/6 + 0.16/5 + 0.32/15 = 0.09 + 0.306667 + 0.032 + 0.021333 = 0.450.
CE_AT_FLAG = {"C": 0.09, "Mn": 1.84, "Cr": 0.16, "Mo": 0, "V": 0, "Ni": 0.32, "Cu": 0, "Si": 0.2}


def _run(comp, d=30.0, q=1.5, hd=5.0):
    return weld_preheat(comp, plate_thickness_mm=d, heat_input_kj_per_mm=q,
                        diffusible_hydrogen_ml_per_100g=hd)


def test_wall_compositions_are_exact_in_fractions():
    f = {k: Fraction(str(v)) for k, v in CET_AT_LOW_WALL.items()}
    assert f["C"] + (f["Mn"] + f["Mo"]) / 10 + (f["Cr"] + f["Cu"]) / 20 + f["Ni"] / 40 == Fraction(1, 5)
    g = {k: Fraction(str(v)) for k, v in CE_AT_FLAG.items()}
    assert g["C"] + g["Mn"] / 6 + (g["Cr"] + g["Mo"] + g["V"]) / 5 + (g["Ni"] + g["Cu"]) / 15 == Fraction(9, 20)


def test_cet_exactly_020_is_inside_the_method_range():
    r = _run(CET_AT_LOW_WALL)
    assert r.within_validity is True
    assert r.warnings == ()


def test_ce_iiw_exactly_045_is_not_above_the_flag():
    r = _run(CE_AT_FLAG)
    assert not any("CE(IIW)" in w for w in r.warnings)


def test_ce_iiw_just_above_045_is_flagged():
    # C 0.091 instead of 0.09: CE = 0.451 > 0.45.
    r = _run({**CE_AT_FLAG, "C": 0.091})
    assert any("CE(IIW)" in w for w in r.warnings)


def test_cet_just_below_020_is_outside_the_range():
    # C 0.059: CET = 0.199 < 0.20.
    r = _run({**CET_AT_LOW_WALL, "C": 0.059})
    assert r.within_validity is False
    assert any(w.startswith("cet") for w in r.warnings)


def test_boron_limit_is_0005():
    assert CET_COMPOSITION_LIMITS["B"] == (0.0, 0.005)


@pytest.mark.parametrize("b", [0.006, 0.01, 0.1])
def test_boron_above_0005_is_outside_the_composition_range(b):
    r = _run({**COMP, "B": b})
    assert r.within_validity is False
    assert any(w.startswith("B =") for w in r.warnings)


def test_boron_at_0005_is_inside():
    r = _run({**COMP, "B": 0.005})
    assert r.within_validity is True
    assert r.warnings == ()


def test_note_names_boron_as_unchecked_when_absent():
    r = _run(COMP)
    assert any("B, Nb, Ti not given" in n for n in r.notes)
    r = _run({**COMP, "B": 0.001})
    assert any(n.startswith("Nb, Ti not given") for n in r.notes)


def test_iiw_document_numbers_are_marked_assumed():
    for ref in REFERENCES:
        if "IX-535-67" in ref or "IX-576-68" in ref:
            assert "(document number assumed)" in ref


def test_numpy_integer_and_exact_inputs_are_accepted():
    # Same golden case as test_weld_preheat.py: Tp = 78.569 degC.
    r = _run({k: np.float64(v) for k, v in COMP.items()}, d=np.int64(30), q=Fraction(3, 2), hd=np.int32(5))
    assert r.min_preheat_c == pytest.approx(78.569, abs=1e-3)
    r = _run({**COMP, "Mo": np.int64(0)}, d=Decimal("30"), q=np.float32(1.5), hd=5)
    assert r.within_validity is True


BAD_SCALARS = [
    True, np.bool_(True), None, float("nan"), np.nan, float("inf"),
    np.timedelta64(30, "s"), np.datetime64("2026-01-01"), datetime.timedelta(seconds=30),
    datetime.datetime(2026, 1, 1), 30 + 0j, np.complex128(30), "30", "thirty",
    np.ma.masked, np.ma.array(30.0, mask=True),
]


@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
@pytest.mark.parametrize("arg", ["plate_thickness_mm", "heat_input_kj_per_mm",
                                 "diffusible_hydrogen_ml_per_100g"])
def test_bad_scalar_inputs_are_refused(arg, bad):
    args = dict(composition=COMP, plate_thickness_mm=30.0, heat_input_kj_per_mm=1.5,
                diffusible_hydrogen_ml_per_100g=5.0)
    args[arg] = bad
    with pytest.raises((TypeError, ValueError)):
        weld_preheat(**args)


@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
@pytest.mark.parametrize("element", ["C", "Si", "B"])
@pytest.mark.parametrize("fn", [carbon_equivalent_iiw, pcm, carbon_equivalent_cet])
def test_bad_element_values_are_refused(fn, element, bad):
    with pytest.raises((TypeError, ValueError)):
        fn({**COMP, element: bad})
    with pytest.raises((TypeError, ValueError)):
        _run({**COMP, element: bad})


@pytest.mark.parametrize("fn", [carbon_equivalent_iiw, pcm, carbon_equivalent_cet])
@pytest.mark.parametrize("element", ["C", "Mn", "Cr", "Mo", "V", "Ni", "Cu", "Si"])
def test_missing_element_is_refused(fn, element):
    comp = {k: v for k, v in COMP.items() if k != element}
    with pytest.raises(ValueError, match="missing"):
        fn(comp)


@pytest.mark.parametrize("bad", [None, [], "C 0.15", 0.15])
def test_composition_not_a_mapping_is_refused(bad):
    with pytest.raises(ValueError):
        _run(bad)


@pytest.mark.parametrize("value", [-1e-9, 100.0, 150.0])
def test_element_outside_0_to_100_is_refused(value):
    with pytest.raises(ValueError):
        _run({**COMP, "Ni": value})


@pytest.mark.parametrize("arg", ["plate_thickness_mm", "heat_input_kj_per_mm",
                                 "diffusible_hydrogen_ml_per_100g"])
@pytest.mark.parametrize("value", [0.0, -1.0, np.int64(0)])
def test_non_positive_process_inputs_are_refused(arg, value):
    args = dict(composition=COMP, plate_thickness_mm=30.0, heat_input_kj_per_mm=1.5,
                diffusible_hydrogen_ml_per_100g=5.0)
    args[arg] = value
    with pytest.raises(ValueError):
        weld_preheat(**args)
