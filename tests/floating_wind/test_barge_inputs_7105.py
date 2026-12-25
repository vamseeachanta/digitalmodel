"""Spar, Barge and TurbineTopside refuse inputs that gave NaN or infinite
results; barge hand values (#7105, rev F).

F14 (rest): the F12 defects of ``SemiSubmersible`` were also in ``Spar``,
``Barge`` and ``TurbineTopside``. An infinite dimension, mass or coefficient
was accepted, and a boolean was read as 1. The hand values follow the
module's own formulas on synthetic inputs (H13); they check the arithmetic,
not the method.
"""

from __future__ import annotations

import math

import pytest
from pydantic import ValidationError

from digitalmodel.floating_wind.floaters import IEA_15MW_RNA, Barge, Spar, TurbineTopside

BARGE = dict(length=60.0, beam=50.0, draft=10.0, steel_mass_t=3000.0)
SPAR = dict(diameter=15.0, draft=120.0, steel_mass_t=6000.0)
TOPSIDE = dict(rna_mass_t=1017.0, tower_mass_t=1263.0, hub_height_m=150.0,
               tower_base_above_swl_m=15.0)
CASES = [
    (Barge, BARGE, ["length", "beam", "draft", "block_coeff", "waterplane_coeff",
                    "steel_mass_t", "steel_vcg_frac", "ca_heave", "ca_pitch"]),
    (Spar, SPAR, ["diameter", "draft", "steel_mass_t", "steel_vcg_frac", "ca_heave",
                  "ca_pitch"]),
    (TurbineTopside, TOPSIDE, list(TOPSIDE)),
]
PARAMS = [(cls, base, key) for cls, base, keys in CASES for key in keys]
IDS = [f"{cls.__name__}-{key}" for cls, _, key in PARAMS]


@pytest.mark.parametrize(("cls", "base", "key"), PARAMS, ids=IDS)
@pytest.mark.parametrize("value", [math.inf, math.nan])
def test_non_finite_refused(cls, base, key, value):
    with pytest.raises(ValidationError):
        cls(**{**base, key: value})


@pytest.mark.parametrize(("cls", "base", "key"), PARAMS, ids=IDS)
def test_boolean_refused(cls, base, key):
    with pytest.raises(ValidationError):
        cls(**{**base, key: True})


def test_reference_topside_unchanged():
    assert TurbineTopside(**TOPSIDE) == IEA_15MW_RNA


def test_barge_hand_values():
    p = Barge(**BARGE).properties(IEA_15MW_RNA)
    v = 60.0 * 50.0 * 10.0 * 0.95
    disp = 1.025 * v
    assert p.displacement_t == pytest.approx(disp, rel=1e-12)
    assert p.waterplane_area_m2 == pytest.approx(3000.0, rel=1e-12)
    assert p.KB_m == pytest.approx(5.0, rel=1e-12)
    assert p.BM_m == pytest.approx(60.0 * 50.0**3 / 12.0 / v, rel=1e-12)
    top_cg = 10.0 + (1017.0 * 150.0 + 1263.0 * 82.5) / 2280.0
    ballast = disp - 3000.0 - 2280.0
    kg = (3000.0 * 5.0 + ballast * 0.5 + 2280.0 * top_cg) / disp
    assert p.ballast_mass_t == pytest.approx(ballast, rel=1e-12)
    assert p.KG_m == pytest.approx(kg, rel=1e-12)
    assert p.GM_m == pytest.approx(5.0 + 60.0 * 50.0**3 / 12.0 / v - kg, rel=1e-12)
    assert p.heave_natural_period_s == pytest.approx(
        2 * math.pi * math.sqrt(1.8 * disp * 1000.0 / (1025.0 * 9.80665 * 3000.0)), rel=1e-12)
    i55 = (3000.0 * (5.0 - kg) ** 2 + ballast * (0.5 - kg) ** 2 + 2280.0 * (top_cg - kg) ** 2
           + disp * 50.0**2 / 12.0)
    gm = 5.0 + 60.0 * 50.0**3 / 12.0 / v - kg
    assert p.pitch_natural_period_s == pytest.approx(
        2 * math.pi * math.sqrt(1.3 * i55 * 1000.0 / (1025.0 * 9.80665 * v * gm)), rel=1e-12)
    assert p.feasible is True
