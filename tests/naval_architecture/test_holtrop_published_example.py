# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Published Holtrop-Mennen example, and the limits of the method (issue 2020).

Source H82: J. Holtrop and G.G.J. Mennen, "An approximate power prediction
method", International Shipbuilding Progress 29 (335), 1982; ship particulars
and results p. 170, equations pp. 166-168. H84: J. Holtrop, "A statistical
re-analysis of resistance and propulsion data", ISP 31 (363), 1984, section 2.
"""

import math
import warnings
from pathlib import Path

import pytest
import yaml

from digitalmodel.naval_architecture import holtrop_coefficients as hc
from digitalmodel.naval_architecture import holtrop_diagnostics as hd
from digitalmodel.naval_architecture import holtrop_mennen as hm

FIXTURE = (
    Path(__file__).resolve().parents[1]
    / "fixtures/test_vectors/naval_architecture/holtrop_mennen.yaml"
)
CASE = yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))["test_cases"][0]
SHIP = CASE["inputs"]

# The paper prints 3 to 6 significant figures and not its viscosity or gravity;
# 0.1 % covers both. Two printed values are coarser than that:
# RB = 0.049 kN has two figures (half a last digit is 1 %); RA = 221.98 kN does
# not follow from the printed CA = 0.000352 and S, which give 220.3 kN (0.8 %).
TOLERANCE = {"rb_kn": 0.0102, "ra_kn": 0.008, "ca": 0.0015}


def without(*names):
    return {key: value for key, value in SHIP.items() if key not in names}


@pytest.mark.parametrize("row", hd.compare_published(CASE), ids=lambda r: r["quantity"])
def test_every_printed_quantity_is_reproduced(row):
    tolerance = TOLERANCE.get(row["quantity"], 0.001)
    assert row["code"] == pytest.approx(row["paper"], rel=tolerance, abs=1e-12)


def test_components_and_total_through_the_public_functions():
    """H82 p. 170 in N: RF, RAPP, RW, RB, RTR, RA and Rtotal."""
    s = hm.wetted_surface_holtrop(205.0, 32.0, 10.0, SHIP["cb"], 0.98, 0.75, 20.0)
    v = SHIP["speed_ms"]
    assert s == pytest.approx(7381.45, rel=1e-5)
    assert hm.form_factor_k1(
        205.0, 32.0, 10.0, SHIP["cp"], -0.75, 10
    ) == pytest.approx(1.156, abs=0.0005)
    assert hm.frictional_resistance(205.0, v, s) == pytest.approx(869630, rel=1e-3)
    assert hm.appendage_resistance(v, [50.0], [1.5], 205.0) == pytest.approx(
        8830, rel=1e-3
    )
    assert hm.wave_resistance(
        **without("appendage_areas", "appendage_factors")
    ) == pytest.approx(557110, rel=1e-3)
    assert hm.bulbous_bow_resistance(v, 20.0, 10.0, 4.0) == pytest.approx(49, abs=0.5)
    assert hm.transom_resistance(v, 16.0, 32.0, 0.75, 205.0) == 0.0
    c2 = hc.coeff_c2(hc.coeff_c3(20.0, 32.0, 10.0, 10.0, 4.0))
    ca = hm.correlation_allowance(205.0, SHIP["cb"], 10.0, c2)
    assert ca == pytest.approx(0.000352, abs=1e-6)
    total = hm.total_resistance(**SHIP)
    assert total == pytest.approx(1793260, rel=1e-3)
    assert hm.effective_power(total, v) == pytest.approx(23063e3, rel=1e-3)


def test_midship_section_and_bulb_height_enter_the_wave_resistance():
    """H82 p. 167: c5 uses B*T*CM, c3 uses TF - hB.

    c5 ratio CM .98 to .75: (1-12.8/313.6)/(1-12.8/240) = 1.013222190284564.
    c2 ratio hB 4 to 0: exp(-1.89*(sqrt(.02119104849)-sqrt(.01374668717)))
    = 0.947873139431.
    """
    ship = without("appendage_areas", "appendage_factors")
    base = hm.wave_resistance(**ship)
    # Isolate c5: changing CM at constant CB and CP is not a possible hull.
    assert hc.coeff_c5(16, 32, 10, .98) / hc.coeff_c5(16, 32, 10, .75) == pytest.approx(
        1.013222190284564, rel=1e-9
    )
    assert base / hm.wave_resistance(**{**ship, "hb": 0.0}) == pytest.approx(
        0.947873139431, rel=1e-9
    )


def test_total_uses_forward_draught_and_bulb_in_the_correlation_allowance():
    """H82 p. 168: CA has c2 and c4 = TF/L. The example has c4 = 0.04, which
    removes the term, so the ship is also run with TF = 6 m and hB = 3 m.

    c3 = .56*20^1.5/[320*(.31*sqrt(20)+3)] = .0356844; c2 = exp(-1.89*.188903)
    = .699754. c4 = 6/205 = .0292683. First two terms .000352499; last term
    .003*sqrt(205/7.5)*.571646^4*.699754*.0107317 = .0000125774.
    """
    changed = {**SHIP, "tf": 6.0, "hb": 3.0}
    row = hd.diagnose({"id": "shallow forward draught", "inputs": changed})
    assert row["ca"] == pytest.approx(0.000352499 + 0.0000125774, rel=1e-5)
    assert row["rt_n"] == pytest.approx(row["component_sum_n"], rel=1e-12)


@pytest.mark.parametrize(
    "change, message",
    [
        ({"hb": 6.1}, "0.6 tf"),
        ({"abt": -1.0}, "abt"),
        ({"at": -1.0}, "at must"),
        ({"at": 320.0}, "midship area"),
        ({"cp": 0.96}, "cp"),
        ({"cp": 0.25}, "cp"),
        ({"cp": 0.90, "lcb_pct": -5.0}, "outside the regression"),
        ({"cwp": 1.0}, "cwp"),
        ({"tf": 0.0}, "tf must"),
        ({"speed_ms": 0.41 * math.sqrt(hc.G * 205.0)}, "Froude"),
        ({"lcb_pct": math.nan}, "lcb_pct"),
    ],
)
def test_inputs_outside_the_method_are_refused(change, message):
    with pytest.raises(ValueError, match=message):
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            hm.total_resistance(**{**SHIP, **change})


def test_oversized_bulb_without_real_immersion_froude_number_is_refused():
    """TF-hB-.25*sqrt(ABT) = 10-4-.25*sqrt(900) = -1.5 m at 1 m/s."""
    with pytest.raises(ValueError, match="no real value"):
        hm.bulbous_bow_resistance(1.0, 900.0, 10.0, 4.0)


@pytest.mark.parametrize(
    "change, named",
    [
        ({"lwl": 120.0}, "L/B"),  # 120/32 = 3.75 < 3.9
        ({"draft": 7.9}, "B/T"),  # 32/7.9 = 4.05 > 4.0
        ({"cp": 0.54}, "Cp"),
        ({"cstern": -25}, "Cstern"),
    ],
)
def test_hull_form_outside_the_stated_range_is_flagged(change, named):
    keys = ("lwl", "beam", "draft", "cp", "cstern")
    form = {key: SHIP[key] for key in keys}
    assert hm.range_flags(**form) == []
    flags = hm.range_flags(**{**form, **change})
    assert len(flags) == 1 and flags[0].startswith(named)
    slow = {**SHIP, **change, "speed_ms": 8.0}
    if "cp" in change:
        slow["cb"] = slow["cp"] * slow["cm"]
    with pytest.warns(UserWarning, match=f"Holtrop-Mennen range: {named}"):
        hm.total_resistance(**slow)


def test_h82_prismatic_coefficient_must_agree_with_volume():
    # H82 p. 170 gives Cp = 37500 / (205 * 32 * 10 * .98) = .583313.
    bad = {**SHIP, "cp": 0.55}
    with pytest.raises(ValueError, match="cp"):
        hm.total_resistance(**bad)
    with pytest.raises(ValueError, match="cp"):
        hd.diagnose({"inputs": bad})
    with pytest.raises(ValueError, match="cp"):
        hm.wave_resistance(**without("appendage_areas", "appendage_factors", "cp"), cp=0.55)


def test_positive_area_needs_appendage_multiplier():
    with pytest.raises(ValueError, match="appendage"):
        hm.appendage_resistance(SHIP["speed_ms"], [250], [0], 205)


@pytest.mark.parametrize("cwp,lr", [(1, 81), (0, 81), (0.75, math.nan), (0.75, 0)])
def test_c1_regression_domain(cwp, lr):
    with pytest.raises(ValueError, match="cwp|lr"):
        hc.coeff_c1(205, 32, 10, .57, cwp, .58, -.75, lr)
