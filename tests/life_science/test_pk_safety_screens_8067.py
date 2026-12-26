"""One-compartment PK and safety-margin screening gates (#8067, parts 2 and 3).

Every expected value is written out as an independent closed form or as a
published figure with its locator, not as a call back into the module.
"""

import math

import pytest

from digitalmodel.life_science.screens import (
    allometric_scale,
    human_equivalent_dose,
    pk_one_compartment_screen,
    safety_margin_screen,
)


def test_half_life_and_steady_state_closed_form():
    # k = CL/V = 10/70 = 0.142857 1/h; t1/2 = ln2/k.
    r = pk_one_compartment_screen(
        dose_mg=100.0, clearance_l_per_h=10.0, volume_l=70.0,
        bioavailability=0.5, interval_h=12.0, body_weight_kg=70.0, species="human")
    k = 10.0 / 70.0
    assert r["elimination_rate_constant_per_h"] == pytest.approx(k, abs=1e-12)
    assert r["half_life_h"] == pytest.approx(math.log(2) / k, abs=1e-12)
    # Cmax,ss = (F D / V) / (1 - exp(-k tau)); Cmin,ss = Cmax exp(-k tau).
    c0 = 0.5 * 100.0 / 70.0
    ratio = 1.0 / (1.0 - math.exp(-k * 12.0))
    assert r["accumulation_ratio"] == pytest.approx(ratio, abs=1e-12)
    assert r["cmax_ss_mg_per_l"] == pytest.approx(c0 * ratio, abs=1e-12)
    assert r["cmin_ss_mg_per_l"] == pytest.approx(c0 * ratio * math.exp(-k * 12.0), abs=1e-12)
    # AUC over one interval at steady state = F D / CL, independent of V.
    assert r["auc_tau_ss_mg_h_per_l"] == pytest.approx(0.5 * 100.0 / 10.0, abs=1e-12)
    assert r["c_average_ss_mg_per_l"] == pytest.approx(0.5 * 100.0 / 10.0 / 12.0, abs=1e-12)


def test_single_dose_auc_equals_steady_state_interval_auc():
    r = pk_one_compartment_screen(
        dose_mg=250.0, clearance_l_per_h=4.0, volume_l=40.0, bioavailability=1.0,
        interval_h=24.0, body_weight_kg=70.0, species="human")
    assert r["auc_single_dose_mg_h_per_l"] == pytest.approx(250.0 / 4.0, abs=1e-12)
    assert r["auc_tau_ss_mg_h_per_l"] == pytest.approx(r["auc_single_dose_mg_h_per_l"], abs=1e-12)
    assert r["cmax_first_dose_mg_per_l"] == pytest.approx(250.0 / 40.0, abs=1e-12)


def test_time_to_steady_state_and_dose_per_weight():
    r = pk_one_compartment_screen(
        dose_mg=140.0, clearance_l_per_h=7.0, volume_l=70.0, bioavailability=1.0,
        interval_h=8.0, body_weight_kg=70.0, species="human")
    t_half = math.log(2) / 0.1
    assert r["time_to_90_percent_steady_state_h"] == pytest.approx(t_half * math.log2(10), abs=1e-9)
    assert r["dose_mg_per_kg"] == pytest.approx(2.0, abs=1e-12)


def test_long_interval_gives_no_accumulation():
    r = pk_one_compartment_screen(
        dose_mg=10.0, clearance_l_per_h=10.0, volume_l=10.0, bioavailability=1.0,
        interval_h=240.0, body_weight_kg=70.0, species="human")
    assert r["accumulation_ratio"] == pytest.approx(1.0, abs=1e-9)
    assert any("accumulation" in w.lower() or "interval" in w.lower() for w in r["warnings"])


def test_clearance_allometry_exponent_three_quarters():
    # CL scales as W^0.75, so per-kg clearance falls as W^-0.25.
    assert allometric_scale(1.0, 0.25, 70.0, exponent=0.75) == pytest.approx(
        1.0 * (70.0 / 0.25) ** 0.75, abs=1e-12)
    r = pk_one_compartment_screen(
        dose_mg=5.0, clearance_l_per_h=0.5, volume_l=0.25, bioavailability=1.0,
        interval_h=24.0, body_weight_kg=0.25, species="rat")
    proj = r["human_projection"]
    assert proj["clearance_l_per_h"] == pytest.approx(0.5 * (60.0 / 0.25) ** 0.75, abs=1e-9)
    assert proj["volume_l"] == pytest.approx(0.25 * (60.0 / 0.25) ** 1.0, abs=1e-9)
    assert proj["human_body_weight_kg"] == pytest.approx(60.0)


def test_fda_2005_human_equivalent_dose_rat_100_mg_per_kg():
    # FDA 2005 MSSD guidance, Table 1: rat animal dose divided by 6.2; the Km
    # ratio 6/37 gives the same figure to the table's precision.
    hed = human_equivalent_dose(100.0, "rat")
    assert hed["hed_mg_per_kg_per_day"] == pytest.approx(100.0 * 6.0 / 37.0, abs=1e-12)
    assert hed["hed_by_table_divisor_mg_per_kg_per_day"] == pytest.approx(100.0 / 6.2, abs=1e-12)
    assert hed["km_animal"] == pytest.approx(6.0)
    assert hed["km_human"] == pytest.approx(37.0)
    assert abs(hed["hed_mg_per_kg_per_day"] - 16.2) < 0.05


@pytest.mark.parametrize("species,km,divisor", [
    ("mouse", 3.0, 12.3), ("rat", 6.0, 6.2), ("monkey", 12.0, 3.1),
    ("dog", 20.0, 1.8), ("rabbit", 12.0, 3.1),
])
def test_fda_table_1_km_and_divisors(species, km, divisor):
    hed = human_equivalent_dose(60.0, species)
    assert hed["km_animal"] == pytest.approx(km)
    assert hed["hed_by_table_divisor_mg_per_kg_per_day"] == pytest.approx(60.0 / divisor, abs=1e-12)


def test_safety_margin_and_starting_dose_band():
    r = safety_margin_screen(
        noael_mg_per_kg_per_day=100.0, species="rat",
        projected_human_exposure_mg_per_kg_per_day=1.62)
    assert r["hed_mg_per_kg_per_day"] == pytest.approx(100.0 * 6.0 / 37.0, abs=1e-12)
    assert r["safety_margin"] == pytest.approx(100.0 * 6.0 / 37.0 / 1.62, abs=1e-9)
    # FDA 2005: MRSD = HED / 10 (default safety factor).
    assert r["mrsd_mg_per_kg_per_day"] == pytest.approx(100.0 * 6.0 / 37.0 / 10.0, abs=1e-12)
    assert r["mrsd_mg_per_60_kg_adult"] == pytest.approx(
        100.0 * 6.0 / 37.0 / 10.0 * 60.0, abs=1e-9)
    assert r["margin_at_or_above_10"] is True


def test_larger_safety_factor_lowers_the_starting_dose():
    base = safety_margin_screen(100.0, "rat", 1.0)
    cautious = safety_margin_screen(100.0, "rat", 1.0, safety_factor=20.0)
    assert cautious["mrsd_mg_per_kg_per_day"] == pytest.approx(
        base["mrsd_mg_per_kg_per_day"] / 2.0, abs=1e-12)
    assert any("safety factor" in w.lower() for w in cautious["warnings"])


def test_thin_margin_is_flagged():
    r = safety_margin_screen(10.0, "dog", 4.0)
    assert r["safety_margin"] == pytest.approx(10.0 * 20.0 / 37.0 / 4.0, abs=1e-9)
    assert r["margin_at_or_above_10"] is False
    assert any("margin" in w.lower() for w in r["warnings"])


def test_notices_and_review_blocks():
    pk = pk_one_compartment_screen(
        dose_mg=100.0, clearance_l_per_h=10.0, volume_l=70.0, bioavailability=1.0,
        interval_h=12.0, body_weight_kg=70.0, species="human")
    sm = safety_margin_screen(100.0, "rat", 1.0)
    for r in (pk, sm):
        assert r["review"] == []
        assert "screening" in r["screening_notice"].lower()
        assert "not medical" in r["screening_notice"].lower()
    assert any("one-compartment" in s.lower() for s in pk["method_references"])
    assert any("FDA" in s and "2005" in s for s in sm["method_references"])
    assert any("ICH M3(R2)" in s for s in sm["method_references"])


@pytest.mark.parametrize("bad", [
    {"dose_mg": 0.0}, {"clearance_l_per_h": -1.0}, {"volume_l": math.nan},
    {"bioavailability": 0.0}, {"bioavailability": 1.5}, {"interval_h": 0.0},
    {"body_weight_kg": True}, {"species": "dragon"},
])
def test_pk_rejects_bad_inputs(bad):
    args = dict(dose_mg=100.0, clearance_l_per_h=10.0, volume_l=70.0, bioavailability=1.0,
                interval_h=12.0, body_weight_kg=70.0, species="human")
    args.update(bad)
    with pytest.raises((TypeError, ValueError)):
        pk_one_compartment_screen(**args)


@pytest.mark.parametrize("bad", [
    {"noael_mg_per_kg_per_day": 0.0},
    {"species": "human"},
    {"projected_human_exposure_mg_per_kg_per_day": -1.0},
    {"safety_factor": 0.0},
])
def test_safety_margin_rejects_bad_inputs(bad):
    args = dict(noael_mg_per_kg_per_day=100.0, species="rat",
                projected_human_exposure_mg_per_kg_per_day=1.0)
    args.update(bad)
    with pytest.raises((TypeError, ValueError)):
        safety_margin_screen(**args)
