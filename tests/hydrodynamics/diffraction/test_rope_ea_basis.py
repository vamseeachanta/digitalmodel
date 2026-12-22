"""EA of every rope series in aqwa/rope.csv against its published stretch.

The catalogue EA is the secant at the maker's load point: EA = 0.10 Fref / e10, with e10 the maker's elastic
elongation at 10 % of the reference strength Fref (aqwa/rope_stretch.csv). Samson states elongation against
AVERAGE break strength, so Fref is the average break strength of the size from the maker page
(aqwa/rope_average_break.csv), not the catalogue minimum breaking load; Marlow states it against the break load,
taken as the MBL, an assumption that flags it as an estimate. Sources are cited per series in rope_stretch.csv.
"""

import csv
from importlib.resources import files

import pytest

DATA = files("digitalmodel").joinpath("data/marine_engineering/aqwa")


def _rows(name):
    with DATA.joinpath(name + ".csv").open(encoding="ascii", newline="") as stream:
        return list(csv.DictReader(stream))


STRETCH = {r["series"]: r for r in _rows("rope_stretch")}
AVERAGE = {(r["series"], float(r["diameter_mm"])): r for r in _rows("rope_average_break")}


def _ratios(series):
    return [float(r["ea_kN"]) / float(r["mbl_kN"]) for r in _rows("rope") if r["series"] == series]


# EA / MBL by series: (low, high). Samson series are 0.10 x (average / minimum) / e10, so they vary a little
# with the maker's average-to-minimum ratio of each size; the not-established rows keep the catalogue value,
# which no maker figure at 10 % of the breaking load confirms.
EA_OVER_MBL = {
    "amsteel_blue": (24.05, 24.23),  # Samson, 0.46 % of average break
    "hyper_xii": (24.13, 24.15),  # fibre-based estimate: AmSteel-Blue 0.46 %, its average/minimum 1.11043
    "turbo_75": (36.79, 37.14),  # estimate: Samson Turbo-RC data, 0.30 % of average break; masses differ at 5 sizes
    "force_8": (15.77, 15.89),  # Samson, 0.70 %
    "proton_8": (20.21, 20.38),  # Samson, 0.58 %
    "quantum_12": (17.04, 17.14),  # Samson, 0.65 %
    "q12_defender": (17.02, 17.15),  # Samson, 0.65 %
    "quantum_8": (11.44, 11.52),  # Samson, 0.97 %
    "ultra_blue_8": (6.49, 6.55),  # Samson, 1.70 %
    "rp12_ultra_blue": (8.93, 9.04),  # Samson, 1.31 %
    "rp12_ssr1200": (7.58, 7.70),  # Samson, 1.46 %
    "ssr1200_8": (7.62, 7.63),  # fibre-based estimate: RP-12 SSR-1200 1.46 %, its average/minimum 1.11293
    "marlow_12": (1.587, 1.588),  # estimate: Marlow MA-DA-009 issue 2, 6.30 % of break load, taken as MBL
    "atlas": (1.587, 1.588),  # fibre-based estimate: Marlow 12 Strand Nylon
    "nuflex": (3.02, 3.22),  # not established
    "megaflex": (2.72, 2.89),  # not established
    "nutech_plus": (3.45, 3.55),  # not established
    "double_braid": (3.60, 5.00),  # not established
}

# Surrogate -> the rope whose stretch it borrows.
DONOR = {"hyper_xii": "amsteel_blue", "ssr1200_8": "rp12_ssr1200", "atlas": "marlow_12"}


def _reference_strength_kn(rope):
    """Fref of one catalogue row: the average break of the size where listed, else MBL x the series ratio."""
    key = (rope["series"], float(rope["diameter_mm"]))
    if key in AVERAGE:
        return float(AVERAGE[key]["average_break_kN"])
    return float(rope["mbl_kN"]) * float(STRETCH[rope["series"]]["ref_strength_over_mbl"])


def test_every_series_has_a_stretch_basis_and_a_pinned_range():
    catalogue = {r["series"] for r in _rows("rope")}
    assert catalogue == set(STRETCH) == set(EA_OVER_MBL)
    for series, row in STRETCH.items():
        assert row["basis"] in ("maker", "surrogate", "not_established"), series
        assert row["reference"], series
        has_e10 = bool(row["elongation_10pct_percent"])
        assert has_e10 == (row["basis"] != "not_established"), series
        # The strength the elongation refers to is recorded wherever an e10 is used, and only there.
        assert bool(row["reference_strength"]) == has_e10, series
        assert row["reference_strength"] in ("", "average_break", "break_load"), series


def test_samson_series_refer_to_average_break_strength():
    samson = {r["series"] for r in _rows("rope") if r["source"] == "samson"}
    for series in samson:
        assert STRETCH[series]["reference_strength"] == "average_break", series
        assert STRETCH[series]["basis"] == ("surrogate" if series in DONOR else "maker"), series
    # Every row of a Samson maker series has its own average break strength, and no other row has one.
    rows = {(r["series"], float(r["diameter_mm"])) for r in _rows("rope")
            if r["source"] == "samson" and r["series"] not in DONOR}
    assert set(AVERAGE) == rows
    for key, row in AVERAGE.items():
        assert row["basis"] in ("maker_page", "scaled_from_mbl"), key
        assert row["note"].startswith("https://www.samsonrope.com/"), key


def test_surrogates_are_fibre_based_estimates_with_the_donor_reference():
    for series, donor in DONOR.items():
        row = STRETCH[series]
        assert row["basis"] == "surrogate"
        assert row["reference"].startswith("Fibre-based estimate."), series
        assert "differ" in row["reference"], series
        assert row["elongation_10pct_percent"] == STRETCH[donor]["elongation_10pct_percent"], series
        assert row["reference_strength"] == STRETCH[donor]["reference_strength"], series
        assert row["ref_strength_over_mbl"] == STRETCH[donor]["ref_strength_over_mbl"], series


def test_average_break_is_above_the_minimum_by_the_makers_margin():
    mbl = {(r["series"], float(r["diameter_mm"])): float(r["mbl_kN"]) for r in _rows("rope")}
    for key, row in AVERAGE.items():
        ratio = float(row["average_break_kN"]) / mbl[key]
        assert 1.10 <= ratio <= 1.19, (key, ratio)
    # Force-8 36 mm, the worked example's HMPE line: average 88,900 kg, minimum 80,000 kg (samsonrope.com).
    assert float(AVERAGE[("force_8", 36.0)]["average_break_kN"]) == pytest.approx(88900 * 9.8065e-3, rel=1e-9)
    assert AVERAGE[("force_8", 36.0)]["basis"] == "maker_page"


@pytest.mark.parametrize("series", sorted(EA_OVER_MBL))
def test_ea_over_mbl_range(series):
    low, high = EA_OVER_MBL[series]
    ratios = _ratios(series)
    assert ratios and all(low <= r <= high for r in ratios), (series, min(ratios), max(ratios))


@pytest.mark.parametrize("row", [r for r in STRETCH.values() if r["elongation_10pct_percent"]],
                         ids=lambda r: r["series"])
def test_ea_reproduces_the_elongation_at_the_makers_load_point(row):
    e10 = float(row["elongation_10pct_percent"]) / 100.0
    ropes = [r for r in _rows("rope") if r["series"] == row["series"]]
    assert ropes
    for rope in ropes:
        assert 0.10 * _reference_strength_kn(rope) / float(rope["ea_kN"]) == pytest.approx(e10, rel=1e-6)


def test_ea_is_modulus_times_area():
    for r in _rows("rope"):
        ea = float(r["modulus_GPa"]) * float(r["area_mm2"])
        assert ea == pytest.approx(float(r["ea_kN"]), rel=1e-7), (r["series"], r["diameter_mm"])


def test_load_rope_flags_every_ea_not_from_the_makers_own_load_point():
    from digitalmodel.subsea.mooring_analysis.berth_stiffness import load_rope

    for r in _rows("rope"):
        rope = load_rope(r["series"], float(r["diameter_mm"]))
        own = (STRETCH[r["series"]]["basis"] == "maker"
               and not STRETCH[r["series"]]["estimate_reason"]
               and AVERAGE.get((r["series"], float(r["diameter_mm"])), {"basis": "maker_page"})["basis"]
               == "maker_page")
        assert rope.ea_is_estimate is (not own), (r["series"], r["diameter_mm"], rope.ea_note)
        assert rope.ea_kn == pytest.approx(float(r["ea_kN"]), rel=1e-7)


# Series whose maker data leave the EA unconfirmed, with a phrase the runtime note must carry.
# marlow_12 / atlas: Marlow's "% of break load" is not stated to be of the minimum or the average break load; the
# catalogue MBL is assumed. turbo_75: the rows take the current Turbo-RC data, whose standard table masses differ
# from the catalogue at 40, 48, 60, 64 and 72 mm, and no source confirms Turbo-RC is the Turbo-75 product.
ESTIMATE_REASON = {
    "marlow_12": "minimum or the average break load",
    "atlas": "minimum or the average break load",
    "turbo_75": "Turbo-RC",
}


def test_only_the_named_series_carry_an_estimate_reason():
    assert {s for s, r in STRETCH.items() if r["estimate_reason"]} == set(ESTIMATE_REASON)


@pytest.mark.parametrize("series", sorted(ESTIMATE_REASON))
def test_unconfirmed_reference_flags_every_row_and_states_the_assumption(series):
    from digitalmodel.subsea.mooring_analysis.berth_stiffness import load_rope

    rows = [r for r in _rows("rope") if r["series"] == series]
    assert rows
    for r in rows:
        rope = load_rope(series, float(r["diameter_mm"]))
        assert rope.ea_is_estimate is True, (series, r["diameter_mm"])
        assert ESTIMATE_REASON[series] in rope.ea_note, rope.ea_note
        # The flag changes no number: EA is the catalogue value.
        assert rope.ea_kn == pytest.approx(float(r["ea_kN"]), rel=1e-12)


def test_marlow_ea_assumes_the_break_load_is_the_mbl():
    # 6.30 % at 10 % of break load with break load = MBL gives EA = 0.10 / 0.063 = 1.587 MBL at every size.
    assert STRETCH["marlow_12"]["reference_strength"] == "break_load"
    assert STRETCH["marlow_12"]["ref_strength_over_mbl"] == "1"
    for r in _rows("rope"):
        if r["series"] == "marlow_12":
            assert float(r["ea_kN"]) / float(r["mbl_kN"]) == pytest.approx(0.10 / 0.063, rel=1e-6)


def test_turbo_75_reference_does_not_claim_a_mass_match():
    ref = STRETCH["turbo_75"]["reference"]
    assert "equals that page's size, mass" not in ref
    assert "not its mass" in ref
    # Catalogue masses (kg/100 m) at the five sizes where the Turbo-RC standard table differs.
    mass = {float(r["diameter_mm"]): float(r["mass_kg_km"]) / 10 for r in _rows("rope") if r["series"] == "turbo_75"}
    assert {d: mass[d] for d in (40.0, 48.0, 60.0, 64.0, 72.0)} == {40.0: 99.7, 48.0: 147.0, 60.0: 208.0,
                                                                     64.0: 232.0, 72.0: 321.0}


# Published elongation at break of the rope, %: polyamide 20.5 (Marlow MA-DA-009 issue 2, p. 2), HMPE 5
# (upper end of 4-5 %, Survitec Mooring Ropes brochure p. 12), polyolefin/PET double braid 18 (upper end of
# 15-18 %, Katradis Synthetic Ropes catalogue (2024) p. 35), PP/PET 23 (Nuflex new rope at 100 % MBL,
# Survitec brochure p. 6).
BREAK_ELONGATION_PERCENT = {"pa": 20.5, "hmpe": 5.0, "pet_nikasteel": 18.0, "pp_pet": 23.0}


@pytest.mark.parametrize("material", sorted(BREAK_ELONGATION_PERCENT))
def test_strain_at_ten_percent_is_below_the_strain_at_break(material):
    # The former polyamide modulus (0.150 GPa) gave 20.5 to 26.6 % strain at 10 % MBL and fails this.
    limit = BREAK_ELONGATION_PERCENT[material] / 100.0
    rows = [r for r in _rows("rope") if r["material"] == material]
    assert rows
    for r in rows:
        strain = 0.10 * float(r["mbl_kN"]) / float(r["ea_kN"])
        assert strain < limit, (r["series"], r["diameter_mm"], strain)
