"""EA of every rope series in aqwa/rope.csv against its published stretch.

The catalogue EA is the secant at 10 % of the breaking load: EA = 0.10 MBL / e10, with e10 the maker's
elastic elongation at that load (aqwa/rope_stretch.csv). Sources are cited per series in that file.
"""

import csv
from importlib.resources import files

import pytest

DATA = files("digitalmodel").joinpath("data/marine_engineering/aqwa")


def _rows(name):
    with DATA.joinpath(name + ".csv").open(encoding="ascii", newline="") as stream:
        return list(csv.DictReader(stream))


def _ratios(series):
    return [float(r["ea_kN"]) / float(r["mbl_kN"]) for r in _rows("rope") if r["series"] == series]


# EA / MBL by series: (low, high). Maker and surrogate rows are 0.10 / e10 exactly; the rest keep the
# catalogue value, which no maker figure at 10 % MBL confirms.
EA_OVER_MBL = {
    "amsteel_blue": (21.739, 21.740),  # Samson, 0.46 %
    "hyper_xii": (21.739, 21.740),  # surrogate: AmSteel-Blue
    "turbo_75": (21.739, 21.740),  # surrogate: AmSteel-Blue
    "force_8": (14.285, 14.286),  # Samson, 0.70 %
    "proton_8": (17.241, 17.242),  # Samson, 0.58 %
    "quantum_12": (15.384, 15.385),  # Samson, 0.65 %
    "q12_defender": (15.384, 15.385),  # Samson, 0.65 %
    "quantum_8": (10.309, 10.310),  # Samson, 0.97 %
    "ultra_blue_8": (5.882, 5.883),  # Samson, 1.70 %
    "rp12_ultra_blue": (7.633, 7.634),  # Samson, 1.31 %
    "rp12_ssr1200": (6.849, 6.850),  # Samson, 1.46 %
    "ssr1200_8": (6.849, 6.850),  # surrogate: RP-12 SSR-1200
    "marlow_12": (1.587, 1.588),  # Marlow MA-DA-009 issue 2, 6.30 %
    "atlas": (1.587, 1.588),  # surrogate: Marlow 12 Strand Nylon
    "nuflex": (3.02, 3.22),  # not established
    "megaflex": (2.72, 2.89),  # not established
    "nutech_plus": (3.45, 3.55),  # not established
    "double_braid": (3.60, 5.00),  # not established
}


def test_every_series_has_a_stretch_basis_and_a_pinned_range():
    catalogue = {r["series"] for r in _rows("rope")}
    stretch = {r["series"]: r for r in _rows("rope_stretch")}
    assert catalogue == set(stretch) == set(EA_OVER_MBL)
    for series, row in stretch.items():
        assert row["basis"] in ("maker", "surrogate", "not_established"), series
        assert row["reference"], series
        assert bool(row["elongation_10pct_percent"]) == (row["basis"] != "not_established"), series


@pytest.mark.parametrize("series", sorted(EA_OVER_MBL))
def test_ea_over_mbl_range(series):
    low, high = EA_OVER_MBL[series]
    ratios = _ratios(series)
    assert ratios and all(low <= r <= high for r in ratios), (series, min(ratios), max(ratios))


@pytest.mark.parametrize("row", [r for r in _rows("rope_stretch") if r["elongation_10pct_percent"]],
                         ids=lambda r: r["series"])
def test_ea_reproduces_the_elongation_at_ten_percent(row):
    e10 = float(row["elongation_10pct_percent"]) / 100.0
    for rope in _rows("rope"):
        if rope["series"] == row["series"]:
            assert 0.10 * float(rope["mbl_kN"]) / float(rope["ea_kN"]) == pytest.approx(e10, rel=1e-6)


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
