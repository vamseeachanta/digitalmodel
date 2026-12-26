# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""First-hand read of FHWA-SA-91-048 Tables 3.2 and 3.3 (#7317).

Source: Wang and Reese, COM624P manual, FHWA-SA-91-048 (August 1993),
printed page 331 (PDF page 353 of rosap.ntl.bts.gov dot_40955_DS1.pdf,
SHA-256 dbe590e3...). Table 3.2 prints static k 500, 1000 and 2000 lb/in^3
and cyclic k 200, 400 and 800 lb/in^3; Table 3.3 prints eps50 0.007, 0.005
and 0.004, for average su bands 0.5-1, 1-2 and 2-4 ton/ft^2. The Table 3.2
footnote takes the average shear strength to a depth of 5 pile diameters.
"""

from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.geotechnical import reese_stiff_clay_tables as tables
from digitalmodel.geotechnical.reese_stiff_clay_tables import table_average_su_kpa

SOURCES = Path(__file__).resolve().parents[2] / "data" / "lateral_pile" / "sources.yml"


def test_module_values_match_the_first_hand_tables():
    assert tables.K_STATIC_PCI == (500.0, 1000.0, 2000.0)
    assert tables.K_CYCLIC_PCI == (200.0, 400.0, 800.0)
    assert tables.EPS50 == (0.007, 0.005, 0.004)
    assert tables.BAND_EDGES_PSF == (1000.0, 2000.0, 4000.0, 8000.0)  # 0.5, 1, 2, 4 tsf


def test_sources_record_the_first_hand_page():
    entry = yaml.safe_load(SOURCES.read_text(encoding="utf-8"))
    entry = entry.get("sources", entry)["fhwa-sa-91-048"]
    assert "Tables 3.2 and 3.3 on p. 331" in " ".join(entry["locator"].split())


def test_average_over_five_diameters_two_layers():
    layers = [
        {"top_m": 0.0, "bottom_m": 2.0, "su_kpa": 60.0},
        {"top_m": 2.0, "bottom_m": 10.0, "su_kpa": 120.0},
    ]
    # 5 b = 5 m: (60 * 2 + 120 * 3) / 5 = 96 kPa
    assert table_average_su_kpa(layers, diameter_m=1.0) == pytest.approx(96.0, rel=1e-12)


def test_average_ignores_strength_below_five_diameters():
    layers = [
        {"top_m": 0.0, "bottom_m": 3.0, "su_kpa": 100.0},
        {"top_m": 3.0, "bottom_m": 20.0, "su_kpa": 400.0},
    ]
    # b = 0.6 m, 5 b = 3 m: only the top layer counts
    assert table_average_su_kpa(layers, diameter_m=0.6) == pytest.approx(100.0, rel=1e-12)


def test_average_feeds_the_band_lookup():
    layers = [{"top_m": 0.0, "bottom_m": 10.0, "su_kpa": 1.5 * tables.PSF_KPA * 2000}]
    su = table_average_su_kpa(layers, diameter_m=1.5)
    assert tables.reese_stiff_clay_k_kn_m3(su) == pytest.approx(1000.0 * tables.PCI_KN_M3)


@pytest.mark.parametrize("layers, match", [
    ([{"top_m": 0.0, "bottom_m": 4.0, "su_kpa": 80.0}], "not established"),
    ([{"top_m": 0.5, "bottom_m": 9.0, "su_kpa": 80.0}], "start at 0"),
    ([{"top_m": 0.0, "bottom_m": 2.0, "su_kpa": 80.0},
      {"top_m": 2.5, "bottom_m": 9.0, "su_kpa": 80.0}], "contiguous"),
    ([{"top_m": 0.0, "bottom_m": 9.0, "su_kpa": -1.0}], "su_kpa"),
    ([], "at least one layer"),
])
def test_average_refuses_profiles_that_do_not_cover_five_diameters(layers, match):
    with pytest.raises(ValueError, match=match):
        table_average_su_kpa(layers, diameter_m=1.0)


def test_average_refuses_bad_diameter():
    with pytest.raises(ValueError):
        table_average_su_kpa([{"top_m": 0.0, "bottom_m": 9.0, "su_kpa": 80.0}], diameter_m=0.0)


@pytest.mark.parametrize("field, value", [
    ("top_m", False), ("top_m", np.datetime64("1970-01-01", "ns")),
    ("bottom_m", True), ("bottom_m", np.datetime64("2026-01-01", "ns")),
    ("bottom_m", float("inf")),
])
def test_five_diameter_coverage_requires_numeric_depths(field, value):
    layer = {"top_m": 0, "bottom_m": 1, "su_kpa": 130, field: value}
    with pytest.raises((ValueError, TypeError), match=field):
        table_average_su_kpa([layer], diameter_m=0.2)
