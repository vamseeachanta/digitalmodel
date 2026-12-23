"""FenderScraper: classification, unit-aware spec parsing, table scraping (#4982).

The offline tests feed synthetic HTML through ``fetch_page``; no site is
contacted. The live check is marked ``network`` and skipped by default.
"""

from __future__ import annotations

from types import SimpleNamespace

import pytest

from digitalmodel.data_systems.data_scraping.scrapers.fender_scraper import FenderScraper
from digitalmodel.data_systems.data_scraping.validators.data_validator import DataValidator

# Synthetic table: made-up products, not taken from any catalogue.
SYNTHETIC_TABLE = """
<html><body>
<table>
  <tr><th>Model</th><th>Type</th><th>Weight</th></tr>
  <tr><td>SYN-1000</td><td>Cone</td><td>1200</td></tr>
  <tr><td>SYN-1200</td><td>Cone</td><td>1800</td></tr>
  <tr><td>SYN-1400</td><td>Cone</td><td>2600</td></tr>
</table>
<table><tr><th>x</th></tr><tr><td>1</td></tr></table>
</body></html>
"""


@pytest.fixture
def scraper(tmp_path):
    s = FenderScraper(base_url="https://example.invalid/fenders", output_dir=tmp_path,
                      rate_limit=0.0)
    return s


@pytest.mark.parametrize("name, kind", [
    ("Yokohama pneumatic fender", "pneumatic"),
    ("Super Cone SC1000", "cone"),
    ("D-bore rubber fender", "square"),
    ("Plain rubber block", "unknown"),
])
def test_classify_fender_type(scraper, name, kind):
    assert scraper.classify_fender_type(name) == kind


def test_spec_parsing_converts_units_to_si(scraper):
    specs = scraper.parse_fender_specifications({
        "Diameter": "1500 mm",
        "Length (m)": "3.0",
        "Rated reaction force": "1,250 kN",
        "Energy absorption": "45 t-m",
        "Initial pressure": "50 kPa",
        "Rated deflection": "60%",
    })
    assert specs["diameter_m"] == pytest.approx(1.5)          # 1500 mm, not 1500 m
    assert specs["length_m"] == pytest.approx(3.0)            # unit from the key
    assert specs["reaction_force_kn"] == pytest.approx(1250)  # not 1 from "1,250"
    assert specs["energy_absorption_kj"] == pytest.approx(45 * 9.80665)
    assert specs["pressure_bar"] == pytest.approx(0.5)
    assert specs["deflection_percent"] == pytest.approx(60)
    assert "unparsed" not in specs


def test_spec_without_unit_is_reported_not_guessed(scraper):
    specs = scraper.parse_fender_specifications({
        "Diameter": "1500", "Foam density": "35", "Reaction force": "12 furlongs",
    })
    assert "diameter_m" not in specs and "foam_density_kg_m3" not in specs
    assert "reaction_force_kn" not in specs
    assert set(specs["unparsed"]) == {"Diameter", "Foam density", "Reaction force"}
    assert "no unit" in specs["unparsed"]["Diameter"]


def test_unit_ending_in_a_digit_is_read_whole(scraper):
    specs = scraper.parse_fender_specifications({
        "Foam density": "1000 kg/m3", "Diameter": "2.5 m2",
    })
    assert specs["foam_density_kg_m3"] == pytest.approx(1000)  # not cut to "kg/m"
    assert "diameter_m" not in specs                           # m2 is not a length
    assert "m2" in specs["unparsed"]["Diameter"]


@pytest.mark.parametrize("text, value", [
    ("1,250 kN", 1250.0), ("12,345,678", 12345678.0), ("-3.5 m", -3.5),
    ("0.8", 0.8), ("12,5", None), ("", None), ("n/a", None),
])
def test_extract_numeric_value(scraper, text, value):
    assert scraper._extract_numeric_value(text) == value


def test_pacific_marine_takes_the_largest_table(scraper, monkeypatch):
    calls = []

    def fake_fetch(url, **kwargs):
        calls.append(url)
        return SimpleNamespace(text=SYNTHETIC_TABLE)

    monkeypatch.setattr(scraper, "fetch_page", fake_fetch)
    df = scraper.scrape_pacific_marine("https://example.invalid/fenders.htm")
    assert calls == ["https://example.invalid/fenders.htm"]
    assert list(df["product_name"]) == ["SYN-1000", "SYN-1200", "SYN-1400"]
    assert list(df["weight_kg"]) == [1200, 1800, 2600]
    assert set(df["equipment_category"]) == {"Fender"}

    report = DataValidator().validate_dataframe(df, required_fields=["product_name"],
                                                unique_field="product_name")
    assert report["valid"] and report["total_rows"] == 3
    assert report["quality_score"] == pytest.approx(100.0)


def test_failed_fetch_gives_empty_frame_and_validator_fails_it(scraper, monkeypatch):
    monkeypatch.setattr(scraper, "fetch_page", lambda url, **kw: None)
    df = scraper.scrape_pacific_marine("https://example.invalid/x")
    assert df.empty
    report = DataValidator().validate_dataframe(df)
    assert report["valid"] is False and report["quality_score"] == 0.0


@pytest.mark.network
def test_live_pacific_marine_page_has_a_table(tmp_path):
    scraper = FenderScraper(base_url="https://www.pacificmarine.net", output_dir=tmp_path)
    df = scraper.scrape_pacific_marine()
    assert not df.empty, "the page held no table; the site may have changed"
