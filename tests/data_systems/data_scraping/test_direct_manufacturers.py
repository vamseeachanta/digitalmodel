"""Manufacturer-site scraping paths of FenderScraper (#4982).

Offline: synthetic HTML through ``fetch_page``. Live checks are ``network``.
"""

from __future__ import annotations

from types import SimpleNamespace

import pytest

from digitalmodel.data_systems.data_scraping.scrapers.fender_scraper import FenderScraper

# Made-up page: two product links, one unrelated link, one spec table.
SYNTHETIC_HOME = """
<html><body>
<a href="/products/cone">Cone fender products</a>
<a href="https://example.invalid/catalog.pdf">Catalog</a>
<a href="/about">About us</a>
<table>
  <tr><th>Name</th><th>Material</th></tr>
  <tr><td>SYN-A</td><td>Rubber</td></tr>
  <tr><td>SYN-B</td><td>Foam</td></tr>
</table>
</body></html>
"""


@pytest.fixture
def scraper(tmp_path):
    return FenderScraper(base_url="https://example.invalid/", output_dir=tmp_path,
                         rate_limit=0.0)


def test_marine_fenders_intl_reads_the_page_table(scraper, monkeypatch):
    monkeypatch.setattr(scraper, "fetch_page",
                        lambda url, **kw: SimpleNamespace(text=SYNTHETIC_HOME))
    df = scraper.scrape_marine_fenders_intl("https://example.invalid/")
    assert list(df["product_name"]) == ["SYN-A", "SYN-B"]
    assert list(df["material"]) == ["Rubber", "Foam"]
    assert set(df["source_url"]) == {"https://example.invalid/"}


def test_page_without_table_gives_empty_frame(scraper, monkeypatch):
    monkeypatch.setattr(scraper, "fetch_page",
                        lambda url, **kw: SimpleNamespace(text="<html><p>none</p></html>"))
    assert scraper.scrape_marine_fenders_intl("https://example.invalid/").empty
    assert scraper.scrape_pacific_marine("https://example.invalid/").empty


def test_relative_links_are_made_absolute(scraper):
    assert scraper._make_absolute_url("/products/cone") == "https://example.invalid/products/cone"
    assert scraper._make_absolute_url("https://other.invalid/x") == "https://other.invalid/x"


def test_combined_scrape_skips_unknown_source_and_writes_csv(scraper, monkeypatch, tmp_path):
    monkeypatch.setattr(scraper, "fetch_page",
                        lambda url, **kw: SimpleNamespace(text=SYNTHETIC_HOME))
    df = scraper.scrape(sources=["marine_fenders_intl", "no_such_source"])
    assert len(df) == 2
    assert len(list(tmp_path.glob("fenders_*.csv"))) == 1


@pytest.mark.network
@pytest.mark.parametrize("method", ["scrape_marine_fenders_intl", "scrape_pacific_marine"])
def test_live_manufacturer_pages(tmp_path, method):
    scraper = FenderScraper(base_url="https://example.invalid/", output_dir=tmp_path)
    df = getattr(scraper, method)()
    assert not df.empty, f"{method}: no table on the live page; the site may have changed"
