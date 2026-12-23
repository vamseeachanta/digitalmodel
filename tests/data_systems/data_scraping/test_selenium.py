"""DynamicScraper against live JavaScript-rendered fleet tables (#4982).

Both checks open public pages in headless Chrome, so they are ``network``
tests and need the optional ``selenium`` and ``webdriver_manager`` packages
and a Chrome install. They are skipped with that reason otherwise.
"""

from __future__ import annotations

import pytest

pytest.importorskip("selenium", reason="DynamicScraper needs selenium")
pytest.importorskip("webdriver_manager", reason="DynamicScraper needs webdriver_manager")

from digitalmodel.data_systems.data_scraping.scrapers.dynamic_scraper import DynamicScraper  # noqa: E402
from digitalmodel.data_systems.data_scraping.validators.data_validator import DataValidator  # noqa: E402

pytestmark = pytest.mark.network


@pytest.mark.parametrize("url, min_rows", [
    ("http://offshore-fleet.com/data/fpso.htm", 10),
    ("http://offshore-fleet.com/data/pipelay-vessel.htm", 10),
])
def test_live_fleet_table(url, min_rows):
    with DynamicScraper(base_url=url, headless=True, wait_for_tables=15) as scraper:
        df = scraper.scrape_dynamic(url, min_rows=min_rows)
    assert df is not None and len(df) >= min_rows, f"{url}: fewer than {min_rows} rows"
    assert DataValidator().validate_dataframe(df)["total_rows"] == len(df)
