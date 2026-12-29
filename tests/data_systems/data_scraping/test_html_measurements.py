"""Synthetic vessel tables with decimal commas and grouped tonnages."""

import pandas as pd
import pytest

from digitalmodel.data_systems.data_scraping.scrapers.fpso_scraper import FPSOScraper


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize("first, expected", [("12,5", 12.5), ("0,750", 0.75)])
def test_draft_convention_survives_csv(tmp_path, first, expected, reverse):
    scraper = FPSOScraper(output_dir=tmp_path)
    rows = [
        f"<tr><td>A</td><td>{first}</td><td>50,000</td></tr>",
        "<tr><td>B</td><td>9,750</td><td>60,000</td></tr>",
    ]
    if reverse:
        rows.reverse()
    html = (
        "<table><tr><th>Name</th><th>Draft</th><th>Displacement</th></tr>"
        + "".join(rows) + "</table>"
    )
    (table,) = scraper.extract_tables(html)
    path = scraper.save_vessel_data(table, "drafts.csv", "https://example.org", "Synthetic")
    saved = pd.read_csv(path).set_index("vessel_name")
    assert saved.draft_m.to_dict() == {"A": expected, "B": 9.75}
    assert saved.displacement_tonnes.to_dict() == {"A": 50000, "B": 60000}


def test_inconsistent_draft_separators_stop_extraction(tmp_path):
    scraper = FPSOScraper(output_dir=tmp_path)
    html = (
        "<table><tr><th>Draft</th></tr>"
        "<tr><td>12,5</td></tr><tr><td>9,750.0</td></tr></table>"
    )
    assert scraper.extract_tables(html) == []
