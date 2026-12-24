"""API RP 2GEO edition label in the lateral soil response citations (#6183).

Public sources (API 2024 Publications Catalog, p. 8) give API RP 2GEO as a
Recommended Practice, 1st edition, April 2011, with Addendum 1 dated
October 2014. October 2014 is the addendum date, not the edition date.
"""
import json
from pathlib import Path

import digitalmodel.geotechnical as geotechnical

CITATIONS = (
    Path(geotechnical.__file__).with_name("lateral_soil_response.citations.json")
)


def _bibliography() -> str:
    data = json.loads(CITATIONS.read_text(encoding="utf-8"))
    return data["edition_clause_conformance"]["public_bibliography"]


def test_lateral_bibliography_dates_first_edition_april_2011():
    text = _bibliography()
    assert "First Edition, October 2014" not in text
    assert "1st edition, April 2011, Addendum 1 October 2014" in text


def test_lateral_bibliography_keeps_the_2a_wsd_sand_reference():
    assert "API RP 2A-WSD, Twenty-First Edition, December 2000" in _bibliography()
