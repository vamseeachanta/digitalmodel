"""API RP 2GEO edition label in the lateral soil response citations, piles.py
and the geotechnical agent pack (#6183).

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


def test_piles_docstring_names_rp_2geo_first_edition_april_2011():
    import digitalmodel.geotechnical.piles as piles

    doc = piles.__doc__
    assert "Spec 2GEO" not in doc
    assert "API RP 2GEO / ISO 19901-4, 1st edition, April 2011" in doc
    # The clause numbers were read from a page proof; the docstring says so.
    assert "page proof" in doc
    assert "not checked against the published edition" in doc


def test_agent_pack_names_rp_2geo_not_spec():
    pack = Path(geotechnical.__file__).parent / "docs" / "agent-pack.md"
    text = pack.read_text(encoding="utf-8")
    assert "Spec 2GEO" not in text
