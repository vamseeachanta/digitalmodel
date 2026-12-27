"""FOWT standards citation pages resolve from this checkout (#574).

Each page under knowledge/wikis/engineering-standards/wiki/standards/ must
carry code_id, publisher and revision frontmatter that a fail-closed
``validate_citation`` accepts by direct file read. Editions are the ones the
publishers list on their product pages (see each page's source line).
"""
from __future__ import annotations

from pathlib import Path

import pytest

from digitalmodel.citations import (
    Citation,
    CitationResolutionError,
    validate_citation,
)

REPO_ROOT = Path(__file__).resolve().parents[2]
WIKI_DIR = "wikis/engineering-standards/wiki/standards/"

# (file, code_id, publisher, revision)
FOWT_PAGES = [
    ("iec-61400-3-2.md", "IEC 61400-3-2", "IEC", "2025"),
    ("dnv-st-0119.md", "DNV-ST-0119", "DNV", "2026-10"),
    ("dnv-rp-0286.md", "DNV-RP-0286", "DNV", "2019-05 amended 2021-10"),
    ("dnv-st-0126.md", "DNV-ST-0126", "DNV", "2021-12"),
    ("dnv-st-0358.md", "dnv-st-0358", "DNV", "2017-09 amended 2022-07"),
    ("dnv-rp-0360.md", "DNV-RP-0360", "DNV", "2016-03 amended 2021-10"),
    ("api-rp-2sim.md", "API RP 2SIM", "API", "2014-11"),
]


def _citation(filename: str, code_id: str, publisher: str, revision: str) -> Citation:
    return Citation(
        code_id=code_id,
        publisher=publisher,
        revision=revision,
        section="Scope (publisher product page)",
        wiki_path=WIKI_DIR + filename,
    )


@pytest.mark.parametrize("filename,code_id,publisher,revision", FOWT_PAGES)
def test_fowt_standard_page_resolves(filename, code_id, publisher, revision):
    validate_citation(
        _citation(filename, code_id, publisher, revision), repo_root=REPO_ROOT
    )


@pytest.mark.parametrize(
    "code_id,filename",
    [("DNV-ST-0126", "dnv-st-0126.md"), ("API RP 2SIM", "api-rp-2sim.md")],
)
def test_structural_health_references_resolve(code_id, filename):
    """The two standards named in structural_health.py have pages."""
    source = (
        REPO_ROOT
        / "src/digitalmodel/structural/offshore_resilience/structural_health.py"
    ).read_text(encoding="utf-8")
    assert code_id in source
    row = next(r for r in FOWT_PAGES if r[0] == filename)
    validate_citation(_citation(*row), repo_root=REPO_ROOT)


@pytest.mark.parametrize(
    "field,value",
    [("revision", "2019"), ("publisher", "DNV GL"), ("code_id", "DNV-ST-0126-X")],
)
def test_wrong_metadata_still_fails_closed(field, value):
    row = dict(zip(("filename", "code_id", "publisher", "revision"), FOWT_PAGES[3]))
    row[field] = value
    with pytest.raises(CitationResolutionError, match="frontmatter_mismatch"):
        validate_citation(_citation(**row), repo_root=REPO_ROOT)


def test_cross_links_index_names_every_page():
    index = (REPO_ROOT / "knowledge/wikis/cross-links.md").read_text(encoding="utf-8")
    for filename, code_id, *_ in FOWT_PAGES:
        assert f"engineering-standards/wiki/standards/{filename}" in index
        assert (REPO_ROOT / "knowledge" / WIKI_DIR / filename).is_file()
