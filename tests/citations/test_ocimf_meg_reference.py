"""OCIMF MEG3/MEG4 references validate against their wiki records (#1823)."""

from pathlib import Path

import pytest

from digitalmodel.citations.ocimf_meg import get_ocimf_meg_reference
from digitalmodel.citations.schema import CitationResolutionError

FIXTURES = Path(__file__).parent / "fixtures" / "knowledge"


@pytest.mark.parametrize(
    ("edition", "code_id", "revision", "slug"),
    [
        ("MEG4", "OCIMF-MEG4", "4th edition, 2018", "ocimf-meg4.md"),
        ("MEG3", "OCIMF-MEG3", "3rd edition, 2008", "ocimf-meg3.md"),
    ],
)
def test_meg_reference_binds_edition(edition, code_id, revision, slug):
    reference = get_ocimf_meg_reference(
        edition, "Annex A, Figure A5", note="current coefficient", repo_root=FIXTURES,
    )
    citation = reference.citation
    assert reference.units == "reference"
    assert citation.code_id == code_id
    assert citation.revision == revision
    assert citation.publisher == "Oil Companies International Marine Forum"
    assert citation.section == "Annex A, Figure A5"
    assert citation.note == "current coefficient"
    assert citation.wiki_path == f"wikis/marine-engineering/wiki/standards/{slug}"


def test_meg_reference_edition_is_case_insensitive():
    reference = get_ocimf_meg_reference("meg4", "Annex A", repo_root=FIXTURES)
    assert reference.citation.code_id == "OCIMF-MEG4"


def test_meg_reference_rejects_unknown_edition():
    with pytest.raises(ValueError, match="MEG5"):
        get_ocimf_meg_reference("MEG5", "Annex A", repo_root=FIXTURES)


def test_meg_reference_fails_closed_without_record(tmp_path):
    with pytest.raises(CitationResolutionError, match="page_missing"):
        get_ocimf_meg_reference("MEG4", "Annex A", repo_root=tmp_path)
