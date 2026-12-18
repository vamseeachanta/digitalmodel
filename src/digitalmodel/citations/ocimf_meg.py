# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""OCIMF Mooring Equipment Guidelines reference citations (#1823)."""

from pathlib import Path
from typing import Final, Optional

from digitalmodel.citations.schema import Citation, CitedValue, validate_citation


# OCIMF Mooring Equipment Guidelines. Templates match the wiki frontmatter of
# wikis/marine-engineering/wiki/standards/ocimf-meg{3,4}.md (#1823).
_OCIMF_MEG_CITATION_TEMPLATES: Final[dict[str, dict[str, str]]] = {
    "MEG3": {
        "code_id": "OCIMF-MEG3",
        "publisher": "Oil Companies International Marine Forum",
        "revision": "3rd edition, 2008",
        "wiki_path": "wikis/marine-engineering/wiki/standards/ocimf-meg3.md",
    },
    "MEG4": {
        "code_id": "OCIMF-MEG4",
        "publisher": "Oil Companies International Marine Forum",
        "revision": "4th edition, 2018",
        "wiki_path": "wikis/marine-engineering/wiki/standards/ocimf-meg4.md",
    },
}


def get_ocimf_meg_reference(
    edition: str, section: str, *, note: str = "", repo_root: Optional[Path] = None
) -> CitedValue:
    """Return a validated OCIMF Mooring Equipment Guidelines reference citation.

    edition is "MEG3" (3rd edition, 2008) or "MEG4" (4th edition, 2018),
    case-insensitive. section names the clause, annex or figure, for example
    "Annex A, Figure A5". The value is a sentinel; the citation is the payload.
    Editions are not substituted for each other: a MEG3-derived value keeps its
    MEG3 citation. Fail-closed when the wiki page is missing or mismatched;
    defers to the resolver when repo_root is None.
    """
    key = edition.strip().upper() if isinstance(edition, str) else edition
    if key not in _OCIMF_MEG_CITATION_TEMPLATES:
        raise ValueError(
            f"Unknown OCIMF MEG edition: {edition!r}; expected one of "
            f"{sorted(_OCIMF_MEG_CITATION_TEMPLATES)}"
        )
    citation = Citation(
        section=section,
        note=note,
        **_OCIMF_MEG_CITATION_TEMPLATES[key],
    )
    validate_citation(citation, repo_root=repo_root)
    return CitedValue(value=1.0, citation=citation, units="reference")
