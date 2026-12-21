"""Edition and citation sidecar of the API TR 5C3 collapse calculations (#4638)."""

import datetime
from pathlib import Path

from digitalmodel.citations.schema import Citation, CitedValue, validate_citation

_BASIS = Path(__file__).parent / "basis"

COLLAPSE_CITATION = Citation(
    code_id="API-TR-5C3",
    publisher="API",
    revision="2008",
    section="Collapse pressure by regime; clause number not checked against the licensed copy",
    wiki_path="wikis/api-tr-5c3.md",
)
WALL_SEARCH_NOTE = (
    "The wall search is this module's numerical inverse of the collapse "
    "pressure, not a procedure of the standard."
)


class APITR5C3Citations:
    """Edition attributes and cited forms, added beside the plain results.

    ``get_collapse_pressure`` and ``get_collapse_minimum_thickness`` of the host
    class keep their float returns. The cited methods call them and raise
    ``CitationResolutionError`` when the packaged page does not match.
    """

    # The edition the formulas follow; the 2018 text has not been compared.
    EDITION = "first"
    RELEASE_DATE = datetime.date(2008, 12, 1)

    def get_collapse_pressure_cited(self, t=None):
        """Collapse pressure (psi) at wall ``t`` (in) with its citation."""
        validate_citation(COLLAPSE_CITATION, repo_root=_BASIS)
        return CitedValue(self.get_collapse_pressure(t), COLLAPSE_CITATION, "psi")

    def get_collapse_minimum_thickness_cited(self, external_pressure=None):
        """Minimum wall (in) for collapse with the citation of the pressure formula."""
        citation = Citation(**{**vars(COLLAPSE_CITATION), "note": WALL_SEARCH_NOTE})
        validate_citation(citation, repo_root=_BASIS)
        return CitedValue(
            self.get_collapse_minimum_thickness(external_pressure), citation, "in")
