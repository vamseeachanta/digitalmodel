"""Registry of citation-emitting getters for standards-derived constants.

Mooring line strength factors use ABS; anchor screening retains DNV-OS-E301.

Each getter returns a CitedValue whose citation is validated before return
(fail-closed per #2481 D2).
"""
from __future__ import annotations

from dataclasses import asdict
from enum import Enum
from pathlib import Path
from typing import Final, Optional

from digitalmodel.citations.schema import (
    Citation,
    CitedValue,
    validate_citation,
)


class MooringCondition(str, Enum):
    """ABS Table 3 DEC cases; damaged means one broken line at new equilibrium."""

    INTACT_DYNAMIC = "intact-dynamic"
    DAMAGED_DYNAMIC = "damaged-dynamic"
    INTACT_QUASI_STATIC = "intact-quasi-static"
    DAMAGED_QUASI_STATIC = "damaged-quasi-static"


# The ABS record lives in the engineering-standards wiki (#4253).
ABS_POSITION_MOORING_WIKI_PATH: Final = (
    "wikis/engineering-standards/wiki/standards/abs-position-mooring.md"
)

_ABS_POSITION_MOORING_CITATION_TEMPLATE: Final = {
    "code_id": "ABS-POSITION-MOORING",
    "publisher": "ABS",
    "revision": "2022-04",
    "wiki_path": ABS_POSITION_MOORING_WIKI_PATH,
}


_DNV_OS_E301_CITATION_TEMPLATE: Final = {
    "code_id": "DNV-OS-E301",
    "publisher": "DNV",
    "revision": "2021-07",
    "wiki_path": "wikis/engineering/wiki/standards/dnv-os-e301.md",
}

_DNV_RP_F103_CITATION_TEMPLATE: Final = {
    "code_id": "dnv-rp-f103",
    "publisher": "DNV",
    "revision": "2010",
    "wiki_path": "wikis/engineering-standards/wiki/standards/dnv-rp-f103.md",
}

_EN400_CITATION_TEMPLATE: Final = {
    "code_id": "EN400",
    "publisher": "USNA",
    "revision": "Summer 2020",
    "wiki_path": "wikis/marine-engineering/wiki/standards/en400.md",
}

# ABS Guide for Position Mooring Systems, April 2022, Section 3/7.7, Table 3.
# https://ww2.eagle.org/content/dam/eagle/rules-and-guides/archives/offshore/292-position-mooring-systems/position-mooring-guide-apr22.pdf
# DEC mobile/permanent mooring: minimum breaking strength / maximum line load.
# Checked against the publisher copy (sha256 97335fe8..., page 36) on 26 Dec 2026
# (#4253); the transient rows of the same table are 1.18 quasi-static and 1.05 dynamic.
# DNV-OS-E301 July 2021 Ch.2 Sec.2 [4.2.1]/[4.3.1], Tables 1/2 instead
# applies separate partial factors to pretension and environmental tension.
_MOORING_SAFETY_FACTORS: Final[dict[MooringCondition, tuple[float, str]]] = {
    MooringCondition.INTACT_DYNAMIC: (
        1.67, "Section 3/7.7, Table 3 (DEC, all intact, dynamic)"),
    MooringCondition.DAMAGED_DYNAMIC: (
        1.25, "Section 3/7.7, Table 3 (DEC, one broken line at new equilibrium, dynamic)"),
    MooringCondition.INTACT_QUASI_STATIC: (
        2.00, "Section 3/7.7, Table 3 (DEC, all intact, quasi-static)"),
    MooringCondition.DAMAGED_QUASI_STATIC: (
        1.43, "Section 3/7.7, Table 3 (DEC, one broken line at new equilibrium, quasi-static)"),
}


def mooring_strength_factor_details(
    condition: Optional[MooringCondition], factor: float
) -> dict:
    """Return a validated basis and serializable citation for a matching factor."""
    if condition is None or factor != _MOORING_SAFETY_FACTORS[condition][0]:
        return {"strength_factor_basis": "Unsourced scalar line-strength check",
                "strength_factor_citation": None}
    cited = get_mooring_safety_factor(condition)
    return {
        "strength_factor_basis": (
            "ABS Guide for Position Mooring Systems, April 2022, "
            f"{cited.citation.section}, scalar line-strength factor"
        ),
        "strength_factor_citation": asdict(cited.citation),
    }


def describe_mooring_strength_factor(condition: Optional[MooringCondition], factor: float) -> str:
    """Identify the validated registry row matching an applied scalar factor."""
    return mooring_strength_factor_details(condition, factor)["strength_factor_basis"]


_DNVGL_ST_E271_CITATION_TEMPLATE: Final = {
    "code_id": "dnvgl-st-e271",
    "publisher": "DNV",
    "revision": "2017",
    "wiki_path": "wikis/marine-engineering/wiki/standards/dnvgl-st-e271.md",
}

# DNVGL-ST-E271 (DNV 2.7-1) offshore-container design factors.
_OFFSHORE_CONTAINER_FACTORS: Final[dict[str, tuple[float, str]]] = {
    "primary_structure_load": (2.5, "Section 4.2.3.1 (FL = 2.5 R g)"),
    "padeye_load": (3.0, "Section 4.2.3.1 (Fp = 3 R g over n-1 pad eyes)"),
    "single_padeye_load": (5.0, "Section 4.2.3.1 (single pad eye Fp = 5 R g)"),
    "allowable_usage_factor": (0.85, "Section 4.2.1 (sigma_e <= 0.85 C; steel C = Re)"),
    "default_sling_angle_to_vertical_deg": (45.0, "Section 4.2.3.1 (v = 45 deg default)"),
}


def get_offshore_container_factor(
    name: str, *, repo_root: Optional[Path] = None
) -> CitedValue:
    """Return a DNVGL-ST-E271 (DNV 2.7-1) offshore-container design factor.

    Fail-closed: raises CitationResolutionError if the cited wiki page is missing
    or its frontmatter no longer matches the citation. When repo_root is None,
    defers to the resolver (LLM_WIKI_PATH precedence chain).
    """
    if name not in _OFFSHORE_CONTAINER_FACTORS:
        raise ValueError(f"Unknown offshore-container factor: {name!r}")
    value, section = _OFFSHORE_CONTAINER_FACTORS[name]
    citation = Citation(
        section=section,
        note=f"DNV 2.7-1 offshore-container design factor: {name}",
        **_DNVGL_ST_E271_CITATION_TEMPLATE,
    )
    validate_citation(citation, repo_root=repo_root)
    units = "deg" if name.endswith("_deg") else "dimensionless"
    return CitedValue(value=value, citation=citation, units=units)


def get_mooring_safety_factor(
    condition: MooringCondition, *, repo_root: Optional[Path] = None
) -> CitedValue:
    """Return the ABS April 2022 DEC line strength factor for the analysis type.

    Damaged cases cover one broken line at new equilibrium, not the transient.
    These are the mobile/permanent mooring rows; material-specific fibre-rope
    criteria in Table 3 require separate checking.
    These scalar factors do not implement the DNV partial-factor method.

    Fail-closed: raises CitationResolutionError if the cited wiki page is missing
    or its frontmatter no longer matches the citation.

    When repo_root is None, defers to the resolver (LLM_WIKI_PATH precedence chain).
    """
    if condition not in _MOORING_SAFETY_FACTORS:
        raise ValueError(f"Unknown mooring condition: {condition!r}")
    value, section = _MOORING_SAFETY_FACTORS[condition]
    citation = Citation(
        section=section,
        note=f"Design factor for {condition.value} condition",
        **_ABS_POSITION_MOORING_CITATION_TEMPLATE,
    )
    validate_citation(citation, repo_root=repo_root)
    return CitedValue(value=value, citation=citation, units="dimensionless")


# Suction-anchor foundation (geotechnical) screening factor (#6067).
# 1.5 is a project screening assumption. The citation edition is July 2021,
# but neither its clause nor its factor has been read, so both are unverified.
# Separate, older reference (worker's reading, not independently confirmed):
# DNV-OS-E301 October 2010 puts anchors in Ch.2 Sec.4 (Sec.2 holds line
# tension), and Ch.2 Sec.4 F101 sends suction-anchor foundations to
# DNV-OS-C101 Sec.11. The 2010 locator is labelled 2010 and never stands as a
# 2021 locator. DNV-RP-E301 (fluke anchors) does not apply to suction anchors.
_ANCHOR_SAFETY_FACTOR: Final[tuple[float, str]] = (
    1.5,
    "July 2021 clause and factor unverified; 1.5 is a project assumption for "
    "suction anchors (separate reference, Oct 2010 edition: Ch.2 Sec.4 F101 "
    "refers suction-anchor foundations to DNV-OS-C101 Sec.11)",
)


def get_anchor_safety_factor(*, repo_root: Optional[Path] = None) -> CitedValue:
    """Return the assumed suction-anchor geotechnical screening factor (1.5).

    Project assumption, cited against DNV-OS-E301 July 2021 with the clause and
    factor unverified; the real partial factor depends on anchor type, limit
    state and consequence class. Fail-closed when the cited wiki page is
    missing/mismatched; defers to the resolver when repo_root is None.
    """
    value, section = _ANCHOR_SAFETY_FACTOR
    citation = Citation(
        section=section,
        note="Suction-anchor foundation screening factor: project assumption; July 2021 clause and factor unverified",
        **_DNV_OS_E301_CITATION_TEMPLATE,
    )
    validate_citation(citation, repo_root=repo_root)
    return CitedValue(value=value, citation=citation, units="dimensionless")


def get_dnv_f103_reference(
    section: str, *, note: str = "", repo_root: Optional[Path] = None
) -> CitedValue:
    """Return a validated DNV-RP-F103 reference citation.

    Use for F103 calculations whose numeric values come from multiple standard
    locations instead of one scalar constant. The value is a sentinel; the
    citation is the payload.
    """
    citation = Citation(
        section=section,
        note=note,
        **_DNV_RP_F103_CITATION_TEMPLATE,
    )
    validate_citation(citation, repo_root=repo_root)
    return CitedValue(value=1.0, citation=citation, units="reference")


def get_en400_reference(
    section: str, *, note: str = "", repo_root: Optional[Path] = None
) -> CitedValue:
    """Return a validated EN400 reference citation.

    EN400 (USNA *Principles of Ship Performance*, Summer 2020) is the teaching
    source the naval_architecture fundamentals/hydrostatics/stability/resistance
    calcs derive from. The value is a sentinel; the citation is the payload.
    """
    citation = Citation(
        section=section,
        note=note,
        **_EN400_CITATION_TEMPLATE,
    )
    validate_citation(citation, repo_root=repo_root)
    return CitedValue(value=1.0, citation=citation, units="reference")


def get_ittc78_transfer_reference(*, repo_root: Optional[Path] = None) -> CitedValue:
    """Validated reference to the simplified ITTC-78 resistance transfer.

    Source: https://ittc.info/media/11796/75-02-03-014.pdf (2021, Revision 05).
    Sections 2.3 and 2.4.1 identify model-test analysis and ship total resistance.
    This getter does not imply that omitted air/appendage corrections are implemented.
    The wiki target must be provisioned by its owner; missing configuration fails closed.
    """
    citation = Citation(
        code_id="ITTC-7.5-02-03-01.4",
        publisher="ITTC",
        revision="2021 Revision 05",
        section="Sections 2.3 and 2.4.1 (model resistance analysis and ship total resistance)",
        wiki_path="wikis/marine-engineering/wiki/standards/ittc-1978-performance-prediction.md",
        source_sibling="generic",
        note="Simplified form-factor resistance transfer; caller-declared allowances only",
    )
    validate_citation(citation, repo_root=repo_root)
    return CitedValue(value=1.0, citation=citation, units="reference")


def get_pianc_depth_band_reference(*, repo_root: Optional[Path] = None) -> CitedValue:
    """Validate the published PIANC depth-band reference against a wiki record.

    PIANC (1992) attribution is verified in ITTC (2002), Appendix A.1, p. 201,
    and Rzeszutko et al. (2026), section 1. No unverified PIANC clause is claimed.
    A maintainer must provision the wiki target; missing records fail closed.
    """
    citation = Citation(
        code_id="PIANC-DEPTH-BANDS",
        publisher="ITTC",
        revision="2002",
        section="23rd ITTC, volume I, Appendix A.1, p. 201 (PIANC 1992 attribution)",
        wiki_path="wikis/marine-engineering/wiki/standards/pianc-depth-bands.md",
        source_sibling="generic",
        note=("h/T cutoffs 3.0, 1.5, 1.2; equalities assigned locally to shallower class. "
              "https://www.vliz.be/imisdocs/publications/139636.pdf; "
              "Rzeszutko, Zentari, Stachel, el Moctar (2026), Applied Ocean Research "
              "176, 105289, section 1, https://doi.org/10.1016/j.apor.2026.105289"),
    )
    validate_citation(citation, repo_root=repo_root)
    return CitedValue(value=1.0, citation=citation, units="reference")
