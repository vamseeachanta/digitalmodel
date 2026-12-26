"""Packaged public-reference records, validated by the existing citation schema.

These records contain source locators and scope, never standards text/tables.
Calculation-time resolution is bounded to this package, including in a wheel.
"""

from pathlib import Path
import math

import numpy as np

from digitalmodel.citations.schema import Citation, validate_citation

_BASIS_ROOT = Path(__file__).parent / "basis"
_RECORDS = {
    "pressure": (
        "asme-b31-3",
        "ASME",
        "2024",
        "304.1.1; 304.1.2(a), eq. (3a); 304.1.2(b)",
    ),
    "hydro": ("asme-b31-3", "ASME", "2024", "345.4.2, eq. (24); 345.2.1(a)"),
    "flexibility": (
        "asme-b31-3",
        "ASME",
        "2024",
        "302.3.5(d), eq. (1a) and (1b); 319.2.3; 319.4.1 (criterion constant is caller input)",
    ),
    "guided_cantilever": (
        "guided-cantilever",
        "Public engineering references",
        "2026-12-26",
        "Guided-cantilever leg L = sqrt(3 E D delta / SA); fixed-guided beam M = 6EI delta/L^2",
    ),
    "b31_1": (
        "asme-b31-1",
        "ASME",
        "edition not checked",
        "Straight pipe under internal pressure, minimum wall equation",
    ),
    "b31_4": (
        "asme-b31-4",
        "ASME",
        "edition not checked",
        "Pressure design of steel pipe, t = PD/(2S), S = F E SMYS",
    ),
    "b31_8": (
        "asme-b31-8",
        "ASME",
        "edition not checked",
        "Steel pipe design formula, P = (2St/D) F E T",
    ),
    "bolting": (
        "asme-pcc-1",
        "ASME",
        "2019",
        "Sections 8, 11, 12; Appendices O and P; separate BPVC VIII-1 Appendix 2 load screen",
    ),
    "hydraulics": (
        "pipe-flow",
        "Public engineering references",
        "2026-11-02",
        "Continuity; Darcy-Weisbach; Swamee-Jain 1976; integrated isothermal momentum",
    ),
    "velocity": (
        "ashrae-fundamentals",
        "ASHRAE",
        "2017",
        "Chapter 22, Table 22, selected water-service upper bounds",
    ),
    "erosion": ("api-rp-14e", "API", "1991", "Fifth edition, 2.5(a), eq. (2.14)"),
    "b16_5": (
        "asme-b16-5",
        "ASME",
        "2013",
        "2.1 and 2.4, p. 2; 2.6, pp. 2-3; 8.2.2, p. 14 (rules only; ratings are user input)",
    ),
}


def citations(*keys: str) -> tuple[Citation, ...]:
    """Resolve every requested source record or fail before calculation."""
    result = []
    for key in keys:
        code, publisher, revision, section = _RECORDS[key]
        citation = Citation(
            code_id=code,
            publisher=publisher,
            revision=revision,
            section=section,
            wiki_path=f"wikis/{code}.md",
            source_sibling="generic",
            note="Public-reference locator only; no reproduced standard tables.",
        )
        validate_citation(citation, repo_root=_BASIS_ROOT)
        result.append(citation)
    return tuple(result)


def is_real(value: object) -> bool:
    """True for a Python or NumPy real scalar; False for Booleans (#5992)."""
    if isinstance(value, (bool, np.bool_)):
        return False
    return isinstance(value, (int, float, np.integer, np.floating))


def _isfinite(name: str, value: float) -> bool:
    """math.isfinite, with an integer too large for a float refused as ValueError (#7112, F5)."""
    try:
        return math.isfinite(value)
    except OverflowError:
        raise ValueError(f"{name} is too large for a float") from None


def positive(**values: float) -> None:
    """Reject missing, Boolean, nonnumeric, nonfinite and nonpositive inputs."""
    for name, value in values.items():
        if (
            not is_real(value)
            or not _isfinite(name, value)
            or value <= 0
        ):
            raise ValueError(f"{name} must be a finite positive number")


def nonnegative(**values: float) -> None:
    """Validate finite nonnegative scalars."""
    for name, value in values.items():
        if (
            not is_real(value)
            or not _isfinite(name, value)
            or value < 0
        ):
            raise ValueError(f"{name} must be a finite nonnegative number")
