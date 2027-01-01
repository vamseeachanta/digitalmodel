# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Emit an offline S12 applicability checklist as JSON on standard output.

Run with ``python scripts/reporting/build_cp_s12_qualification.py``. Successful
execution means that a checklist was produced, not that a design passed.
All checks remain NOT_EVALUATED; this tool cannot select engineering treatments.
``select_bracelet_depletion_rule`` maps declared bracelet evidence to clause
6.7.6 or 6.7.7 and a Table 6.9.1 row label; it computes no area or mass.
It imports no CP engine and does not register a case or admit an edition.

Source: DNV RP B401, Cathodic Protection Design (1993), clauses 6.3.16-6.3.17
(printed p. 16) and 6.7.2-6.7.7 (printed p. 23). Exact source identity and
page locators come from docs/domains/cathodic_protection/benchmarks/S12.json.
No numerical standard values or engineering equations are transcribed here.
"""

from __future__ import annotations

from collections.abc import Mapping
from copy import deepcopy
import json
from pathlib import Path
from typing import Any


ROOT = Path(__file__).resolve().parents[2]
SPEC = ROOT / "docs/domains/cathodic_protection/benchmarks/S12.json"
# Source identity pinned by S12.json; the public source bytes matched this
# digest during source retrieval. Offline reporting does not recheck those bytes.
SOURCE_SHA256 = "6e3b0008e41dc030f1a353d3d8d3c18bbb894712ed6992442809e762d2e9f13a"
SOURCE_METADATA = {
    "document": "DNV RP B401, Cathodic Protection Design",
    "edition": "1993",
    "url": "https://rules.dnv.com/docs/pdf/dnvpm/codes/docs/1993-00/RP-B401.pdf",
    "sha256": SOURCE_SHA256,
    "pdf_pages": 46,
}
# Pin only the references emitted by this checklist. These are bibliographic
# locators from S12.json, not qualified cells, equations or applicability rules.
CITATION_METADATA = {
    "tsa": {"locator": "6.3.16-6.3.17", "printed_page": 16, "pdf_page": 17},
    "mass_output": {
        "locator": "7.7-7.8",
        "printed_page": 28,
        "pdf_page": 29,
        "printed_page_end": 29,
        "pdf_page_end": 30,
    },
    "resistance": {"locator": "Table 6.7.1", "printed_page": 22, "pdf_page": 23},
    "depletion": {"locator": "6.7.2-6.7.7", "printed_page": 23, "pdf_page": 24},
    "utilisation": {"locator": "Table 6.9.1", "printed_page": 25, "pdf_page": 26},
}

# Each record describes an unresolved applicability decision, not an engineering
# acceptance criterion. Citations resolve against the existing S12 specification.
CHECKS = (
    {
        "check_id": "tsa_thickness_basis",
        "references": ("tsa",),
        "reason": "The declared TSA thickness and its applicability are unset.",
        "required_evidence": [
            "Independently declared nominal sprayed-aluminium thickness and unit.",
            "Qualification against the nominal-thickness basis in clause 6.3.16.",
            "Interface-temperature evidence and applicability of clause 6.3.17.",
        ],
        "next_action": "Record the thickness and temperature basis before selecting mean demand.",
    },
    {
        "check_id": "tsa_initial_final_treatment",
        "references": ("tsa", "mass_output"),
        "reason": (
            "Clause 6.3.16 excludes the bare-steel initial/final density basis; "
            "an installed-arrangement output treatment has not been qualified."
        ),
        "required_evidence": [
            "An explicit TSA initial/final applicability decision under clause 6.3.16.",
            "Its effect on the installed-arrangement assessment under clauses 7.7-7.8.",
        ],
        "next_action": (
            "Qualify the TSA treatment separately; neither zero demand nor "
            "later-edition densities may fill this gap."
        ),
    },
    {
        "check_id": "bracelet_depletion_applicability",
        "references": ("resistance", "depletion", "utilisation"),
        "reason": (
            "Bracelet subtype, mounting and depleted geometry are unset; "
            "the clause 6.7.6/6.7.7 rule in select_bracelet_depletion_rule "
            "has no declared S12 evidence to apply to."
        ),
        "required_evidence": [
            "Subtype and mounting, including coating, exposed ends and gap treatment.",
            "Evidence for or against the pipeline half-shell conditions of clause 6.7.6.",
            "Applicable resistance shape in Table 6.7.1 and clause 6.7.7 applicability.",
            "Consistent fresh/final geometry, net mass, inserts and utilisation basis.",
        ],
        "next_action": (
            "Qualify the depletion rule before computing final exposed area; "
            "the word bracelet alone does not establish pipeline applicability."
        ),
    },
)


BRACELET_FLAGS = (
    "pipeline_application",
    "ends_flush_with_concrete_weight_coating",
    "gaps_filled_with_mastic",
)
# Table 6.9.1 row labels (printed p. 25); the factors themselves are not copied.
BRACELET_UTILISATION_ROWS = {
    "half_shell": "Bracelet, half-shell type",
    "segmented": "Bracelet, segmented type",
}
# Table 6.7.1 row (printed p. 22) whose formula clause 6.7.7 names.
BRACELET_RESISTANCE_ROW = "Short flush-mounted, bracelet and other flush-mounted shapes"


def select_bracelet_depletion_rule(evidence: Mapping[str, Any]) -> dict[str, Any]:
    """Return the 1993 depletion clause and table rows for declared bracelet evidence.

    Accepted input: a mapping with exactly ``subtype`` (``"half_shell"`` or
    ``"segmented"``) and the three Python ``bool`` flags in ``BRACELET_FLAGS``.
    Any other type, including NumPy booleans, integers, NaN and None, is refused.

    Clause 6.7.6 applies only to a pipeline half-shell bracelet whose ends are
    flush with concrete weight coating and whose gaps are mastic-filled. Table
    6.7.1 puts bracelets in the row whose formula clause 6.7.7 names, so every
    other bracelet uses clause 6.7.7. The result is a source rule only: the
    evidence itself, final geometry and utilisation values are not qualified.
    """
    if not isinstance(evidence, Mapping):
        raise ValueError("Bracelet evidence must be a mapping")
    expected = {"subtype", *BRACELET_FLAGS}
    if set(evidence) != expected:
        raise ValueError(f"Bracelet evidence fields must be exactly {sorted(expected)}")
    subtype = evidence["subtype"]
    if type(subtype) is not str or subtype not in BRACELET_UTILISATION_ROWS:
        raise ValueError(
            f"Bracelet subtype must be one of {sorted(BRACELET_UTILISATION_ROWS)}"
        )
    for field in BRACELET_FLAGS:
        if type(evidence[field]) is not bool:
            raise ValueError(f"Bracelet evidence {field} must be a Python bool")
    pipeline_basis = subtype == "half_shell" and all(
        evidence[field] for field in BRACELET_FLAGS
    )
    return {
        "status": "SOURCE_RULE_ONLY",
        "depletion_clause": "6.7.6" if pipeline_basis else "6.7.7",
        "final_area_basis": (
            "final exposed area from initial dimensions, net mass and utilisation"
            if pipeline_basis
            else "final exposed area equal to initial area facing the protected surface"
        ),
        "resistance_row": BRACELET_RESISTANCE_ROW,
        "utilisation_row": BRACELET_UTILISATION_ROWS[subtype],
        "numerical_results": None,
        "citations": {
            key: deepcopy(CITATION_METADATA[key])
            for key in ("resistance", "depletion", "utilisation")
        },
    }


def build_report(spec: Mapping[str, Any]) -> dict[str, Any]:
    """Return unresolved, cited decisions from the planning-only specification.

    Reject numerical or differently sourced specifications, including altered
    bibliography and citation records. This checks pinned metadata only; source
    bytes and engineering qualification require separate evidence. Supplied
    approval claims cannot upgrade these checks.
    """
    expected = {
        "case_id": "S12",
        "status": "specification_only",
        "executable": False,
        "numerical_inputs": None,
        "expected_results": None,
    }
    for key, value in expected.items():
        if key not in spec or type(spec[key]) is not type(value) or spec[key] != value:
            raise ValueError(f"S12 planning boundary violated: {key}")
    for section in ("source_document", "proposed_route", "citations"):
        if not isinstance(spec.get(section), Mapping):
            raise ValueError(f"S12 reference section must be a mapping: {section}")
    source = spec["source_document"]
    route = spec["proposed_route"]
    if source.get("edition") != "1993" or route.get("edition") != "1993":
        raise ValueError("S12 requires the specified 1993 source and route")
    if source.get("sha256") != SOURCE_SHA256:
        raise ValueError("S12 source digest differs from the pinned specification")
    for key, value in SOURCE_METADATA.items():
        if type(source.get(key)) is not type(value) or source[key] != value:
            raise ValueError(
                f"S12 source metadata differs from the pinned specification: {key}"
            )

    rows = []
    for check in CHECKS:
        citations = {}
        for key in check["references"]:
            citation = spec["citations"].get(key)
            if not isinstance(citation, Mapping) or not citation.get("locator"):
                raise ValueError(f"Missing S12 citation or locator: {key}")
            expected_citation = CITATION_METADATA[key]
            if set(citation) != set(expected_citation) or any(
                type(citation[field]) is not type(value) or citation[field] != value
                for field, value in expected_citation.items()
            ):
                raise ValueError(
                    f"S12 citation metadata differs from the pinned specification: {key}"
                )
            citations[key] = deepcopy(citation)
        rows.append(
            {
                **deepcopy({k: v for k, v in check.items() if k != "references"}),
                "status": "NOT_EVALUATED",
                "selected_treatment": None,
                "citations": citations,
            }
        )
    return {
        "case_id": "S12",
        "status": "NOT_EVALUATED",
        "executable": False,
        "numerical_results": None,
        "source_document": {
            key: source[key] for key in ("document", "edition", "url", "sha256")
        },
        "checks": rows,
        "limits": (
            "Applicability checklist only. Source bytes and engineering applicability "
            "are not verified offline. Source-cell/equation qualification, numerical "
            "inputs, independent hand results, tolerances, edition implementation "
            "and report release remain unresolved outside this checklist."
        ),
    }


def main() -> None:
    """Print a checklist; successful generation does not imply qualification."""
    spec = json.loads(SPEC.read_text(encoding="utf-8"))
    print(json.dumps(build_report(spec), indent=2))


if __name__ == "__main__":
    main()
