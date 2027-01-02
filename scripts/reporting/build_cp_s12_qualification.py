# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Emit an offline S12 applicability checklist as JSON on standard output.

Run with ``python scripts/reporting/build_cp_s12_qualification.py``. Successful
execution means that a checklist was produced, not that a design passed.
All checks remain NOT_EVALUATED; this tool cannot select engineering treatments.
The generic riser assumptions select a depletion clause and a Table 6.9.1
default utilisation factor. Neither area nor mass is calculated.
It imports no CP engine and does not register a case or admit an edition.

Source: DNV RP B401, Cathodic Protection Design (1993), clauses 6.3.16-6.3.17
(printed p. 16) and 6.7.2-6.7.7 (printed p. 23). Exact source identity and
page locators come from docs/domains/cathodic_protection/benchmarks/S12.json.
The two bracelet factors come from Table 6.9.1 (printed p. 25).
The TSA mean current density rule comes from clauses 6.3.16-6.3.17 (printed p. 16).
"""

from __future__ import annotations

from collections.abc import Mapping
from copy import deepcopy
import json
import math
from pathlib import Path
from typing import Any

from digitalmodel.common.validate import finite, positive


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
            "The generic segmented bracelet sits flush against the riser with "
            "exposed ends, no concrete weight coating and open gaps. This "
            "assumption excludes clause 6.7.6. Geometry remains unverified."
        ),
        "required_evidence": [
            "Confirmation of the assumed mounting and default utilisation basis.",
            "Initial area facing the riser for the clause 6.7.7 depletion model.",
            "Consistent fresh/final geometry, net mass, inserts and utilisation basis.",
        ],
        "next_action": (
            "Document the segment dimensions and derive the area facing the riser."
        ),
    },
)


BRACELET_FLAGS = (
    "pipeline_application",
    "ends_flush_with_concrete_weight_coating",
    "gaps_filled_with_mastic",
)
# DNV RP B401 (1993), Table 6.9.1, printed p. 25, utilisation factor column.
BRACELET_UTILISATION_ROWS = {
    "half_shell": ("Bracelet, half-shell type", 0.80),
    "segmented": ("Bracelet, segmented type", 0.75),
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
    other bracelet uses clause 6.7.7. The dimensionless utilisation factor
    is the source default under clause 6.9.2. The installation and final
    geometry still require verification.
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
    row, factor = BRACELET_UTILISATION_ROWS[subtype]
    return {
        "status": "SOURCE_RULE_ONLY",
        "depletion_clause": "6.7.6" if pipeline_basis else "6.7.7",
        "final_area_basis": (
            "final exposed area from initial dimensions, net mass and utilisation"
            if pipeline_basis
            else "final exposed area equal to initial area facing the protected surface"
        ),
        "resistance_row": BRACELET_RESISTANCE_ROW,
        "utilisation_row": row,
        "utilisation_factor": {
            "value": factor,
            "unit": "dimensionless",
            "clause": "6.9.2",
            "condition": "Default unless the operator specifies or approves an alternative.",
        },
        "numerical_results": None,
        "citations": {
            key: deepcopy(CITATION_METADATA[key])
            for key in ("resistance", "depletion", "utilisation")
        },
    }


# DNV RP B401 (1993), clause 6.3.16, printed p. 16: average design current
# density for a thermally sprayed aluminium coating of 200 um nominal thickness.
TSA_NOMINAL_THICKNESS_UM = 200.0
TSA_MEAN_CURRENT_DENSITY_A_M2 = 0.010
# Clause 6.3.17: internally heated components add this per degC that the
# metal/seawater interface exceeds 25 degC.
TSA_HEATED_INCREMENT_A_M2_PER_DEGC = 0.0002
TSA_HEATED_THRESHOLD_DEGC = 25.0
TSA_FIELDS = (
    "nominal_thickness_um",
    "internally_heated",
    "interface_temperature_degc",
)


def select_tsa_mean_current_density(evidence: Mapping[str, Any]) -> dict[str, Any]:
    """Return the 1993 average design current density for a declared TSA zone.

    Accepted input: a mapping with exactly ``nominal_thickness_um`` (finite and
    positive, um), ``internally_heated`` (a Python ``bool``) and
    ``interface_temperature_degc`` (finite, degC). Booleans, NumPy booleans,
    NaN, infinity, None, complex, text, dates, time spans and masked values
    are refused.

    Clause 6.3.16 gives 0.010 A/m2 for a 200 um nominal coating. A thickness
    within ``math.isclose(rel_tol=1e-9)`` of 200 um is on that basis; any other
    thickness is reported as outside it, with no density. Clause 6.3.17 adds
    0.0002 A/m2 per degC above 25 degC only for an internally heated component;
    25 degC itself (to the same tolerance) adds nothing. Clause 6.3.16 excludes
    the initial/final densities; the installed-arrangement treatment stays
    unresolved and is returned as None, never zero.
    """
    if not isinstance(evidence, Mapping):
        raise ValueError("TSA evidence must be a mapping")
    if set(evidence) != set(TSA_FIELDS):
        raise ValueError(f"TSA evidence fields must be exactly {sorted(TSA_FIELDS)}")
    thickness = positive("nominal_thickness_um", evidence["nominal_thickness_um"])
    temperature = finite(
        "interface_temperature_degc", evidence["interface_temperature_degc"]
    )
    heated = evidence["internally_heated"]
    if type(heated) is not bool:
        raise ValueError("TSA evidence internally_heated must be a Python bool")
    on_basis = math.isclose(thickness, TSA_NOMINAL_THICKNESS_UM, rel_tol=1e-9)
    density = None
    if on_basis:
        excess = temperature - TSA_HEATED_THRESHOLD_DEGC
        if math.isclose(temperature, TSA_HEATED_THRESHOLD_DEGC, rel_tol=1e-9):
            excess = 0.0
        applies = heated and excess > 0
        value = TSA_MEAN_CURRENT_DENSITY_A_M2
        if applies:
            value = round(value + TSA_HEATED_INCREMENT_A_M2_PER_DEGC * excess, 12)
        density = {
            "value": value,
            "unit": "A/m2",
            "clause": "6.3.16; 6.3.17" if applies else "6.3.16",
        }
    return {
        "status": "SOURCE_RULE_ONLY" if on_basis else "OUTSIDE_SOURCE_BASIS",
        "mean_current_density": density,
        "initial_final_current_density": None,
        "initial_final_treatment": (
            "Clause 6.3.16 excludes the initial/final densities of clauses "
            "6.3.1-6.3.4; the installed-arrangement treatment is unresolved."
        ),
        "numerical_results": None,
        "citations": {"tsa": deepcopy(CITATION_METADATA["tsa"])},
    }


def build_report(spec: Mapping[str, Any]) -> dict[str, Any]:
    """Return unresolved, cited decisions from the planning-only specification.

    Accept an S12 planning mapping with pinned source and citation metadata,
    no numerical vector and the segmented riser declaration (all three
    bracelet flags must be Python False). Source bytes and engineering
    qualification require separate evidence. Supplied approval claims cannot
    upgrade these checks.
    """
    if not isinstance(spec, Mapping):
        raise ValueError("S12 specification must be a mapping")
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
    if type(route.get("edition")) is not str or route["edition"] != "1993":
        raise ValueError("S12 requires the specified 1993 source and route")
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
            if not isinstance(citation, Mapping) or "locator" not in citation:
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
        row = {
            **deepcopy({k: v for k, v in check.items() if k != "references"}),
            "status": "NOT_EVALUATED",
            "selected_treatment": None,
            "citations": citations,
        }
        if check["check_id"] == "bracelet_depletion_applicability":
            assumptions = spec.get("bracelet_assumptions")
            rule = select_bracelet_depletion_rule(assumptions)
            if assumptions["subtype"] != "segmented" or any(
                assumptions[flag] for flag in BRACELET_FLAGS
            ):
                raise ValueError("S12 bracelet_assumptions differ from the generic riser")
            row["assumptions"] = dict(assumptions)
            row["source_rule"] = rule
        rows.append(row)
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
            "are not verified offline. Remaining source cells, equations, numerical "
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
