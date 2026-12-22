"""Repeat with python -m pytest tests/structural/mesh_machine/test_schema.py.

Synthetic plate from the mesh machine plan, section 3, steps 1 and 5.
"""

import pytest
from pydantic import ValidationError

from digitalmodel.fea.mesh_machine.schema import EvidenceStatus, PlateCase


@pytest.fixture
def plate():
    return {
        "length": {"value": 1, "unit": "m"},
        "width": {"value": 1000, "unit": "mm"},
        "design_thickness": {"value": 10.000, "unit": "mm"},
        "youngs_modulus": {"value": 200, "unit": "GPa"},
        "poissons_ratio": 0.3,
        "support": "simply_supported",
        "pressure": {"value": 1, "unit": "kPa"},
    }


def test_hand_resultant(plate):
    case = PlateCase.model_validate(plate)
    # 10³ mm/m and 10³ Pa/kPa divided by 10⁶ Pa/MPa.
    assert case.length.mm == case.width.mm == 1000
    assert case.design_thickness.mm == 10
    assert case.youngs_modulus.mpa == 200_000
    assert case.pressure.mpa == 0.001
    # 0.001 N/mm² × (1000 × 1000) mm² = 1000 N.
    assert case.resultant_n == 1000
    assert case.allowable is case.basis is case.classification is None
    assert case.classification_status == EvidenceStatus.CLASSIFICATION_REVIEW_REQUIRED
    assert case.code_status == EvidenceStatus.NOT_ESTABLISHED


def test_signed_pressure_on_rectangle(plate):
    # Half the loaded width and reversed pressure give -1000/2 N.
    plate["width"]["value"] = 500
    plate["pressure"] = {"value": -0.001, "unit": "MPa"}
    assert PlateCase.model_validate(plate).resultant_n == -500


@pytest.mark.parametrize(
    ("field", "invalid"),
    [
        ("length", 1),
        ("length", {"value": 1, "unit": "kPa"}),
        ("width", {"value": 0, "unit": "m"}),
        ("design_thickness", {"value": 0, "unit": "mm"}),
        ("design_thickness", {"value": -1, "unit": "mm"}),
        ("youngs_modulus", {"value": 0, "unit": "MPa"}),
        ("poissons_ratio", 0.5),
        ("pressure", 1),
        ("pressure", {"value": 1}),
        ("pressure", {"value": 1, "unit": ""}),
        ("pressure", {"value": 1, "unit": "N"}),
        ("pressure", {"value": True, "unit": "kPa"}),
        ("pressure", {"value": float("nan"), "unit": "kPa"}),
        ("length", {"value": float("inf"), "unit": "m"}),
        ("length", {"value": 1e308, "unit": "m"}),
        ("pressure", {"value": 1e308, "unit": "GPa"}),
        ("allowable", {"value": 100, "unit": "MPa"}),
        ("allowable", {"value": 100, "unit": "MPa", "provenance": "  "}),
        ("allowable", {"value": 100, "unit": "MPa", "provenance": "not established"}),
        ("basis", {"standard_number": "synthetic", "clause_title": "Example"}),
        ("classification", {"category": "Pb"}),
        ("schema_version", "unknown"),
        ("code_status", "PASS"),
    ],
)
def test_invalid_input_names_field(plate, field, invalid):
    plate[field] = invalid
    with pytest.raises(ValidationError, match=field):
        PlateCase.model_validate(plate)


def test_missing_load_reports_location(plate):
    del plate["pressure"]
    with pytest.raises(ValidationError, match="pressure"):
        PlateCase.model_validate(plate)


def test_review_metadata_cannot_establish_code_acceptance(plate):
    # Synthetic records exercise provenance only. No design limit is inferred.
    plate["basis"] = {
        "standard_number": "synthetic",
        "edition": "pilot",
        "clause_title": "Example",
    }
    plate["allowable"] = {
        "value": 100,
        "unit": "MPa",
        "provenance": "Synthetic limit in mesh machine plan, step 10",
    }
    unclassified = PlateCase.model_validate(plate)
    assert unclassified.basis.verification == "to verify"
    assert (
        unclassified.classification_status
        == EvidenceStatus.CLASSIFICATION_REVIEW_REQUIRED
    )
    plate["classification"] = {
        "category": "Pb",
        "load_origin": "uniform pressure",
        "rationale": "Section moment balances the applied load in this example.",
        "review_reference": "Synthetic plate review",
    }
    reviewed = PlateCase.model_validate(plate)
    assert reviewed.classification_status == EvidenceStatus.CLASSIFICATION_REVIEWED
    assert reviewed.code_status == EvidenceStatus.NOT_ESTABLISHED
    assert reviewed.fingerprint() != unclassified.fingerprint()


def test_case_is_immutable_and_fingerprint_tracks_inputs(plate):
    case = PlateCase.model_validate(plate)
    with pytest.raises(ValidationError, match="frozen"):
        case.pressure.value = 2
    reordered = dict(reversed(list(plate.items())))
    assert PlateCase.model_validate(reordered).fingerprint() == case.fingerprint()
    assert PlateCase.model_validate_json(case.model_dump_json()) == case
    plate["pressure"]["value"] = 2
    assert PlateCase.model_validate(plate).fingerprint() != case.fingerprint()
