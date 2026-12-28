"""Hand checks from the mesh machine plan, PR #5585 section 3 step 10."""

import csv
import json
from xml.etree import ElementTree

import pytest
from pydantic import ValidationError

from digitalmodel.fea.mesh_machine.catalog import (
    COLLECTION_MANIFEST,
    CatalogEntry,
    DesignSection,
    NominalSection,
)
from digitalmodel.fea.mesh_machine.convergence import (
    MeshLevel,
    Tolerance,
    assess_convergence,
)
from digitalmodel.fea.mesh_machine.curves import (
    PILOT_SECTION,
    SyntheticCurve,
    TensorResponse,
    pilot_curve,
)
from examples.fea.nozzle_pilot import write_pilot


def test_collection_scope_and_unreviewed_rows():
    assert [(row.nps, row.schedule) for row in COLLECTION_MANIFEST] == [
        (2, 40),
        (2, 80),
        (4, 40),
        (4, 80),
        (6, 40),
        (6, 80),
    ]
    for row in COLLECTION_MANIFEST:
        assert row.material_family == "carbon steel"
        assert row.dimensions is None
        assert row.dimension_status == "not established"
    with pytest.raises(ValidationError, match="independent_review"):
        CatalogEntry(nps=2, schedule=40, dimensions=PILOT_SECTION.nominal.model_dump())
    with pytest.raises(ValidationError, match="nps"):
        CatalogEntry(nps=8, schedule=40)


def test_hand_geometry():
    # ID = 100 - 2 × 5.000. Remaining wall = 5.000 - 0.000 - 1.000.
    assert PILOT_SECTION.nominal.od_mm == 100
    assert PILOT_SECTION.nominal.nominal_wall_mm == 5
    assert PILOT_SECTION.nominal.nominal_id_mm == 90
    assert PILOT_SECTION.mill_deduction_mm == 0
    assert PILOT_SECTION.corrosion_allowance_mm == 1
    assert PILOT_SECTION.design_wall_mm == 4


def test_deductions_are_explicit_and_leave_a_wall():
    with pytest.raises(ValidationError, match="nominal bore"):
        NominalSection(od_mm=10, nominal_wall_mm=5)
    values = PILOT_SECTION.model_dump()
    del values["mill_deduction_mm"]
    with pytest.raises(ValidationError, match="mill_deduction_mm"):
        DesignSection(**values)
    with pytest.raises(ValidationError, match="design wall"):
        DesignSection(**values, mill_deduction_mm=4)
    with pytest.raises(ValidationError, match="mill_deduction_mm"):
        DesignSection(**values, mill_deduction_mm=-1)
    assert DesignSection(**values, mill_deduction_mm=0.5).design_wall_mm == 3.5


@pytest.mark.parametrize(
    ("factor", "stress", "utilization", "margin"),
    [(0, 20, 0.2, 80), (1, 60, 0.6, 40), (2, 100, 1.0, 0)],
)
def test_hand_uniaxial_curve(factor, stress, utilization, margin):
    # Uniaxial von Mises = |20 + 40λ|. Divide by 100 MPa.
    curve = pilot_curve()
    assert curve.kind == "synthetic"
    assert curve.design_status == curve.classification == "not established"
    point = curve.at(factor)
    assert point.stress_mpa == (stress, 0, 0, 0, 0, 0)
    assert point.mises_mpa == stress
    assert point.utilization == utilization
    assert point.margin_mpa == margin


def test_opposing_signed_responses_cancel_before_invariant():
    positive = pilot_curve().per_lambda
    negative = TensorResponse(
        stress_mpa=(-40, 0, 0, 0, 0, 0),
        source=positive.source,
        evidence="synthetic formula",
    )
    curve = SyntheticCurve(
        pressure=positive, per_lambda=negative, limit=pilot_curve().limit
    )
    # +40 - 40 = 0. Adding scalar magnitudes would give 80 MPa.
    point = curve.at(1)
    assert point.stress_mpa == (0,) * 6
    assert point.utilization == point.mises_mpa == 0
    assert curve.at(2).mises_mpa == 40


@pytest.mark.parametrize("factor", [-0.001, 2.001, float("nan"), float("inf")])
def test_forbidden_extrapolation(factor):
    with pytest.raises(ValueError, match="extrapolation"):
        pilot_curve().at(factor)


@pytest.mark.parametrize("field", ["nps", "material_family", "reinforcement", "code"])
def test_cannot_retarget_curve(field):
    with pytest.raises(ValidationError, match=field):
        SyntheticCurve(**pilot_curve().model_dump(), **{field: "other"})


@pytest.mark.parametrize("field", ["limit", "provenance", "source", "evidence"])
def test_missing_basis(field):
    inputs = pilot_curve().model_dump()
    if field == "limit":
        del inputs[field]
    elif field == "provenance":
        inputs["limit"][field] = "not established"
    else:
        del inputs["per_lambda"][field]
    with pytest.raises(ValidationError, match=field):
        SyntheticCurve(**inputs)


def test_nonconverged_response_cannot_generate_curve():
    # Step 2's 116 -> 104 -> 101 fails the first 5% change.
    result = assess_convergence(
        [MeshLevel(4, {"s": 116}), MeshLevel(2, {"s": 104}), MeshLevel(1, {"s": 101})],
        {"s": Tolerance(unit="MPa", scale=1, relative_pct=5, absolute=0.05)},
    )
    with pytest.raises(ValidationError, match="not converged: tolerance_exceeded"):
        TensorResponse(
            stress_mpa=(101, 0, 0, 0, 0, 0), source="step 2", evidence=result
        )


def test_table_and_plot_retain_synthetic_scope(tmp_path):
    write_pilot(tmp_path)
    data = json.loads((tmp_path / "pilot.json").read_text())
    assert data["curve"]["kind"] == "synthetic"
    assert "native multi-load responses" in data["qualification_gaps"]
    assert "classification review" in data["qualification_gaps"]
    assert data["section"]["design_id_mm"] == "not established"
    assert len(data["collection_manifest"]) == 6
    assert [p["utilization"] for p in data["points"]] == [0.2, 0.6, 1.0]
    with (tmp_path / "pilot.csv").open(newline="") as stream:
        rows = list(csv.DictReader(stream))
    assert [float(row["utilization"]) for row in rows] == [0.2, 0.6, 1.0]
    assert all(
        row["kind"] == "synthetic" and row["design_status"] == "not established"
        for row in rows
    )
    assert ElementTree.parse(tmp_path / "pilot.svg").getroot().tag.endswith("}svg")


def test_wall_consumed_by_decimal_deductions():
    with pytest.raises(ValueError, match="design wall"):
        DesignSection(nominal=NominalSection(od_mm=60, nominal_wall_mm=3.2),
                      mill_deduction_mm=0.4, corrosion_allowance_mm=2.8)


def test_boolean_is_missing_solver_evidence():
    levels = [MeshLevel(h, {"w": w}) for h, w in ((4, 0.97), (2, 0.99), (1, True))]
    result = assess_convergence(levels, {"w": Tolerance("mm", 1, 5, 0.05)})
    assert result.status == "NOT_ESTABLISHED"
