"""USNA EN400 (Summer 2020), Example 5.3, printed pages 5-7 through 5-10."""

from decimal import ROUND_HALF_UP, Decimal
from math import pi
from pathlib import Path

import pytest
import yaml

from digitalmodel.installation.pipelay.stress import axial_stress
from digitalmodel.naval_architecture.fundamentals import (
    circular_normal_stress,
    engineering_strain,
)

FIXTURE = (
    Path(__file__).resolve().parents[1]
    / "fixtures/test_vectors/naval_architecture/en400_tensile.yaml"
)
DATA = yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))
*TABLE, FRACTURE = DATA["worked_examples"]


def test_example_5_3_source_and_rows():
    assert DATA["source_type"] == "textbook"
    assert DATA["source_version"] == "Summer 2020"
    assert DATA["source_sha256"] == (
        "f8f4807492bffcc61cfe1b03bc7a0f457d7ab5209bb0404bba44a4e363be7cec"
    )
    assert DATA["original_diameter_in"] == 0.505
    assert [row["id"] for row in TABLE] == [
        f"en400_2020_ch5_ex5_3_{number:02d}" for number in range(1, 24)
    ]
    assert FRACTURE["id"] == "en400_2020_ch5_ex5_3_true_fracture"
    for case in DATA["worked_examples"]:
        assert case["use_as_test"] is True
        for field in ("source_version", "source_url", "source_sha256"):
            assert case[field] == DATA[field]
        assert case["source_example"] == "5.3"
        assert (case["input_page"], case["input_pdf_page"]) == ("5-7", 198)
        assert case["tolerance_basis"]
    elongations = [row["inputs"]["elongation_in"] for row in TABLE]
    assert elongations == sorted(set(elongations))


@pytest.mark.parametrize("row", TABLE, ids=lambda row: row["id"])
def test_example_5_3_stress_and_strain(row):
    assert (row["printed_page"], row["pdf_page"]) == ("5-8", 199)
    assert row["input_units"] == {
        "load_lb": "lb",
        "area_in2": "in^2",
        "elongation_in": "in",
        "gauge_in": "in",
    }
    assert row["output_units"] == {"stress_psi": "psi", "strain": "in/in"}
    tol = row["absolute_tolerance"]
    assert tol == {"stress_psi": 0.5, "strain": 0.00005}
    inputs, expected = row["inputs"], row["outputs"]

    # The table divides by the area rounded to four decimal places.
    assert inputs["gauge_in"] == 2.000
    assert inputs["area_in2"] == round(pi * DATA["original_diameter_in"] ** 2 / 4, 4)
    stress = axial_stress(inputs["load_lb"], inputs["area_in2"])
    assert stress == pytest.approx(expected["stress_psi"], rel=0, abs=tol["stress_psi"])

    strain = engineering_strain(inputs["gauge_in"] / 12, inputs["elongation_in"] / 12)
    # At fracture 0.20625 is exactly halfway between two printed values.
    printed = Decimal(str(strain)).quantize(Decimal("0.0001"), rounding=ROUND_HALF_UP)
    assert printed == Decimal(str(expected["strain"]))


def test_example_5_3_peak_discrepancy():
    peak = max(TABLE, key=lambda row: row["inputs"]["load_lb"])
    summary = DATA["peak_summary"]
    assert (summary["printed_page"], summary["pdf_page"]) == ("5-9", 200)
    # Keep the one-psi discrepancy visible without relaxing the table tolerance.
    assert peak["inputs"]["load_lb"] == 14600
    assert peak["outputs"]["stress_psi"] == 72891
    assert summary["ultimate_strength_psi"] == 72890


def test_example_5_3_fracture():
    assert (FRACTURE["printed_page"], FRACTURE["pdf_page"]) == ("5-10", 201)
    assert FRACTURE["input_units"] == {"axial_force_lb": "lb", "diameter_in": "in"}
    assert FRACTURE["output_units"] == {"true_fracture_stress_psi": "psi"}
    assert FRACTURE["inputs"] == {"axial_force_lb": 13000, "diameter_in": 0.425}
    assert FRACTURE["inputs"]["axial_force_lb"] == TABLE[-1]["inputs"]["load_lb"]
    assert TABLE[-1]["outputs"]["stress_psi"] == 64903
    expected = FRACTURE["outputs"]["true_fracture_stress_psi"]
    tolerance = FRACTURE["absolute_tolerance"]["true_fracture_stress_psi"]
    assert (expected, tolerance) == (91638, 0.5)
    assert circular_normal_stress(**FRACTURE["inputs"]) == pytest.approx(
        expected, rel=0, abs=tolerance
    )
