# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Qualify circular normal stress against EN400 and explicit input boundaries."""

import math
from fractions import Fraction
from pathlib import Path

import pytest
import yaml

from digitalmodel.naval_architecture import fundamentals


@pytest.fixture(scope="module")
def stress_case():
    """Read the unchanged, source-pinned chapter-5 worked answer."""
    path = (
        Path(__file__).resolve().parents[1]
        / "fixtures/test_vectors/naval_architecture/en400_materials.yaml"
    )
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    cases = [
        row for row in data["worked_examples"]
        if row["id"] == "en400_2020_ch5_ex5_1"
    ]
    assert len(cases) == 1
    case = cases[0]
    for record in (data, case):
        assert record["source_version"] == "Summer 2020"
        assert record["source_sha256"] == (
            "f8f4807492bffcc61cfe1b03bc7a0f457d7ab5209bb0404bba44a4e363be7cec"
        )
        assert record["source_url"] == (
            "https://www.usna.edu/NAOE/_files/documents/Courses/EN400/"
            "EN400_Course_Notes,_Summer_2020.pdf"
        )
    assert (case["printed_page"], case["pdf_page"]) == ("5-3", 194)
    assert (case["source_section"], case["source_example"]) == ("5.2.1", "5.1")
    assert case["input_units"] == {"diameter_in": "in", "axial_force_lb": "lb"}
    assert case["output_units"] == {"normal_stress_psi": "psi"}
    assert case["inputs"] == {"diameter_in": 1.0, "axial_force_lb": 25000.0}
    assert case["outputs"] == {"normal_stress_psi": 31800.0}
    assert case["absolute_tolerance"] == {"normal_stress_psi": 50.0}
    assert case["use_as_test"] is True
    return case


def test_en400_example_5_1(stress_case):
    """The printed answer and tolerance come from the fixture, not the formula."""
    inputs = stress_case["inputs"]
    stress = fundamentals.circular_normal_stress(
        inputs["axial_force_lb"], inputs["diameter_in"]
    )
    tolerance = stress_case["absolute_tolerance"]["normal_stress_psi"]
    assert stress == pytest.approx(
        stress_case["outputs"]["normal_stress_psi"], rel=0.0, abs=tolerance
    )


def test_zero_force_returns_zero():
    assert fundamentals.circular_normal_stress(0.0, 2.0) == 0.0


def test_sign_follows_force():
    tension = fundamentals.circular_normal_stress(1000.0, 1.5)
    compression = fundamentals.circular_normal_stress(-1000.0, 1.5)
    assert tension > 0.0
    assert compression == -tension


def test_stress_is_linear_in_force():
    one = fundamentals.circular_normal_stress(1000.0, 1.5)
    three = fundamentals.circular_normal_stress(3000.0, 1.5)
    assert three == pytest.approx(3.0 * one, rel=1e-15)


def test_doubling_diameter_quarters_stress():
    small = fundamentals.circular_normal_stress(1000.0, 1.0)
    large = fundamentals.circular_normal_stress(1000.0, 2.0)
    assert large == pytest.approx(small / 4.0, rel=1e-15)


def test_rational_inputs_return_float():
    stress = fundamentals.circular_normal_stress(Fraction(25000), Fraction(1))
    assert type(stress) is float


def test_small_diameter_does_not_underflow():
    # Squaring 1e-200 first would underflow to zero and divide by zero.
    expected = (1e-300 / 1e-200 / 1e-200) / (math.pi / 4)
    assert fundamentals.circular_normal_stress(1e-300, 1e-200) == expected


def test_overflowing_quotient_is_refused():
    with pytest.raises(ValueError, match="finite"):
        fundamentals.circular_normal_stress(1e300, 1e-200)


@pytest.mark.parametrize("diameter", [0.0, -1.0])
def test_nonpositive_diameter_is_refused(diameter):
    with pytest.raises(ValueError, match="diameter_in"):
        fundamentals.circular_normal_stress(1000.0, diameter)


@pytest.mark.parametrize("value", [math.nan, math.inf, -math.inf])
@pytest.mark.parametrize("position", ["force", "diameter"])
def test_nonfinite_inputs_are_refused(position, value):
    name = "axial_force_lb" if position == "force" else "diameter_in"
    args = (value, 1.0) if position == "force" else (1000.0, value)
    with pytest.raises(ValueError, match=name):
        fundamentals.circular_normal_stress(*args)


@pytest.mark.parametrize("value", [True, False, None, "1.0", [1.0], {"d": 1.0}, 1 + 0j])
@pytest.mark.parametrize("position", ["force", "diameter"])
def test_nonreal_inputs_are_refused(position, value):
    name = "axial_force_lb" if position == "force" else "diameter_in"
    args = (value, 1.0) if position == "force" else (1000.0, value)
    with pytest.raises(TypeError, match=name):
        fundamentals.circular_normal_stress(*args)
