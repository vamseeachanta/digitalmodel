"""Normal stress in a solid round bar, checked against EN400 Example 5.1."""
import math
from fractions import Fraction
from pathlib import Path

import pytest
import yaml

from digitalmodel.naval_architecture.fundamentals import circular_normal_stress

FIXTURE = (Path(__file__).resolve().parents[1]
           / "fixtures/test_vectors/naval_architecture/en400_materials.yaml")


@pytest.fixture(scope="module")
def example():
    records = yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))["worked_examples"]
    record, = [item for item in records if item["id"] == "en400_2020_ch5_ex5_1"]
    assert record["source_version"] == "Summer 2020"
    assert record["source_sha256"] == (
        "f8f4807492bffcc61cfe1b03bc7a0f457d7ab5209bb0404bba44a4e363be7cec")
    assert (record["printed_page"], record["pdf_page"]) == ("5-3", 194)
    assert (record["source_section"], record["source_example"]) == ("5.2.1", "5.1")
    assert record["input_units"] == {"diameter_in": "in", "axial_force_lb": "lb"}
    assert record["output_units"] == {"normal_stress_psi": "psi"}
    assert record["use_as_test"] is True
    return record


def test_published_example_within_printed_precision(example):
    expected = example["outputs"]["normal_stress_psi"]
    tolerance = example["absolute_tolerance"]["normal_stress_psi"]
    assert (expected, tolerance) == (31800.0, 50.0)
    assert circular_normal_stress(**example["inputs"]) == pytest.approx(
        expected, rel=0.0, abs=tolerance)


def test_sign_zero_and_scaling():
    base = circular_normal_stress(1000.0, 2.0)
    assert base == pytest.approx(1000.0 / math.pi, rel=1e-15)
    assert circular_normal_stress(0.0, 2.0) == 0.0
    assert circular_normal_stress(-1000.0, 2.0) == -base
    assert circular_normal_stress(3000.0, 2.0) == pytest.approx(3.0 * base, rel=1e-15)
    assert circular_normal_stress(1000.0, 4.0) == pytest.approx(base / 4.0, rel=1e-15)


def test_rational_inputs_return_a_float():
    result = circular_normal_stress(Fraction(1000), Fraction(2))
    assert type(result) is float
    assert result == pytest.approx(1000.0 / math.pi, rel=1e-15)


def test_small_diameter_does_not_underflow():
    # The square of 1e-200 is zero in floating point; the stress itself is finite.
    assert circular_normal_stress(1e-300, 1e-200) == pytest.approx(
        1e100 / (math.pi / 4), rel=1e-12)


@pytest.mark.parametrize("force,diameter", [(1e300, 1e-10), (Fraction(10**300), Fraction(1, 10**10))])
def test_overflow_is_rejected(force, diameter):
    with pytest.raises(ValueError, match="floating-point range"):
        circular_normal_stress(force, diameter)


@pytest.mark.parametrize("diameter", [0.0, -1.0])
def test_nonpositive_diameter_is_rejected(diameter):
    with pytest.raises(ValueError, match="diameter_in must be strictly positive"):
        circular_normal_stress(1000.0, diameter)


@pytest.mark.parametrize("name", ["axial_force_lb", "diameter_in"])
@pytest.mark.parametrize("value,error", [
    (math.nan, ValueError), (math.inf, ValueError), (-math.inf, ValueError),
    (True, TypeError), (False, TypeError), (None, TypeError), ("1", TypeError),
    ([1.0], TypeError), ({}, TypeError), (1 + 2j, TypeError),
])
def test_invalid_inputs_name_the_argument(name, value, error):
    inputs = {"axial_force_lb": 1000.0, "diameter_in": 2.0, name: value}
    with pytest.raises(error, match=name):
        circular_normal_stress(**inputs)
