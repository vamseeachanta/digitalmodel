"""Keep the survey's development data distinct from selector limits."""

import json
from pathlib import Path

HERE = Path(__file__).resolve().parent
SURVEY = (
    HERE.parents[1] / "docs/domains/production/production-engineering-literature.md"
).read_text(encoding="utf-8")


def test_vogel_survey_matches_calibration_evidence():
    fixture = json.loads(
        (HERE / "fixtures/vogel_1968.json").read_text(encoding="utf-8")
    )
    section = " ".join(SURVEY.split("### 1. Vogel")[1].split("### ")[0].split())
    source = fixture["source"]
    assert source["equation_locator"] in section
    assert source["example_locator"] in section
    inputs = fixture["published_inputs"]
    outputs = fixture["published_outputs"]
    for pressure, fraction in (
        (inputs["test_pressure_psi"], outputs["test_rate_fraction"]),
        (outputs["prediction_pressure_psi"], outputs["prediction_rate_fraction"]),
    ):
        assert f"{fraction:.2f} at {pressure:g} psi" in section
    assert "VogelIpr.from_test_point" in section
    assert "0 <= Pwf < Pr" in section


def test_hagedorn_brown_survey_identifies_experimental_conditions():
    section = " ".join(
        SURVEY.split("### 3. Hagedorn and Brown")[1].split("### ")[0].split()
    )
    # SPE 940, p. 476, Table 1. These are discrete fluid properties.
    assert "Table 1" in section
    assert "80 °F" in section
    assert "0.86 cP" in section
    for viscosity in ("10.00", "35.00", "110.00", "30.30"):
        assert f"{viscosity} cP" in section
    assert "hagedorn_brown_pwf" in section
    assert "alias" in section
