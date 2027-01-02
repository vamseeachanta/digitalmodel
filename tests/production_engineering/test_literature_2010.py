"""Keep the survey's development data distinct from selector limits."""

import json
import re
from pathlib import Path

HERE = Path(__file__).resolve().parent
EXTERNAL_URL = re.compile(r"https?://[^\s)]+")
SURVEY = (
    HERE.parents[1] / "docs/domains/production/production-engineering-literature.md"
).read_text(encoding="utf-8")


def test_vogel_survey_matches_calibration_evidence():
    fixture = json.loads(
        (HERE / "fixtures/vogel_1968.json").read_text(encoding="utf-8")
    )
    section = " ".join(SURVEY.partition("### 1. Vogel")[2].partition("### ")[0].split())
    source = fixture["source"]
    assert set(EXTERNAL_URL.findall(section)) == {
        source["url"],
        "https://api.crossref.org/works/10.2118/1476-PA",
    }
    assert re.search(rf"{re.escape(source['equation_locator'])}\b", section)
    assert source["example_locator"] in section
    inputs = fixture["published_inputs"]
    outputs = fixture["published_outputs"]
    assert re.findall(r"(\S+) at (\S+) psi\b", section) == [
        (f"{outputs['test_rate_fraction']:.2f}", f"{inputs['test_pressure_psi']:g}"),
        (
            f"{outputs['prediction_rate_fraction']:.2f}",
            f"{outputs['prediction_pressure_psi']:g}",
        ),
    ]
    assert "VogelIpr.from_test_point" in section
    assert "`0 <= Pwf < Pr`" in section


def test_hagedorn_brown_survey_identifies_experimental_conditions():
    section = " ".join(
        SURVEY.partition("### 3. Hagedorn and Brown")[2].partition("### ")[0].split()
    )
    assert set(EXTERNAL_URL.findall(section)) == {
        "https://doi.org/10.2118/940-PA",
        "https://api.crossref.org/works/10.2118/940-PA",
    }
    # SPE 940, p. 476, Table 1. These are discrete fluid properties.
    assert re.search(r"\bTable 1\b", section)
    assert re.findall(r"(\S+) °F\b", section) == ["80"]
    viscosities = re.findall(r"(\S+) cP\b", section)
    assert viscosities == ["0.86", "10.00", "35.00", "110.00", "30.30"]
    assert "hagedorn_brown_pwf" in section
    assert "alias" in section
