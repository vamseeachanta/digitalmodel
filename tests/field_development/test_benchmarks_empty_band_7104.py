# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""``benchmarks.py`` review (#7104): predictions and accuracy with no data.

F-a. A depth band with no benchmark project fell back to a uniform prior of
0.2 over TLP, Spar, Semi, FPSO and Subsea Tieback, and the rationale still
called the result an "empirical prediction". The prediction now carries the
number of benchmark projects in its band, and a band with none says that its
base probabilities are a uniform prior, not benchmark data.

F-b. ``validate_against_cases`` with no case studies reported accuracy 0.0,
which reads as "every prediction wrong". With no cases the accuracy is not
established (None), as ``_describe`` gives for a metric with no data (F2).

Hand values: the two projects sit in the 800-1500m band (TLP, Semi). At
2000 m (band 1500m+, no project), 100 MMbbl (between 50 and 200, no
reservoir adjustment) and 30 km (between 15 and 60, no distance adjustment)
every one of the five concepts keeps 1/5 = 0.2. At 1000 m the band holds
2 projects, TLP 0.5 and Semi 0.5.
"""
import pytest

from digitalmodel.field_development.benchmarks import (
    load_projects,
    predict_concept_type,
    validate_against_cases,
)

PROJECTS = load_projects([
    {"name": "a", "concept_type": "TLP", "water_depth_m": 1000.0},
    {"name": "b", "concept_type": "Semi", "water_depth_m": 1200.0},
])


def test_empty_band_is_reported_as_a_uniform_prior():
    result = predict_concept_type(PROJECTS, 2000.0, 100.0, 30.0)
    assert result.depth_band == "1500m+"
    assert result.band_project_count == 0
    assert result.probabilities == pytest.approx(
        {"TLP": 0.2, "Spar": 0.2, "Semi": 0.2, "FPSO": 0.2, "Subsea Tieback": 0.2}
    )
    assert "empirical" not in result.rationale
    assert "no benchmark project" in result.rationale
    assert "uniform prior" in result.rationale


def test_band_with_data_keeps_the_empirical_wording():
    result = predict_concept_type(PROJECTS, 1000.0, 100.0, 30.0)
    assert result.band_project_count == 2
    assert result.probabilities == pytest.approx({"TLP": 0.5, "Semi": 0.5})
    assert "empirical prediction" in result.rationale
    assert "2 benchmark projects" in result.rationale


def test_no_case_studies_gives_no_accuracy():
    result = validate_against_cases(PROJECTS, [])
    assert result["accuracy"] is None
    assert (result["total"], result["correct"], result["incorrect"]) == (0, 0, 0)
    assert result["details"] == []
