from dataclasses import replace
from pathlib import Path

import pytest

from digitalmodel.citations.schema import CitationResolutionError, validate_citation
from digitalmodel.structural.fatigue_apps import fatigue_damage_calculator as fatigue


@pytest.mark.parametrize(("key", "section"), [
    ("ABS_E_AIR", "Table 1, p. 25, class E"),
    ("ABS_F_AIR", "Table 1, p. 25, class F"),
    ("ABS_E_CP", "Table 2, p. 26, class E"),
    ("ABS_F_CP", "Table 2, p. 26, class F"),
])
def test_abs_preset_cites_published_edition(key, section):
    citation = fatigue.FatigueDamageCalculator.CURVE_CITATIONS[key]
    assert citation.revision == "June 2020"
    assert citation.section == section
    validate_citation(citation, repo_root=Path(fatigue.__file__).parent)


def test_abs_calculation_rejects_wrong_edition(monkeypatch):
    calculator = fatigue.FatigueDamageCalculator
    citation = calculator.CURVE_CITATIONS["ABS_E_AIR"]
    monkeypatch.setitem(calculator.CURVE_CITATIONS, "ABS_E_AIR",
                        replace(citation, revision="February 2014"))
    with pytest.raises(CitationResolutionError, match="frontmatter_mismatch:revision"):
        calculator().cycles_to_failure(100)
