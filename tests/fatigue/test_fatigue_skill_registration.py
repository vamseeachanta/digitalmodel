# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Registered fatigue skill: discovery metadata and an end-to-end run (#391).

The end-to-end expectations are computed here from the published curve
constants, not from the library under test. Comparator class: closed-form,
DNV-RP-C203 (2011) Table 2-1, curve D in air: m1 = 3.0, log a1 = 12.164 for
N <= 1e7; m2 = 5.0, log a2 = 15.606 for N > 1e7. The input is synthetic.
"""

import json
import math
import re
from pathlib import Path

import pytest
import yaml
from jsonschema import Draft202012Validator
from openpyxl import load_workbook

from digitalmodel.fatigue.assessment import AssessmentInput, assess_fatigue
from digitalmodel.fatigue.assessment_export import export_assessment
from digitalmodel.reporting import DocumentMeta, RevisionRow

ROOT = Path(__file__).resolve().parents[2]
REGISTERED = ROOT / ".claude/skills/fatigue-assessment/SKILL.md"
CANONICAL = ROOT / "docs/skills/fatigue-assessment"
EXAMPLE = CANONICAL / "example.input.json"


def frontmatter(path):
    return yaml.safe_load(path.read_text().split("---", 2)[1])


def endurance_d_air(stress_range_mpa):
    """DNV-RP-C203 Table 2-1, curve D in air, two-slope form."""
    knee = 10 ** ((12.164 - 7.0) / 3.0)  # 52.63 MPa at N = 1e7
    if stress_range_mpa >= knee:
        return 10 ** (12.164 - 3.0 * math.log10(stress_range_mpa))
    return 10 ** (15.606 - 5.0 * math.log10(stress_range_mpa))


def test_registered_skill_matches_canonical_contract():
    assert frontmatter(REGISTERED) == frontmatter(CANONICAL / "SKILL.md")
    text = REGISTERED.read_text()
    paths = set(re.findall(r"`((?:docs|src|tests)/[^`\s]+)`", text))
    assert {"docs/skills/fatigue-assessment/SKILL.md",
            "docs/skills/fatigue-assessment/example.input.json"} <= paths
    missing = [p for p in paths if not (ROOT / p).exists()]
    assert not missing


def expected_damage():
    """Hand calculation; m2 branch uses the rounded log a2 of the table."""
    operational = 1.0e6 / endurance_d_air(60.0) + 2.0e7 / endurance_d_air(30.0)
    storm = 2.0e5 / endurance_d_air(100.0)
    transient = 1.0 / endurance_d_air(150.0)  # two half cycles of 150 MPa
    return {"operational": operational, "storm": storm, "transient": transient}


def test_example_input_end_to_end(tmp_path):
    data = json.loads(EXAMPLE.read_text())
    Draft202012Validator(json.loads((CANONICAL / "input.schema.json").read_text())).validate(data)
    inp = AssessmentInput.model_validate(data)
    result = assess_fatigue(inp)

    expected = expected_damage()
    # The library runs the m = 5 branch from the knee at 1e7 cycles; the table's
    # log a2 = 15.606 is rounded, a 0.15 % difference in endurance at 30 MPa.
    tolerance = 2e-3
    by_name = {case.name: case.block_damage for case in result.cases}
    for name, damage in expected.items():
        assert by_name[name] == pytest.approx(damage, rel=tolerance)
    total = sum(expected.values())
    assert result.block_damage == pytest.approx(total, rel=tolerance)
    assert result.life_years == pytest.approx(10.0 / total, rel=tolerance)
    assert result.utilisation == pytest.approx(20.0 * 1.0 * total / 10.0, rel=tolerance)
    assert result.passed  # utilisation about 0.81 against the limit 1.0
    assert result.governing_load_case == "operational"

    document = DocumentMeta(number="B0000-RPT-391-00", revision="00",
                            title="Fatigue skill example", project="Synthetic analysis",
                            client="Synthetic input", date="2026-12-20",
                            revision_history=[RevisionRow(rev="00", date="2026-12-20",
                                                          description="Issued")])
    artifacts = export_assessment(inp, tmp_path, document=document, pdf="auto")
    native = json.loads(artifacts.native_path.read_text())
    assert native["result"]["block_damage"] == pytest.approx(result.block_damage)
    assert native["result"]["governing_load_case"] == "operational"
    book = load_workbook(artifacts.excel_path, data_only=True)
    assert book["Summary"]["B2"].value == pytest.approx(result.block_damage)
    book.close()
    assert "Governing load case" in artifacts.report.html_path.read_text()
