# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Environmental load-case rules and matrix generator (#7288).

Cited values are checked against ISO/DIS 19901-7 (ISO TC 67/SC 7, draft dated
2004-02-13): clauses 6.4.2.2.1, 6.4.2.3.1, 6.4.2.3.2, 6.4.5, 9.3.3.1 and
A.6.4.2.2. Metocean magnitudes and direction offsets below are synthetic,
chosen for hand checking only, with no site or standards basis.
"""

import copy
import json
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems import environmental_load_cases as elc

ROOT = Path(__file__).resolve().parents[2]
DIRECTORY = ROOT / "data/environmental_load_cases"

# Synthetic 100-year extremes and associated values, labelled as such.
EVENTS = {
    "wave": {"extreme": {"hs_m": 10.0, "tp_s": 14.0},
             "associated": {"hs_m": 8.0, "tp_s": 13.0}},
    "wind": {"extreme": {"speed_m_s": 40.0},
             "associated": {"speed_m_s": 32.0}},
    "current": {"extreme": {"speed_m_s": 1.5},
                "associated": {"speed_m_s": 1.0}},
}
HEADINGS = [0, 45, 90, 135, 180, 225, 270, 315]
ALIGNMENTS = {
    "collinear": {"wind_deg": 0.0, "current_deg": 0.0},
    "spread": {"wind_deg": 30.0, "current_deg": -45.0},
}


def _rules():
    return elc.load_rules(DIRECTORY)


def test_cited_return_periods_match_source_clauses():
    rules = _rules()
    by_id = {row["id"]: row for row in rules["return_period_rules"]}
    assert by_id["permanent-mooring-uls"]["return_period_years"] == 100
    assert by_id["permanent-mooring-uls"]["comparator"] == "equal"
    assert by_id["mobile-mooring-away"]["return_period_years"] == 5
    assert by_id["mobile-mooring-away"]["comparator"] == "at_least"
    assert by_id["mobile-mooring-near-installations"]["return_period_years"] == 10
    assert by_id["mobile-mooring-cyclone-floor"]["return_period_years"] == 1
    assert by_id["als-neglect-above"]["return_period_years"] == 10000
    clauses = {row["id"]: rules["citations"][row["citation_id"]]["clause"]
               for row in rules["return_period_rules"]}
    assert clauses["permanent-mooring-uls"] == "6.4.2.2.1"
    assert clauses["mobile-mooring-away"] == "6.4.2.3.1"
    assert clauses["mobile-mooring-near-installations"] == "6.4.2.3.2"
    assert clauses["als-neglect-above"] == "6.4.5"


def test_cited_combination_types_and_direction_count():
    rules = _rules()
    combos = {row["governing"]: row["associated"]
              for row in rules["combination_rules"]}
    assert combos == {"wave": ["wind", "current"], "wind": ["wave", "current"],
                      "current": ["wave", "wind"]}
    for row in rules["combination_rules"]:
        assert rules["citations"][row["citation_id"]]["clause"] == "A.6.4.2.2"
    (count,) = rules["direction_count_rules"]
    assert (count["minimum"], count["maximum"]) == (8, 12)
    assert rules["citations"][count["citation_id"]]["clause"] == "9.3.3.1"


def test_return_period_check_binds_limit_and_clause():
    rules = _rules()
    result = elc.check_return_period("mobile-mooring-away", 3, rules)
    assert result == {"rule": "mobile-mooring-away", "status": "below_limit",
                      "return_period_years": 3, "limit_years": 5,
                      "comparator": "at_least", "clause": "6.4.2.3.1"}
    assert elc.check_return_period("mobile-mooring-away", 5, rules)["status"] == "meets"
    assert elc.check_return_period("permanent-mooring-uls", 50, rules)["status"] == "differs"
    assert elc.check_return_period("permanent-mooring-uls", 100, rules)["status"] == "meets"


def test_worked_matrix_case_count_and_directions():
    cases = elc.generate_cases(
        rules=_rules(), rule_id="permanent-mooring-uls", return_period_years=100,
        events=EVENTS, headings=HEADINGS, alignments=ALIGNMENTS,
        basis_id="synthetic-example")
    # 3 governing types x 8 headings x 2 alignments, counted by hand.
    assert len(cases) == 48
    assert len({case["case_id"] for case in cases}) == 48
    first = cases[0]
    assert first["load_case"] == {
        "return_period_years": 100, "governing": "wave", "heading_deg": 0.0,
        "alignment": "collinear", "combination_rule": "iso19901-7-a6422-wave"}
    assert first["environment"]["wave"] == {"hs_m": 10.0, "tp_s": 14.0,
                                            "direction_deg": 0.0}
    assert first["environment"]["wind"] == {"speed_m_s": 32.0, "direction_deg": 0.0}
    spread = next(c for c in cases if c["load_case"]["governing"] == "current"
                  and c["load_case"]["heading_deg"] == 0.0
                  and c["load_case"]["alignment"] == "spread")
    assert spread["environment"]["current"] == {"speed_m_s": 1.5,
                                                "direction_deg": 315.0}
    assert spread["environment"]["wind"] == {"speed_m_s": 32.0, "direction_deg": 30.0}
    assert spread["environment"]["wave"]["hs_m"] == 8.0
    assert spread["provenance"]["return_period_check"]["status"] == "meets"
    assert spread["provenance"]["metocean_status"] == "caller-supplied"


def test_generator_refuses_return_period_below_cited_minimum():
    with pytest.raises(ValueError, match="6.4.2.3.1"):
        elc.generate_cases(
            rules=_rules(), rule_id="mobile-mooring-away", return_period_years=2,
            events=EVENTS, headings=[0], alignments=ALIGNMENTS,
            basis_id="synthetic-example")


@pytest.mark.parametrize("bad", [float("nan"), -1.0, True, "10"])
def test_generator_refuses_bad_magnitudes(bad):
    events = copy.deepcopy(EVENTS)
    events["wind"]["extreme"]["speed_m_s"] = bad
    with pytest.raises(ValueError):
        elc.generate_cases(
            rules=_rules(), rule_id="permanent-mooring-uls", return_period_years=100,
            events=events, headings=[0], alignments=ALIGNMENTS,
            basis_id="synthetic-example")


def test_generator_refuses_missing_component():
    events = copy.deepcopy(EVENTS)
    del events["current"]
    with pytest.raises(ValueError, match="current"):
        elc.generate_cases(
            rules=_rules(), rule_id="permanent-mooring-uls", return_period_years=100,
            events=events, headings=[0], alignments=ALIGNMENTS,
            basis_id="synthetic-example")


def test_loader_refuses_row_without_citation(tmp_path):
    target = tmp_path / "rules"
    shutil.copytree(DIRECTORY, target)
    document = json.loads((target / "data.json").read_text())
    document["return_period_rules"][0]["citation_id"] = "missing-source"
    (target / "data.json").write_text(json.dumps(document))
    with pytest.raises(elc.RuleValidationError, match="missing-source"):
        elc.load_rules(target)


def test_loader_refuses_schema_violation(tmp_path):
    target = tmp_path / "rules"
    shutil.copytree(DIRECTORY, target)
    document = json.loads((target / "data.json").read_text())
    document["return_period_rules"][0]["return_period_years"] = -5
    (target / "data.json").write_text(json.dumps(document))
    with pytest.raises(elc.RuleValidationError):
        elc.load_rules(target)


def test_case_specs_write_as_yaml(tmp_path):
    cases = elc.generate_cases(
        rules=_rules(), rule_id="permanent-mooring-uls", return_period_years=100,
        events=EVENTS, headings=[0, 90], alignments={"collinear": ALIGNMENTS["collinear"]},
        basis_id="synthetic-example")
    paths = elc.write_case_specs(cases, tmp_path)
    assert len(paths) == 6
    loaded = yaml.safe_load(paths[0].read_text())
    assert loaded == json.loads(json.dumps(cases[0]))
