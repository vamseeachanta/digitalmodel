# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""DNV-OS-E301 (October 2010) Ch.2 Sec.1 A206 dominant-effect candidates (#7288).

Checked against the free DNV edition
(https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2010-10/OS-E301.pdf, page 18):
in locations with more complex combinations of environmental effects, each
likely dominant effect takes a 100-year return period in turn, e.g.

a) dominant squall winds (100-year), with wind seas arising from the squall,
   with (i) other effects at 1-year return periods, or (ii) some or all other
   effects absent;
b) dominant current (100-year), with (i) other effects at a 5 % probability
   of exceedance, or (ii) other effects at a 95 % probability of exceedance.

Values and clause locators only.
"""

import json
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems import environmental_load_cases as elc

ROOT = Path(__file__).resolve().parents[2]
DIRECTORY = ROOT / "data/environmental_load_cases"


def test_a206_candidates_match_the_clause():
    out = elc.dominant_effect_candidates(elc.load_rules(DIRECTORY))
    assert out["clause"] == "Ch.2 Sec.1 A206"
    assert out["designation"] == "DNV-OS-E301"
    assert out["date"] == "2010-10-01"
    c = out["candidates"]
    assert set(c) == {"dnv-os-e301-a206-squall-other-1yr", "dnv-os-e301-a206-squall-other-absent",
                      "dnv-os-e301-a206-current-other-5pct", "dnv-os-e301-a206-current-other-95pct"}
    for rule_id in c:
        assert c[rule_id]["dominant_return_period_years"] == 100
    assert c["dnv-os-e301-a206-squall-other-1yr"]["dominant"] == "squall_wind"
    assert c["dnv-os-e301-a206-squall-other-1yr"]["wave_basis"] == "wind seas arising from the squall"
    assert c["dnv-os-e301-a206-squall-other-1yr"]["other_effects"] == {
        "basis": "return_period", "return_period_years": 1}
    assert c["dnv-os-e301-a206-squall-other-absent"]["other_effects"] == {
        "basis": "absent", "extent": "some or all other effects"}
    assert c["dnv-os-e301-a206-current-other-5pct"]["dominant"] == "current"
    assert c["dnv-os-e301-a206-current-other-5pct"]["other_effects"] == {
        "basis": "exceedance_probability", "probability": 0.05}
    assert c["dnv-os-e301-a206-current-other-95pct"]["other_effects"] == {
        "basis": "exceedance_probability", "probability": 0.95}


def test_a206_citation_carries_edition_and_page():
    citation = elc.load_rules(DIRECTORY)["citations"]["dnv-os-e301-2010-ch2-sec1-a206"]
    assert citation["clause"] == "Ch.2 Sec.1 A206"
    assert citation["page"] == "18"
    assert citation["revision"] == "October 2010"


def test_a206_is_no_longer_listed_as_not_encoded():
    gaps = elc.load_rules(DIRECTORY)["not_established"]
    assert not any("A206 candidates" in line and "not encoded" in line for line in gaps)


def test_candidate_with_an_unknown_citation_is_refused(tmp_path):
    shutil.copytree(DIRECTORY, tmp_path / "rules")
    path = tmp_path / "rules/data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    data["dominant_effect_candidate_rules"][0]["citation_id"] = "missing-citation"
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(elc.RuleValidationError, match="missing-citation"):
        elc.load_rules(tmp_path / "rules")


def test_synthetic_candidate_cannot_inherit_the_clause(tmp_path):
    shutil.copytree(DIRECTORY, tmp_path / "rules")
    path = tmp_path / "rules/data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    rows = data["dominant_effect_candidate_rules"]
    rows.append({**rows[-1], "id": "synthetic-current", "status": "synthetic",
                 "other_effects": {"basis": "exceedance_probability", "probability": 0.50}})
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(elc.RuleValidationError, match="status"):
        elc.load_rules(tmp_path / "rules")


@pytest.mark.parametrize("other", [
    {"basis": "exceedance_probability", "probability": float("nan")},
    {"basis": "exceedance_probability", "probability": 1.0},
    {"basis": "return_period", "return_period_years": 0},
    {"basis": "absent"},
])
def test_candidate_with_a_bad_other_effects_level_is_refused(tmp_path, other):
    shutil.copytree(DIRECTORY, tmp_path / "rules")
    path = tmp_path / "rules/data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    data["dominant_effect_candidate_rules"][0]["other_effects"] = other
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(elc.RuleValidationError, match="rule data invalid"):
        elc.load_rules(tmp_path / "rules")
