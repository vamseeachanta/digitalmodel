# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""DNV-OS-E301 (October 2010) associated return periods and directions (#7288).

Cited values were checked against the free DNV edition
(https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2010-10/OS-E301.pdf):

* Ch.2 Sec.1 A205 (page 18): wind and waves with 100-year return periods
  together with current with a 10-year return period, for Norwegian waters and
  some other extra-tropical locations;
* Ch.2 Sec.1 B507 (pages 26 and 27), without site-specific direction data:
  collinear, wind, waves and current in one direction 15 deg relative to the
  bow; non-collinear, waves towards the bow (0 deg), wind 30 deg and current
  45 deg relative to the waves, wind and current from the same side.

Metocean magnitudes and headings below are synthetic, for hand checking only.
"""

import copy
import json
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems import environmental_load_cases as elc

ROOT = Path(__file__).resolve().parents[2]
DIRECTORY = ROOT / "data/environmental_load_cases"

EVENTS = {
    "wave": {"extreme": {"hs_m": 10.0, "tp_s": 14.0},
             "associated": {"hs_m": 8.0, "tp_s": 13.0}},
    "wind": {"extreme": {"speed_m_s": 40.0}, "associated": {"speed_m_s": 32.0}},
    "current": {"extreme": {"speed_m_s": 1.5}, "associated": {"speed_m_s": 1.0}},
}


def test_a205_associated_return_periods_match_the_clause():
    rules = elc.load_rules(DIRECTORY)
    out = elc.combination_return_periods(rules, "dnv-os-e301-a205")
    assert out["return_periods_years"] == {"wave": 100, "wind": 100, "current": 10}
    assert out["clause"] == "Ch.2 Sec.1 A205"
    assert out["designation"] == "DNV-OS-E301"
    assert out["date"] == "2010-10-01"
    assert "extra-tropical" in out["application"]
    assert "D401" in out["application"]


def test_unknown_combination_return_period_rule_is_refused():
    with pytest.raises(ValueError, match="unknown associated return-period rule"):
        elc.combination_return_periods(elc.load_rules(DIRECTORY), "missing")


def test_b507_alignments_match_the_clause():
    rules = elc.load_rules(DIRECTORY)
    out = elc.cited_alignments(rules)
    assert out["alignments"] == {
        "dnv-os-e301-b507-collinear": {"wind_deg": 0.0, "current_deg": 0.0},
        "dnv-os-e301-b507-non-collinear": {"wind_deg": 30.0, "current_deg": 45.0},
    }
    assert out["wave_relative_to_bow_deg"] == {
        "dnv-os-e301-b507-collinear": 15.0, "dnv-os-e301-b507-non-collinear": 0.0}
    assert set(out["clauses"].values()) == {"Ch.2 Sec.1 B507"}


def test_other_side_mirrors_wind_current_and_bow_angle():
    out = elc.cited_alignments(elc.load_rules(DIRECTORY), side=-1)
    assert out["alignments"]["dnv-os-e301-b507-non-collinear"] == {
        "wind_deg": 330.0, "current_deg": 315.0}
    assert out["wave_relative_to_bow_deg"]["dnv-os-e301-b507-collinear"] == 345.0


@pytest.mark.parametrize("side", [0, 2, True, 1.0])
def test_side_must_be_plus_or_minus_one(side):
    with pytest.raises(ValueError, match="side"):
        elc.cited_alignments(elc.load_rules(DIRECTORY), side=side)


def test_cited_alignments_are_recorded_as_cited_in_the_cases():
    rules = elc.load_rules(DIRECTORY)
    cited = elc.cited_alignments(rules)
    cases = elc.generate_cases(
        rules=rules, rule_id="permanent-mooring-uls", return_period_years=100,
        events=EVENTS, headings=[90.0], alignments=cited["alignments"],
        basis_id="synthetic-dnv-b507", alignment_rules=cited)
    # 3 ISO/DIS combination rules x 1 heading x 2 cited alignments.
    assert len(cases) == 6
    spread = [c for c in cases if c["load_case"]["alignment"] == "dnv-os-e301-b507-non-collinear"]
    env = spread[0]["environment"]
    assert (env["wave"]["direction_deg"], env["wind"]["direction_deg"],
            env["current"]["direction_deg"]) == (90.0, 120.0, 135.0)
    prov = spread[0]["provenance"]
    assert prov["alignment_status"] == "cited"
    assert prov["alignment_basis"] == "DNV-OS-E301 (2010-10-01) Ch.2 Sec.1 B507"
    assert prov["wave_relative_to_bow_deg"] == 0.0


def test_alignment_differing_from_the_cited_offsets_is_refused():
    rules = elc.load_rules(DIRECTORY)
    cited = elc.cited_alignments(rules)
    edited = copy.deepcopy(cited["alignments"])
    edited["dnv-os-e301-b507-non-collinear"]["current_deg"] = 40.0
    with pytest.raises(ValueError, match="B507"):
        elc.generate_cases(
            rules=rules, rule_id="permanent-mooring-uls", return_period_years=100,
            events=EVENTS, headings=[0.0], alignments=edited,
            basis_id="synthetic", alignment_rules=cited)


def test_caller_alignments_stay_caller_supplied():
    rules = elc.load_rules(DIRECTORY)
    cases = elc.generate_cases(
        rules=rules, rule_id="permanent-mooring-uls", return_period_years=100,
        events=EVENTS, headings=[0.0], alignments={"mine": {"wind_deg": 10.0, "current_deg": 20.0}},
        basis_id="synthetic")
    assert cases[0]["provenance"]["alignment_status"] == "caller-supplied"
    assert "alignment_basis" not in cases[0]["provenance"]


def test_alignment_rule_with_an_unknown_citation_is_refused(tmp_path):
    shutil.copytree(DIRECTORY, tmp_path / "rules")
    path = tmp_path / "rules" / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    data["alignment_rules"][0]["citation_id"] = "missing-clause"
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(elc.RuleValidationError, match="missing-clause"):
        elc.load_rules(tmp_path / "rules")


def test_dnv_citations_carry_edition_and_page_locators():
    citations = elc.load_rules(DIRECTORY)["citations"]
    a205 = citations["dnv-os-e301-2010-ch2-sec1-a205"]
    b507 = citations["dnv-os-e301-2010-ch2-sec1-b507"]
    assert (a205["revision"], a205["page"]) == ("October 2010", "18")
    assert (b507["revision"], b507["page"]) == ("October 2010", "26-27")


def _cases(rules, cited):
    return elc.generate_cases(
        rules=rules, rule_id="permanent-mooring-uls", return_period_years=100,
        events=EVENTS, headings=[90.0], alignments=cited["alignments"],
        basis_id="synthetic", alignment_rules=cited)


@pytest.mark.parametrize("field,value", [
    ("alignments", {"wind_deg": 30, "current_deg": 40}),
    ("wave_relative_to_bow_deg", 15),
    ("wave_relative_to_bow_deg", None),
    ("wave_relative_to_bow_deg", float("nan")),
    ("bases", "edited"),
])
def test_edited_alignment_cannot_certify_itself(field, value):
    rules = elc.load_rules()
    cited = elc.cited_alignments(rules)
    cited[field]["dnv-os-e301-b507-non-collinear"] = value
    with pytest.raises(ValueError, match="alignment"):
        _cases(rules, cited)


def test_mirrored_bows_have_distinct_files(tmp_path):
    rules = elc.load_rules()
    cases = [case for side in (1, -1)
             for case in _cases(rules, elc.cited_alignments(rules, side=side))]
    paths = elc.write_case_specs(cases, tmp_path)
    assert len(set(paths)) == len(cases) == 12
    assert {case["provenance"]["wave_relative_to_bow_deg"] for case in cases} == {0, 15, 345}


def test_case_writer_preserves_existing_file(tmp_path):
    rules = elc.load_rules()
    case = _cases(rules, elc.cited_alignments(rules))[0]
    path = tmp_path / f"{case['case_id']}.yml"
    path.write_text("original", encoding="utf-8")
    with pytest.raises(FileExistsError):
        elc.write_case_specs([case], tmp_path)
    assert path.read_text(encoding="utf-8") == "original"


@pytest.mark.parametrize("table", ["alignment_rules", "associated_return_period_rules"])
def test_synthetic_rows_cannot_supply_cited_values(table, tmp_path):
    root = tmp_path / "rules"
    shutil.copytree(DIRECTORY, root)
    path = root / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    row = data[table][-1]
    row["status"] = "synthetic"
    if table == "alignment_rules":
        row["current_relative_to_wave_deg"] = 10
    else:
        row["return_periods_years"] = {"wave": 10, "wind": 10, "current": 1}
    path.write_text(json.dumps(data), encoding="utf-8")
    rules = elc.load_rules(root)
    with pytest.raises(ValueError, match="synthetic"):
        if table == "alignment_rules":
            elc.cited_alignments(rules)
        else:
            elc.combination_return_periods(rules, row["id"])
