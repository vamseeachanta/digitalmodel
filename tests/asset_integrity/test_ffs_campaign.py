"""Worked examples for the offline FFS campaign and its two category checks."""

import json
import re
from dataclasses import replace
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.asset_integrity.ffs_campaign import run_campaign

ROOT = Path(__file__).resolve().parents[2]
INPUT = ROOT / "examples/workflows/ffs-campaign-demo/input.yml"
REPORT = ROOT / "docs/api/ffs/ffs-campaign-demo.html"


@pytest.fixture
def campaign():
    return yaml.safe_load(INPUT.read_text(encoding="utf-8"))["ffs_campaign"]


def test_qualitative_rbi_and_interval_worked_case(campaign):
    result = run_campaign(campaign)
    register = result["rbi_rank_register"]
    assert [(r["rank"], r["component_id"], r["pof_category"], r["cof_class"],
             r["risk_score"], r["risk_band"]) for r in register] == [
        (1, "PIPE-03", 5, "E", 25, "HIGH"),
        (2, "PIPE-04", 5, "D", 20, "HIGH"),
        (3, "PIPE-05", 5, "C", 15, "MEDIUM-HIGH"),
        # #5415 (PRO-121): t_c from the wall outside the flaw; PIPE-02 RSF
        # 1.000 -> 0.892 (below 0.9), PoF 2 -> 4, risk 6 -> 12.
        (4, "PIPE-02", 4, "C", 12, "MEDIUM-HIGH"),
        (5, "PIPE-01", 1, "A", 1, "LOW"),
    ]
    assert [r["inputs"]["remaining_life_yr"] for r in register] == pytest.approx(
        [0, 0, 7.5, 22, 42.5], abs=1e-9
    )
    assert [r["recommended_interval_yr"] for r in register] == pytest.approx(
        [0, 0, 3.75, 4, 8], abs=1e-9
    )
    # Incomplete coverage calls for action now, even with a passing strength screen.
    assert [r["next_inspection_interval_yr"] for r in register] == pytest.approx(
        [0, 0, 3.75, 0, 8], abs=1e-9
    )
    assert register[2]["pof_subscores"] == {
        "rsf_margin": 1, "life_ratio": 4, "corrosion_trend_bump": 1,
    }
    assert register[2]["inputs"]["corrosion_rate_mm_yr"] == pytest.approx(0.3048)
    assert register[3]["inspection_plan"]["next_inspection_interval_years"] == 8
    assert register[4]["half_life_interval_yr"] == pytest.approx(21.25)
    field = result["sufficiency"]
    assert [(r["assessment_type"], r["status"], r["verdict"]) for r in field] == [
        # #5415: PIPE-02 RSF 0.892 and PIPE-03 RSF 0.812 (was 0.991) are below
        # RSFa 0.9, so both re-rate; PIPE-03 was REPAIR.
        ("GML", "SUFFICIENT", "ACCEPT"), ("LML", "TAKE_MORE", "RE_RATE"),
        ("LML", "ESCALATE", "RE_RATE"), ("GML", "ESCALATE", "REPAIR"),
        ("GML", "SUFFICIENT", "ACCEPT"),
    ]
    assert field[1]["actions"][0]["action"] == "densify_readings"
    assert field[1]["actions"][0]["count"] == 3


def test_repair_category_examples_are_joined_by_id_and_verdict(campaign):
    result = run_campaign(campaign)
    repairs = result["repair_recommendations"]
    assert set(repairs) == {
        r["component_id"] for r in result["sufficiency"] if r["verdict"] == "REPAIR"
    } == {"PIPE-04"}
    # #5415 (PRO-121): PIPE-03 re-rates (RSF 0.812 < 0.9) instead of REPAIR, so
    # its Type A recommendation (classes C and D, 3 years) is no longer issued.
    for key, defect, classes, interval in (
        ("PIPE-04", "Type B", ["A"], 5),
    ):
        repair = repairs[key]
        assert repair["iso_defect_type"] == defect
        assert repair["candidate_classes"] == classes
        assert set(repair["excluded"]) == set("ABCDE") - set(classes)
        assert repair["reinspection_interval_yr"] == interval
    assert "PIPE-03" not in repairs


def test_offline_workflow_matches_published_report():
    from digitalmodel.workflow_api import run_workflow

    envelope = run_workflow("ffs-campaign-demo", verify_reproducible=True)
    assert envelope.status == "ok", envelope.warnings
    assert envelope.determinism["reproducible"] is True
    report = envelope.result["value"]["report_html"]
    assert report.encode() == REPORT.read_bytes()
    assert report.count("<html") == 1
    assert "http" not in report and "<script" not in report
    assert report.count("Composite Repair Recommendation") == 1  # PIPE-04 (#5415)
    for item in ("TAKE_MORE", "Densify readings (×3)", "RBI rank register",
                 "Next inspection", "Type B", "3.75"):
        assert item in report
    assert "Type A" not in report  # PIPE-03 re-rates since #5415 (PRO-121)


def test_explicit_zero_rate_and_escaped_identifiers(campaign):
    first = campaign["components"][0]["component"]
    first.update(component_id="<pipe&>", corrosion_rate_in_per_yr=0)
    campaign["campaign_id"] = "<script>"
    result = run_campaign(campaign)
    json.dumps(result, allow_nan=False)
    last = result["rbi_rank_register"][-1]
    assert last["inputs"]["remaining_life_yr"] is None
    assert last["next_inspection_interval_yr"] == 8
    html = result["report_html"]
    assert "&lt;pipe&amp;&gt;" in html and "&lt;script&gt;" in html
    assert "<script>" not in html and "<pipe&>" not in html


def test_synthetic_disclosure_is_explicit_and_precedes_the_results(campaign):
    campaign["synthetic_data"] = True
    report = run_campaign(campaign)["report_html"]
    disclosure = "All components and readings are synthetic and illustrate the workflow only."
    assert report.index("<h1>") < report.index(disclosure)
    assert report.index(disclosure) < report.index("Field measurement sufficiency")
    assert report.encode() == REPORT.read_bytes()
    assert "http" not in report and "<script" not in report
    for value in (False, None):
        if value is None:
            del campaign["synthetic_data"]
        else:
            campaign["synthetic_data"] = value
        assert disclosure not in run_campaign(campaign)["report_html"]


@pytest.mark.parametrize("value", ["false", 0, None])
def test_synthetic_disclosure_requires_a_boolean(campaign, value):
    campaign["synthetic_data"] = value
    with pytest.raises(ValueError, match="synthetic_data must be a boolean"):
        run_campaign(campaign)


def test_ranked_rows_flag_actions_due_now(campaign):
    report = run_campaign(campaign)["report_html"]
    rows = [dict(re.findall(r'data-label="([^"]+)">([^<]*)</td>', row))
            for row in re.findall(r"<tr>(.*?)</tr>", report, re.DOTALL)
            if 'data-label="Rank"' in row]
    assert [(row["Component"], row["Action"]) for row in rows] == [
        ("PIPE-03", "Act now"), ("PIPE-04", "Act now"),
        ("PIPE-05", "Planned"), ("PIPE-02", "Act now"), ("PIPE-01", "Planned"),
    ]
    assert all((row["Next inspection (yr)"] == "0") == (row["Action"] == "Act now")
               for row in rows)


def test_passing_screen_with_escalated_field_status_requires_action(campaign, monkeypatch):
    from digitalmodel.asset_integrity import ffs_campaign

    assess = ffs_campaign.assess_component

    def escalate_field_status(*args, **kwargs):
        result = assess(*args, **kwargs)
        assert result.passes
        # Exercise the campaign's independent field-status guard while retaining
        # the real passing strength assessment and positive planning estimate.
        return replace(
            result,
            sufficiency_status="ESCALATE",
            sufficiency=replace(
                result.sufficiency,
                status="ESCALATE",
                reasons=["Engineering review required before the next inspection."],
            ),
        )

    monkeypatch.setattr(ffs_campaign, "assess_component", escalate_field_status)
    campaign["components"] = campaign["components"][:1]
    result = run_campaign(campaign)
    entry, = result["rbi_rank_register"]
    assert entry["verdict"] == "ACCEPT"
    assert result["sufficiency"][0]["status"] == entry["sufficiency_status"] == "ESCALATE"
    assert entry["recommended_interval_yr"] == 8
    assert entry["next_inspection_interval_yr"] == 0
    assert entry["next_inspection_basis"] == "ESCALATE"
    rows = [dict(re.findall(r'data-label="([^"]+)">([^<]*)</td>', row))
            for row in re.findall(r"<tr>(.*?)</tr>", result["report_html"], re.DOTALL)
            if 'data-label="Rank"' in row]
    assert len(rows) == 1
    assert rows[0]["Component"] == entry["component_id"]
    assert rows[0]["Next inspection (yr)"] == "0"
    assert rows[0]["Action"] == "Act now"


def test_equal_score_ranks_shortest_life_first_and_handles_mm(campaign):
    first, second = campaign["components"][:2]
    first["consequence_class"] = "D"
    second["consequence_class"] = "B"
    second["input_units"] = "mm"
    second["grid"] = [[25.4 * x for x in row] for row in second["grid"]]
    campaign["components"] = [first, second]
    result = run_campaign(campaign)
    assert [(r["component_id"], r["risk_score"]) for r in result["rbi_rank_register"]] == [
        ("PIPE-02", 8), ("PIPE-01", 4),  # PIPE-02 PoF 4 since #5415 (was 2)
    ]
    assert not result["repair_recommendations"]
    assert "Composite Repair Recommendation" not in result["report_html"]


def test_empty_or_duplicate_campaign_fails(campaign):
    with pytest.raises(ValueError, match="components"):
        run_campaign({**campaign, "components": []})
    campaign["components"][1]["component"]["component_id"] = "PIPE-01"
    with pytest.raises(ValueError, match="component_id"):
        run_campaign(campaign)


@pytest.mark.parametrize("rate", [None, True, -0.1, float("nan")])
def test_missing_or_invalid_rate_cannot_be_assumed_zero(campaign, rate):
    campaign["components"][0]["component"]["corrosion_rate_in_per_yr"] = rate
    with pytest.raises(ValueError, match="corrosion_rate_in_per_yr"):
        run_campaign(campaign)


def test_unsupported_flaw_is_not_ranked(campaign):
    campaign["components"][2]["row_spacing_in"] = 100
    # #5415: the flaw now enters the RSF (Rt < 1), so the Folias lambda cap
    # flags it and RBI screening refuses it as an unestablished basis.
    with pytest.raises(ValueError, match="PIPE-03.*ESCALATE|FOLIAS_LAMBDA_GT_20"):
        run_campaign(campaign)


@pytest.mark.parametrize("reading", [True, None, 0, -0.1, float("nan"), 12.7])
def test_invalid_readings_are_not_ranked(campaign, reading):
    campaign["components"][0]["grid"][1][1] = reading
    with pytest.raises(ValueError, match="grid"):
        run_campaign(campaign)


def test_repair_needs_explicit_operating_evidence(campaign):
    # PIPE-04 is the REPAIR component since #5415 (PIPE-03 re-rates).
    context = campaign["components"][3]["repair_context"]
    context["through_wall_within_repair_life"] = "false"
    with pytest.raises(ValueError, match="must be a boolean"):
        run_campaign(campaign)
    del context["through_wall_within_repair_life"]
    with pytest.raises(ValueError, match="PIPE-04.*repair_context"):
        run_campaign(campaign)


@pytest.mark.parametrize("breach", ["active_leak", "through_wall_now"])
def test_breached_wall_is_never_re_rated(campaign, breach):
    # #5470 (PRO-143): PIPE-03 re-rates on wall loss alone (RSF 0.812 < 0.9).
    # A stated leak or through-wall defect makes it REPAIR, without a re-rated
    # pressure, and its repair context then reaches the composite repair screen.
    campaign["components"][2]["repair_context"][breach] = True
    result = run_campaign(campaign)
    verdicts = {r["component_id"]: r["verdict"] for r in result["sufficiency"]}
    assert verdicts["PIPE-03"] == "REPAIR"
    entry = next(r for r in result["rbi_rank_register"] if r["component_id"] == "PIPE-03")
    assert entry["next_inspection_interval_yr"] == 0.0
    assert entry["next_inspection_basis"] == "REPAIR"
    repair = result["repair_recommendations"]["PIPE-03"]
    # A through-wall defect is ISO/TS 24817 Type B; only class A seals it.
    assert (repair["iso_defect_type"], repair["candidate_classes"]) == ("Type B", ["A"])
    assert not any("PIPE-03" in e["input"] for e in result["inputs_not_used"])


@pytest.mark.parametrize("breach", ["active_leak", "through_wall_now"])
def test_breach_overrides_accept_and_keeps_screen_verdict(campaign, breach):
    from digitalmodel.asset_integrity.assessment import FFSComponent, assess_component

    row = campaign["components"][0]  # PIPE-01, ACCEPT on wall loss
    context = {**campaign["components"][2]["repair_context"], breach: True}
    result = assess_component(
        FFSComponent(**row["component"]), np.array(row["grid"]),
        row_spacing_in=row["row_spacing_in"], repair_context=context,
    )
    assert result.verdict == "REPAIR"
    assert result.decision["screen_verdict"] == "ACCEPT"
    assert result.decision["breached_by"] == [breach]
    assert result.decision["rerated_mawp_psi"] is None
    assert result.repair_recommendation is not None
    assert not result.passes


def test_unused_repair_inputs_are_named_one_by_one(campaign):
    result = run_campaign(campaign)
    named = {e["input"].rsplit(".", 1)[1] for e in result["inputs_not_used"]
             if e["input"].startswith("ffs_campaign.components[PIPE-03]")}
    assert named == {"pressure_psi", "defect_type", "service", "temperature_f",
                     "repair_life_yr", "through_wall_within_repair_life", "axial_load"}
    assert all("RE_RATE" in e["reason"] for e in result["inputs_not_used"])
    # The repair route stays exercised by the example: PIPE-04 reaches it.
    assert result["repair_recommendations"]["PIPE-04"]["candidate_classes"] == ["A"]
    assert not any("PIPE-04" in e["input"] for e in result["inputs_not_used"])


@pytest.mark.parametrize("row", [None, {}, {"component": None}])
def test_campaign_requires_component_records(campaign, row):
    with pytest.raises(ValueError, match="component"):
        run_campaign(dict(campaign, components=[row]))


def test_campaign_requires_a_mapping():
    with pytest.raises(ValueError, match="campaign"):
        run_campaign(None)


@pytest.mark.parametrize("field", ["input_units", "design_code", "grid"])
def test_campaign_requires_a_grid_with_units_and_design_code(campaign, field):
    row = campaign["components"][0]
    if field == "grid":
        del row[field]
    elif field == "design_code":
        row["component"][field] = None
    else:
        row[field] = None
    with pytest.raises(ValueError, match=field):
        run_campaign(campaign)


def test_campaign_refuses_misspelled_breach_flag(campaign):
    campaign["components"][0]["repair_context"] = {"active_leak_typo": True}
    with pytest.raises(ValueError, match="active_leak_typo"):
        run_campaign(campaign)


def test_campaign_rejects_malformed_repair_record(campaign):
    campaign["components"][0]["repair_context"] = False
    with pytest.raises(ValueError, match="repair_context"):
        run_campaign(campaign)


@pytest.mark.parametrize("as_rows", [False, True])
def test_masked_grid_cannot_grant_clearance(campaign, as_rows):
    # The first synthetic spool normally gets 8 years. Masking 16 of 16
    # readings leaves zero measurements, regardless of the backing values.
    campaign["components"] = campaign["components"][:1]
    row = campaign["components"][0]
    grid = np.ma.array(row["grid"], mask=True)
    row["grid"] = list(grid) if as_rows else grid
    with pytest.raises(ValueError, match="grid"):
        run_campaign(campaign)
