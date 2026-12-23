"""Offline checks of the AIC-03 chip and server cooling note (issue #5855).

The checks pin the arithmetic and the evidence wording that the second reader
corrected on PR #5857. AIC03_DIR may point at another copy of the three files.
"""

import os
import re
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
DOC_DIR = Path(os.environ.get("AIC03_DIR", ROOT / "docs/research/ai-compute-infrastructure"))
NOTE = DOC_DIR / "aic-03-chip-server-cooling.md"
SOURCES = DOC_DIR / "aic-03-chip-server-cooling.sources.yaml"
RECORDS = DOC_DIR / "aic-03-chip-server-cooling.records.yaml"
PG25_RHO_CP = 4017.0  # kJ/(m3 K), [S39]
ABSTRACT_ONLY = {"S45", "S55", "S56"}


def rise_k(liquid_kw, flow_lpm):
    return 60_000 * liquid_kw / (PG25_RHO_CP * flow_lpm)


@pytest.fixture(scope="module")
def note():
    return NOTE.read_text(encoding="utf-8")


@pytest.fixture(scope="module")
def records():
    return {r["id"]: r for r in yaml.safe_load(RECORDS.read_text())["records"]}


@pytest.fixture(scope="module")
def sources():
    return {s["id"]: s for s in yaml.safe_load(SOURCES.read_text())["sources"]}


def test_uqd04_flow_at_5_m_s_is_not_labelled_rated(records):
    r33 = records["R33"]
    assert "rated" not in r33["metric"]
    rated = [r for r in records.values() if r["source"] == "S23" and r["metric"] == "rated flow"]
    assert [r["value"] for r in rated] == [6.4]
    assert records["R49"]["value"] == 6.44
    assert r33["value"] == 9.4  # Danfoss 5 m/s reference flow [S23]


def test_r41_rise_follows_r39_and_r15(records):
    load, flow = records["R39"]["value"], records["R15"]["value"]
    assert (load, flow) == (115, 130)
    assert records["R41"]["value"] == round(rise_k(load, flow), 1) == 13.2


def test_uqd_5_m_s_is_guidance_and_washout_flow(note):
    assert "limits maximum flow" not in note
    assert "12.88 L/min" in note
    assert 2 * 6.44 == pytest.approx(12.88)


def test_warm_supply_does_not_claim_chiller_removal(note):
    assert "removes chillers" not in note
    assert "where site conditions permit" in note


def test_gb200_and_gb300_rises(note, records):
    gb200 = rise_k(115, 130)
    assert gb200 == pytest.approx(13.213, abs=1e-3)
    assert gb200 / 12 - 1 == pytest.approx(0.101, abs=1e-3)
    assert "10.1 %" in note
    assert "13.213 / 12 − 1" in note
    assert round(rise_k(0.9 * 135, 177), 1) == records["R57"]["value"] == 10.3
    assert round(rise_k(0.9 * 155, 177), 1) == records["R58"]["value"] == 11.8
    assert "inside the OCP 7.5 to 12 K band or near it" not in note


def test_80_percent_share_is_not_immersion_economics(note):
    economic = note.split("## Economic view", 1)[1].split("## ", 1)[0]
    assert "80 %" not in economic
    assert "semiconductor coolant output" in note


def test_superpod_minimum_carries_no_claimed_margin(note):
    assert "carries margin for recirculation" not in note


def test_evidence_counts_match_sources(note, sources):
    read = {k for k, v in sources.items() if v["status"] == "read"}
    assert "read in full" not in note
    unread = {k for k, v in sources.items() if v["status"] == "located_not_read"}
    assert "opened every source" not in note
    assert "Of 60 sources" not in note
    for text in (note.split("## Findings", 1)[0].split("## Evidence status")):
        match = re.search(r"All (\d+) sources were attempted: (\d+) were checked .*?(\d+) could not be opened", text, re.S)
        assert match, text[:80]
        assert tuple(int(g) for g in match.groups()) == (len(sources), len(read), len(unread))
    assert len(read) + len(unread) == len(sources)
    for sid in ABSTRACT_ONLY:
        assert "abstract only" in sources[sid].get("note", "")


def test_s51_rack_power_is_electrical_not_liquid(note):
    assert "It differs from [S16] in both heat and rise" not in note
    assert "120 to 130 kW of electrical power" in note
    # 170 L/min at 10 K carries 113.8 kW on PG25; 120 and 130 kW all to liquid need 179.2 and 194.2 L/min
    assert PG25_RHO_CP * 170 * 10 / 60_000 == pytest.approx(113.815, abs=1e-3)
    assert 60_000 * 120 / (PG25_RHO_CP * 10) == pytest.approx(179.238, abs=1e-3)
    assert 60_000 * 130 / (PG25_RHO_CP * 10) == pytest.approx(194.175, abs=1e-3)
    assert "113.8 kW" in note and "assumes all of the 120 to 130 kW" in note


def test_r37_minimum_rests_on_the_reference_card(records):
    assert records["R37"]["source"] == "S61"


def test_s41_value_cites_the_slide(sources, records):
    assert sources["S41"]["url"].endswith("#page=11")
    assert "slide 11" in sources["S41"]["note"]
    assert "slide" in records["R36"]["basis"]


def test_zwijndrecht_exemption_refusal_and_appeal(note, sources):
    assert "pending a temporary exemption" not in note
    assert sources["S64"]["status"] == "read"
    pfas = note.split("### Immersion and the PFAS exit", 1)[1].split("###", 1)[0]
    assert "refused" in pfas and "appeal" in pfas and "[S64]" in pfas


def test_s30_breakdown_scoped_to_base_oil(note):
    assert "Breakdown voltage changes little [S30]" not in note
    assert "77 to 56 kV" in note
    assert round((77 - 56) / 77 * 100, 1) == 27.3


def test_r54_keeps_strict_less_than(records):
    assert "less than" in records["R54"]["metric"]


def test_plant_stop_is_not_cited_as_an_immersion_fluid_shortage(note):
    # No source ties the Zwijndrecht stop to immersion-fluid output; S12 reports slowed adoption only.
    assert "short of fluid" not in note
    adoption = "PFAS regulation and the end of Novec production have slowed adoption of two-phase immersion cooling [S12]"
    summary = note.split("## Evidence status", 1)[0]
    assert adoption in summary
    findings_line = next(l for l in note.splitlines() if l.startswith("- Two-phase immersion is limited"))
    assert "[S57]" not in findings_line and "[S64]" not in findings_line
    assert adoption in findings_line
