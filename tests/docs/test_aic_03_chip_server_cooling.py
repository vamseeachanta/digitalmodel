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
ABSTRACT_ONLY = {"S41", "S45", "S55", "S56"}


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
    match = re.search(r"Of (\d+) sources, (\d+) were checked", note)
    assert match and (int(match[1]), int(match[2])) == (len(sources), len(read))
    for sid in ABSTRACT_ONLY:
        assert "abstract only" in sources[sid].get("note", "")
