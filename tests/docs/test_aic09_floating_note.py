"""Offline checks for the AIC-09 floating data centre note (#5855, PR #5874)."""

import re
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
DOC_DIR = ROOT / "docs/research/ai-compute-infrastructure"
STEM = "aic-09-floating-offshore-data-centres"
GPM_PER_M3H = 1 / 0.227124707  # US gallons per minute in one m3/h


@pytest.fixture(scope="module")
def note():
    sources = yaml.safe_load((DOC_DIR / f"{STEM}.sources.yaml").read_text("utf-8"))
    records = yaml.safe_load((DOC_DIR / f"{STEM}.records.yaml").read_text("utf-8"))
    markdown = (DOC_DIR / f"{STEM}.md").read_text("utf-8")
    projects = {p["id"]: p for p in records["records"]["projects"]}
    computed = {c["id"]: c for c in records["records"]["computed"]}
    return sources, projects, computed, markdown


def test_every_cited_source_resolves_and_is_used(note):
    sources, projects, computed, markdown = note
    ids = [s["id"] for s in sources["sources"]]
    assert len(ids) == len(set(ids))
    text = markdown + yaml.safe_dump([projects, computed])
    cited = set(re.findall(r"\bF\d+\b", text))
    assert cited <= set(ids), sorted(cited - set(ids))
    assert set(ids) <= cited, sorted(set(ids) - cited)


def test_c01_is_a_hypothetical_full_load_case(note):
    _, projects, computed, markdown = note
    flow_m3h = 7e6 / (1025 * 3990 * 2.2) * 3600
    gpm = flow_m3h * GPM_PER_M3H
    assert round(gpm) == 12332
    c01 = computed["C01"]
    assert "hypothetical" in c01["quantity"].lower()
    assert "12,332" in c01["result"]
    assert "matches" not in markdown.split("**Seawater cooling.**")[1][:600]
    # Permitted discharge: 6.5 million gal/day and at most 4 F [F59].
    assert round(6.5e6 / 1440) == 4514
    assert "4,514" in c01["check"] and "F59" in c01["check"]


def test_keppel_it_load_uses_the_eia_value(note):
    _, projects, computed, _ = note
    p02 = projects["P02"]
    assert "19.2" in str(p02["it_capacity_mw"]) and "F8" in str(p02["it_capacity_mw"])
    assert "retention pile" in p02["mooring"]
    assert f"{19200 / 7580:.2f}" == "2.53"
    assert "2.53" in computed["C05"]["result"]
    assert "3.3 kW/m2 of sea space" not in computed["C05"]["result"]


def test_texas_queue_is_not_attributed_to_data_centres_alone(note):
    _, projects, _, markdown = note
    assert "90 percent of them from data centres" not in markdown
    assert "crypto" in markdown and "75 MW" in markdown
    assert "F51" in str(projects["P09"]) or "F51" in markdown


def test_yokohama_ratings_are_recorded(note):
    _, projects, _, markdown = note
    assert "No IT kW, solar kW or battery kWh has been published" not in markdown
    power = projects["P03"]["power"]
    assert "44 kW" in power and "358 kWh" in power and "80 kW" in power


def test_orcadian_events_are_separate(note):
    _, projects, _, markdown = note
    status = projects["P16"]["status"]
    assert "cancelled" not in status.lower()
    assert "F55" in status and "F56" in status
    assert "tenants walking away" not in markdown


def test_stockton_approval_count(note):
    _, _, _, markdown = note
    assert "Eight agencies gave approvals" not in markdown
    assert "seven" in markdown and "F57" in markdown


def test_fire_note_drops_clean_agent_for_in_rack_batteries(note):
    _, _, _, markdown = note
    fire = markdown.split("**Fire.**")[1].split("**FPSO")[0]
    assert "approved water mist or clean agent" not in fire
    assert "5-32" in fire and "in the racks" in fire
