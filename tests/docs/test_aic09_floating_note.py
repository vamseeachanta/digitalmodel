"""Offline checks for the AIC-09 floating data centre note (#5855, PR #5874)."""

import math
import re
from pathlib import Path

import numpy as np
import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
DOC_DIR = ROOT / "docs/research/ai-compute-infrastructure"
STEM = "aic-09-floating-offshore-data-centres"
GPM_PER_M3H = 1 / 0.227124707  # US gallons per minute in one m3/h
US_GAL_M3 = 0.003785411784
RHO_CP = 1025 * 3990  # assumed seawater rho (kg/m3) x cp (J/kg K)

NUMBER = r"(?<![\w.])(\d{1,3}(?:,\d{3})+|\d+)(\.\d+)?(?![\w.])"


def numbers_before(text, unit):
    """Every plain decimal number written directly before ``unit`` in ``text``.

    Thousands separators are accepted; "nan", "inf" and empty text give none.
    """
    pattern = NUMBER + r"\s*" + re.escape(unit)
    return [float(m.group(1).replace(",", "") + (m.group(2) or "")) for m in re.finditer(pattern, text or "")]


def written_as(value, text, unit, places=2):
    """True when ``value``, rounded to ``places``, is written before ``unit``."""
    value = float(value)
    if not math.isfinite(value):
        return False
    return any(abs(n - round(value, places)) < 0.5 * 10**-places for n in numbers_before(text, unit))


@pytest.fixture(scope="module")
def note():
    sources = yaml.safe_load((DOC_DIR / f"{STEM}.sources.yaml").read_text("utf-8"))
    records = yaml.safe_load((DOC_DIR / f"{STEM}.records.yaml").read_text("utf-8"))
    markdown = (DOC_DIR / f"{STEM}.md").read_text("utf-8")
    projects = {p["id"]: p for p in records["records"]["projects"]}
    computed = {c["id"]: c for c in records["records"]["computed"]}
    return sources, projects, computed, markdown


def section(markdown, start, end):
    return markdown.split(start)[1].split(end)[0]


def test_number_helpers_handle_unusual_inputs():
    assert numbers_before("2,801 m3/h and 12,332.5 gpm", "gpm") == [12332.5]
    assert numbers_before("nan MW, inf MW and MW", "MW") == []
    assert numbers_before("", "MW") == [] and numbers_before(None, "MW") == []
    assert not written_as(float("nan"), "nan MW", "MW")
    assert written_as(np.int32(7), "7 MW", "MW", places=0)
    assert written_as(np.float64(2.56231), "about 2.56 MW", "MW")
    assert not written_as(2.56231, "about 99.99 MW", "MW")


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
    flow_m3h = 7e6 / (RHO_CP * 2.2) * 3600
    gpm = flow_m3h * GPM_PER_M3H
    assert round(gpm) == 12332
    c01 = computed["C01"]
    assert "hypothetical" in c01["quantity"].lower()
    assert "12,332" in c01["result"]
    assert "matches" not in markdown.split("**Seawater cooling.**")[1][:600]
    # Project estimate: about 6.5 million gal/day and at most 4 F over intake [F64].
    assert round(6.5e6 / 1440) == 4514
    assert "4,514" in c01["check"] and "F64" in c01["check"]


def test_stockton_heat_at_the_estimated_flow_is_computed_independently(note):
    _, projects, computed, markdown = note
    flow_m3s = 6.5e6 * US_GAL_M3 / 86_400
    assert flow_m3s == pytest.approx(0.28478214, rel=1e-7)
    heat_mw = flow_m3s * RHO_CP * 2.2 / 1e6
    exact_mw = flow_m3s * RHO_CP * (4 * 5 / 9) / 1e6
    assert heat_mw == pytest.approx(2.56231, abs=5e-6)
    cooling = section(markdown, "**Seawater cooling.**", "**Fire.**")
    for text in (cooling, computed["C01"]["check"]):
        assert written_as(heat_mw, text, "MW"), text
        assert written_as(exact_mw, text, "MW") and "2.222 K" in text
    assert written_as(1025.216, cooling, "m3/h", places=0)


def test_stockton_estimate_is_kept_apart_from_the_permit_limit(note):
    sources, projects, computed, markdown = note
    by_id = {s["id"]: s for s in sources["sources"]}
    assert "8 Jan 2024" in by_id["F64"]["citation"] and "supersede" in by_id["F64"]["note"]
    assert "F64" in by_id["F59"]["note"]
    stockton = section(markdown, "**Nautilus Stockton", "**Keppel")
    assert "project estimate" in stockton and "F64" in stockton
    assert "EFF-001" in stockton and "INF-001" in stockton and "same day" in stockton
    assert written_as(20 * 5 / 9, stockton, "K", places=1)
    assert "permitted discharge" not in (markdown + str(projects["P01"]) + str(computed["C01"])).lower()
    cfd = section(markdown, "## CFD cross-references", "## Continual improvement")
    assert "project estimate" in cfd and "F64" in cfd


def test_keppel_it_load_uses_the_eia_value(note):
    _, projects, computed, _ = note
    p02 = projects["P02"]
    assert "19.2" in str(p02["it_capacity_mw"]) and "F8" in str(p02["it_capacity_mw"])
    assert "retention pile" in p02["mooring"]
    assert "3.3 kW/m2 of sea space" not in computed["C05"]["result"]


def test_c05_densities_match_independent_arithmetic(note):
    _, _, computed, markdown = note
    result = computed["C05"]["result"]
    expected = {
        "SHI hull plan": 50_000 / (190 * 60),
        "Keppel sea space": 19_200 / 7_580,
        "Keppel hull plan": 19_200 / (np.int32(101) * np.int32(57)),
        "Keppel press figure": 25_000 / 7_580,
    }
    assert expected["Keppel hull plan"] == pytest.approx(3.33507, abs=5e-6)
    written = numbers_before(result, "kW/m2")
    assert len(written) == len(expected), written
    for (label, value), shown in zip(expected.items(), written):
        assert shown == round(float(value), 2), (label, shown, value)
    uplift = (25_000 / 7_580) / (19_200 / 7_580) - 1
    assert written_as(100 * uplift, result, "percent", places=1)


def test_texas_queue_is_not_attributed_to_data_centres_alone(note):
    _, projects, _, markdown = note
    assert "90 percent of them from data centres" not in markdown
    assert "crypto" in markdown and "75 MW" in markdown
    assert "F51" in str(projects["P09"]) or "F51" in markdown


def test_texas_single_unit_exemption_is_not_claimed(note):
    _, projects, _, markdown = note
    texas = section(markdown, "- Texas grid queue and pause:", "**Korean designs")
    p09 = projects["P09"]["grid_context"]
    for text in (texas, p09):
        assert "Base Load not Subject to Additional Study" in text
        assert "aggregate" in text and "F65" in text
        assert "unproven" in text
        assert "below the 75 MW threshold" not in text and "is below 75 MW" not in text
    assert "not on a single unit" not in markdown
    assert written_as(50 + 25, texas, "MW", places=0) and written_as(2 * 50, texas, "MW", places=0)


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


def test_orcadian_power_station_rating_is_not_it_capacity(note):
    _, projects, _, markdown = note
    p16 = projects["P16"]
    it, power = str(p16["it_capacity_mw"]), str(p16["power"])
    assert "200 MW offshore power station" in power and "F56" in power
    assert "F56" in it and "not stated" in it
    assert "power station" not in it
    assert "mutual" in p16["status"]
    risk = section(markdown, "- **Risk to value.**", "## Open questions")
    assert "mutual consent" in risk and "Orcadian's partner ended" not in risk


def test_stockton_approval_count(note):
    _, _, _, markdown = note
    assert "Eight agencies gave approvals" not in markdown
    assert "seven" in markdown and "F57" in markdown


def test_fire_note_follows_the_cited_ds_5_32_edition(note):
    _, _, _, markdown = note
    fire = section(markdown, "**Fire.**", "**FPSO")
    assert "approved water mist or clean agent" not in fire
    distributed = next(line for line in fire.splitlines() if "in the racks" in line)
    assert "excludes clean-agent and hybrid" in distributed and "2.4.3.6.4.1" in distributed
    assert re.search(r"\b(recommends|permits|allows|uses)\s+clean[- ]agent", distributed) is None
    assert "HC-2" in distributed and "2.4.3.6.3.1" in distributed
    # HKA (April 2024) predates the July 2026 revision; its mist exclusion is historical only.
    assert "F63" not in distributed or ("predates" in distributed and "historical" in distributed)


def test_fire_claims_outside_the_sources_are_labelled(note):
    sources, _, _, markdown = note
    fire = section(markdown, "**Fire.**", "**FPSO")
    rooms = next(line for line in fire.splitlines() if "Dedicated battery" in line)
    assert "5-28" in rooms and "2.4.3.8.1" in rooms and "F66" in rooms
    assert "engineering judgement" in rooms
    crew = next(line for line in fire.splitlines() if "fire brigade" in line)
    assert "engineering judgement" in crew and "F48" not in crew
    status = {s["id"]: s["status"] for s in sources["sources"]}
    assert status["F48"] == "read" and status["F60"] == "read"
    assert "not read" not in fire
