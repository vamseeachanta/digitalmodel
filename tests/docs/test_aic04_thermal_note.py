"""Offline checks for the AIC-04 thermal research note (issue #5855, PR #5860).

Each test pins one second-reader point: values are recomputed from the inputs
stored in the records file, and withdrawn claims must stay out of the note.
"""

import re
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
DOC_DIR = ROOT / "docs/research/ai-compute-infrastructure"
STEM = "aic-04-rack-pod-hall-thermal"
L_PER_GAL = 3.785
KW_PER_REFRIGERATION_TON = 3.517  # 12,000 Btu/h
KW_PER_TOWER_TON = 4.396  # nominal 15,000 Btu/h of heat rejected


@pytest.fixture(scope="module")
def files():
    md = (DOC_DIR / f"{STEM}.md").read_text("utf-8")
    rec_text = (DOC_DIR / f"{STEM}.records.yaml").read_text("utf-8")
    src_text = (DOC_DIR / f"{STEM}.sources.yaml").read_text("utf-8")
    return md, yaml.safe_load(rec_text), yaml.safe_load(src_text), rec_text, src_text


def _record(records, rid):
    for group in records.values():
        if isinstance(group, list):
            for row in group:
                if isinstance(row, dict) and row.get("id") == rid:
                    return row
    raise KeyError(rid)


def _section(md, number):
    match = re.search(rf"^## {number} .*?(?=^## )", md, re.MULTILINE | re.DOTALL)
    assert match, f"section {number} missing"
    return match.group(0)


def test_sources_resolve_and_counts(files):
    md, _, sources, rec_text, _ = files
    ids = [s["id"] for s in sources["sources"]]
    assert len(ids) == len(set(ids))
    cited = set(re.findall(r"S\d+", " ".join(re.findall(r"\[S\d+\]", md))))
    cited |= set(re.findall(r"\bS\d+\b", rec_text))
    assert cited <= set(ids), sorted(cited - set(ids))
    status = [s["status"] for s in sources["sources"]]
    read, not_read = status.count("read"), status.count("located_not_read")
    assert read + not_read == len(ids)
    assert f"{read} of the {len(ids)} sources" in md


def test_point1_no_prices_in_public_files(files):
    _, _, _, rec_text, src_text = files
    md = files[0]
    for text in (md, rec_text, src_text):
        assert "$" not in text
        assert not re.search(r"(?:\bUSD|\bEUR|€|£)\s?\d", text)
        assert not re.search(r"million per MW|per W\b|/W\b", text)


def test_point2_water_ratio_from_national_volumes(files):
    md, records, _, _, _ = files
    c11 = _record(records, "C11")
    vol = c11["volumes_billion_l"]
    assert vol == {"indirect": 800, "direct": 66}
    assert round(vol["indirect"] / vol["direct"]) == c11["value"] == 12
    assert "4.52 / 0.36" not in md and "12.6" not in md
    assert _record(records, "M5")["kind"] == "model_estimate"


def test_point3_tower_water_states_ton_basis(files):
    md, records, _, _, _ = files
    c5 = _record(records, "C5")
    gpm = c5["gpm_per_ton"]
    makeup_l_per_h = (gpm["evaporation"] + gpm["drift"] + gpm["blowdown"]) * L_PER_GAL * 60
    evap_l_per_h = gpm["evaporation"] * L_PER_GAL * 60
    assert makeup_l_per_h == pytest.approx(7.63056, abs=1e-5)
    expected = {
        "makeup_refrigeration_ton": makeup_l_per_h / KW_PER_REFRIGERATION_TON,
        "makeup_tower_ton": makeup_l_per_h / KW_PER_TOWER_TON,
        "evaporation_refrigeration_ton": evap_l_per_h / KW_PER_REFRIGERATION_TON,
        "evaporation_tower_ton": evap_l_per_h / KW_PER_TOWER_TON,
    }
    for key, value in expected.items():
        assert c5["values_l_per_kwh"][key] == pytest.approx(value, abs=6e-4), key
    assert "about 2.2 L of water per kWh" not in md and "~2.2" not in md
    assert "ton basis" in md


def test_point4_adiabatic_row_keeps_operating_mode(files):
    md = files[0]
    row = next(line for line in md.splitlines() if line.startswith("| Adiabatic"))
    assert "Only at peak" not in row
    assert "continuous spray" in row


def test_point5_residual_air_scales_with_rack_power(files):
    md, records, _, _, _ = files
    for case in _record(records, "C12")["cases"]:
        air = case["rack_kw"] * (1 - case["liquid_fraction"])
        assert case["air_kw"] == pytest.approx(air, abs=0.05)
    assert {c["rack_kw"] for c in _record(records, "C12")["cases"]} >= {135, 300}
    assert "not the rack power" not in md
    assert "would remove the residual-air design case for new halls" not in md
    assert "cannot reject heat" in md


def test_point6_ride_through_claims_traceable(files):
    md, records, _, _, _ = files
    ride = _section(md, 7)
    assert not re.search(r"\b6 s\b|\b14 s\b|30 s generator", md)
    assert "about 30 s" not in md
    c8 = _record(records, "C8")
    assert c8["durations_basis"] == "assumed"
    assert c8["scenario_minutes"] == [5, 15]
    for minutes, m3 in zip(c8["scenario_minutes"], c8["storage_m3"]):
        assert m3 == pytest.approx(1000 * minutes * 60 / (1000 * 4.18 * 5), abs=0.05)
    assert "assumed" in ride


def test_point7_odense_cites_operator_announcement(files):
    md, _, sources, _, _ = files
    odense = next(line for line in md.splitlines() if "Odense site" in line)
    meta = next(s for s in sources["sources"] if "atmeta.com" in s["url"])
    assert f"[{meta['id']}]" in odense and "165,000" in odense and "2020" in odense
    assert "[S53]" not in odense
    s53 = next(s for s in sources["sources"] if s["id"] == "S53")
    assert "Odense" not in s53["citation"]


def test_point8_enefg_versions_separated(files):
    md, records, sources, _, _ = files
    urls = {s["url"] for s in sources["sources"]}
    assert "https://www.gesetze-im-internet.de/enefg/__3.html" in urls
    assert "https://dserver.bundestag.de/brd/2026/0733-26.pdf" in urls
    assert "https://dserver.bundestag.de/brd/2026/0733-26B.pdf" in urls
    reuse = _section(md, 6)
    for phrase in ("300 kW", "four years", "10 MW", "planned", "promulgat"):
        assert phrase in reuse, phrase
    g5 = _record(records, "G5")
    assert "1.6" in g5["value"] and "1.4" in g5["value"] and "four years" in g5["value"]
    assert g5["status"].startswith("passed")


# Round 3 (Codex Acma, third read): German scope, ERF exemptions, Odense.


def _in_scope(record, site):
    """Apply one EnEfG scope record to a site described by power bases in kW."""
    scope = record["scope"]
    if site.get("network_node_only") and scope.get("excludes_network_nodes"):
        return False
    return site[scope["power_basis"]] >= scope["threshold_kw"]


def test_r3_point1_german_scope_tests_are_separate(files):
    md, records, _, _, _ = files
    g0, g5 = _record(records, "G0"), _record(records, "G5")
    assert g0["version"] == "published"
    assert g0["scope"] == {
        "power_basis": "non_redundant_rated_connection_kw",
        "threshold_kw": 300,
        "excludes_network_nodes": True,
    }
    assert g5["scope"]["power_basis"] == "installed_it_kw"
    assert g5["scope"]["threshold_kw"] == 500
    assert "1099/2008" in g5["scope"]["definition"]
    # Reviewer's case: 600 kW non-redundant connection, 400 kW installed IT.
    site = {"non_redundant_rated_connection_kw": 600, "installed_it_kw": 400}
    assert _in_scope(g0, site) and not _in_scope(g5, site)
    assert not _in_scope(g0, dict(site, network_node_only=True))
    reuse = _section(md, 6)
    assert "500 kW of installed IT" in reuse and "network node" in reuse


def test_r3_point2_erf_exemptions_keep_statutory_conditions(files):
    md, records, _, _, _ = files
    g3 = " ".join(_record(records, "G3")["erf_exemptions"])
    for phrase in ("investment plan", "connection-line costs", "waste-heat price",
                   "concrete intention", "heat transfer station"):
        assert phrase in g3, phrase
    g5 = " ".join(_record(records, "G5")["erf_exemptions"])
    for phrase in ("heat-network connection exists", "cost-benefit analysis",
                   "nos. 2 to 4", "space"):
        assert phrase in g5, phrase
    reuse = _section(md, 6)
    assert "heat transfer station" in reuse and "investment plan" in reuse
    assert "covers ten years, or" not in reuse


def test_r3_point3_odense_supplier_and_dates(files):
    md, _, sources, _, _ = files
    odense = next(line for line in md.splitlines() if "Odense site" in line)
    for phrase in ("IESenergy", "8 Jan 2026", "completed in 2019", "in 2023", "13 Oct 2020"):
        assert phrase in odense, phrase
    assert "heat-pump supplier" not in odense and "carry no date" not in odense
    s79 = next(s for s in sources["sources"] if s["id"] == "S79")
    assert "IESenergy" in s79["citation"] and "8 Jan 2026" in s79["citation"]


def test_r3_notes_sources_and_bases(files):
    md, records, sources, _, _ = files
    by_id = {s["id"]: s for s in sources["sources"]}
    assert by_id["S50"]["url"].endswith("lbnl-2001637_0.pdf")
    assert "22 Apr 2025" in by_id["S67"]["citation"]
    assert "10 kW per rack air" in _record(records, "C13")["inputs"]
    assert "continuous 1 MW" in _record(records, "C6")["inputs"]
    assert _record(records, "H4")["mode"].startswith("continuous spray")
    for rid in ("G3", "G4"):
        assert "commencement of the amendment unconfirmed" in _record(records, rid)["status"]
