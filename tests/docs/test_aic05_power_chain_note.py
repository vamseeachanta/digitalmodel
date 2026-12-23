"""Offline checks for the AIC-05 power chain note (issue #5855); no network."""

import re
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
DOC_DIR = ROOT / "docs/research/ai-compute-infrastructure"
STEM = "aic-05-power-chain"


@pytest.fixture(scope="module")
def note():
    sources = yaml.safe_load((DOC_DIR / f"{STEM}.sources.yaml").read_text("utf-8"))
    records = yaml.safe_load((DOC_DIR / f"{STEM}.records.yaml").read_text("utf-8"))
    markdown = (DOC_DIR / f"{STEM}.md").read_text("utf-8")
    return sources, records, markdown


def ohio_dct_minimum_demand(contract_mw):
    """Schedule DCT tiered minimum demand after the load ramp, in MW."""
    if contract_mw <= 25:
        raise ValueError("Schedule DCT tiers start above 25,000 kW")
    if contract_mw <= 75:
        return 15 + 0.85 * (contract_mw - 25)
    return min(57.5 + (contract_mw - 75), 0.85 * contract_mw)


def test_sources_are_complete_and_cited(note):
    sources, _, markdown = note
    ids = [s["id"] for s in sources["sources"]]
    assert ids == [f"S{i}" for i in range(1, len(ids) + 1)]
    assert {s["status"] for s in sources["sources"]} <= {"read", "located_not_read"}
    cited = set(re.findall(r"\[(S\d+)\]", markdown))
    assert cited == set(ids)
    s22 = next(s for s in sources["sources"] if s["id"] == "S22")
    assert "billtext" in s22["url"] and "enrolled" in s22["citation"]


def test_computed_checks_reproduce(note):
    _, records, _ = note
    checks = {c["id"]: c for c in records["computed_checks"]}
    i = checks["power_rack_loss_output_basis_kw"]["inputs"]
    assert checks["power_rack_loss_output_basis_kw"]["value"] == pytest.approx(
        i["p_out_kw"] * (1 / i["eff"] - 1), abs=0.005)
    i = checks["power_rack_loss_input_basis_kw"]["inputs"]
    assert checks["power_rack_loss_input_basis_kw"]["value"] == pytest.approx(
        i["p_in_kw"] * (1 - i["eff"]))
    for key in ("sst_break_even_50pct_load", "sst_break_even_full_load_lower_bound"):
        i = checks[key]["inputs"]
        assert checks[key]["value"] == pytest.approx(
            i["eff_transformer"] * i["eff_rack"], abs=5e-6)
    i = checks["annual_saving_fixed_output_gwh"]["inputs"]
    assert checks["annual_saving_fixed_output_gwh"]["value"] == pytest.approx(
        i["hours"] * i["p_out_gw"] * (1 / i["eff_old"] - 1 / i["eff_new"]), abs=0.005)
    i = checks["ohio_dct_floor_example_mw"]["inputs"]
    floor = max(0.85 * i["hpd_11m_mw"], ohio_dct_minimum_demand(i["contract_mw"]))
    assert checks["ohio_dct_floor_example_mw"]["value"] == pytest.approx(floor)
    assert floor != pytest.approx(0.85 * i["contract_mw"])
    i = checks["bbu_energy_kwh"]["inputs"]
    assert checks["bbu_energy_kwh"]["value"] == [
        pytest.approx(i["p_kw"] * s / 3600) for s in i["seconds"]]


def test_note_states_corrected_figures(note):
    _, _, markdown = note
    for phrase in ("fully air-cooled", "20.4 kW", "96.53 %", "276.5 GWh",
                   "38.25 MW", "4,069 MW", "3,779 MW", "3,869 MW",
                   "5,000 kVA", "UPS transformer used within a UPS", "steel in distribution transformers"):
        assert phrase.lower() in markdown.lower(), phrase
    for stale in ("liquid-cooled load", "about 97.5 %", "about 263 GWh",
                  "earns the large-load treatment", "up to 2,500 kVA",
                  "75 % of the market"):
        assert stale not in markdown, stale


def test_pulse_rows_keep_shared_vendors(note):
    _, records, _ = note
    rows = records["pulse_requirements"]["rows"]
    assert set(rows[0]["vendors"]) == {"Microsoft", "Meta"}
    assert rows[0]["requirement"].startswith("175")
    for row in rows[1:]:
        assert set(row["vendors"]) == {"Microsoft", "Meta", "Google"}


def test_grid_event_values_and_bases(note):
    _, records, _ = note
    events = {e["date"]: e for e in records["grid_events"]}
    july26 = events["2026-07-22"]
    assert sum(july26["reported_steps_mw"]) == july26["reported_steps_sum_mw"] == 4069
    assert july26["dominion_net_estimate_mw"] == 17448 - 13579
    assert july26["pjm_rto_load_change_mw"] == 99984 - 96205
    assert july26["load_mw"] != july26["reported_steps_sum_mw"]
    assert "summary" in july26["load_basis"]
    assert events["2025-02-17"]["load_mw"] == 1800
    assert "S26" in events["2025-02-17"]["sources"]
    assert "25-30 substations" in events["2024-07-10"]["detail"]
