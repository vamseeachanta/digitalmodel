"""Offline checks of the AIC-14 CFD catalogue (issue 5855): arithmetic and review fixes."""

from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
DOC = ROOT / "docs/research/ai-compute-infrastructure/aic-14-cfd-catalogue-rack-to-site.md"
RECORDS = DOC.with_suffix(".records.yaml")
SOURCES = DOC.with_suffix(".sources.yaml")
MATRIX = ROOT / "docs/domains/cfd/cfd-programme-2026-12-cases.yaml"
SIGMA = 5.67e-8  # W/(m2 K4), as used in S12


@pytest.fixture(scope="module")
def records():
    return yaml.safe_load(RECORDS.read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def text():
    return DOC.read_text(encoding="utf-8")


def case(records, case_id):
    return next(c for c in records["cases"] if c["id"] == case_id)


def test_run_hours_follow_matrix_rates(records):
    rates = yaml.safe_load(MATRIX.read_text(encoding="utf-8"))["rates_microseconds_per_cell_iteration"]
    for c in records["cases"]:
        if c["kernel"] == "none":
            continue
        for machine, listed in c["run_hours_estimate"].items():
            hours = sum(c["cells_million"]) * c["iterations_or_steps"] * rates[c["kernel"]][machine] / 3600
            assert listed == pytest.approx(hours, abs=0.1), (c["id"], machine)


def test_m3_total_matches_records(records):
    total = sum(c["run_hours_estimate"]["M3"] for c in records["cases"])
    assert total == pytest.approx(278.9, abs=0.1)
    assert round(total) == records["totals"]["run_hours_M3_estimate"]
    assert sum(c["effort_person_days"] for c in records["cases"]) == records["totals"]["effort_person_days_estimate"]
    assert "yard study" in records["totals"]["coverage"]


def test_dc03_cdu_heat_enters_room_air(records):
    """Review point 1: L2A CDUs reject liquid heat to the room air, so the terms add."""
    heat = case(records, "DC-03")["room_air_heat_kW"]
    assert heat["rack_direct_to_air"] + heat["cdu_liquid_to_air"] == pytest.approx(heat["total_to_air"])
    assert heat["total_to_air"] == pytest.approx(129.0)
    assert heat["cdu_liquid_to_air"] == pytest.approx(3 * (8.05 + 8.2 + 8.4 + 8.3 + 8.4))
    assert "predicted" in case(records, "DC-03")["pass_criterion"].lower()


def test_dc01_scores_load_placement_not_uncooled_racks(records):
    """Review point 2."""
    rule = case(records, "DC-01")["pass_criterion"]
    assert "opposing front-of-rack" in rule and "uncooled-rack clusters" not in rule


def test_sw02_scores_measured_locations_not_busbar(records):
    """Review point 3."""
    rule = case(records, "SW-02")["pass_criterion"]
    assert "sensor locations" in rule and "not scored" in rule


def test_en02_cites_piv_lif_study_separately(records, text):
    """Review point 4."""
    ids = {s["id"]: s for s in yaml.safe_load(SOURCES.read_text(encoding="utf-8"))["sources"]}
    assert "10.3390/w12051324" in ids["S35"]["citation"]
    assert "[S35]" in case(records, "EN-02")["pass_criterion"]
    assert "CORMIX and VISJET" not in text and "CORJET" in text


def test_stockton_flow_sources(text):
    """Review point 5: no unsourced 3 000 gal/min; flow traced to the regulator notice."""
    assert "3 000 to 4 500" not in text
    gpm = 6.5e6 / 1440
    assert f"{gpm:,.0f}".replace(",", " ") in text
    flow = 4500 * 3.785411784e-3 / 60
    assert flow * 1000 * 4186 * (4 / 1.8) / 1e6 == pytest.approx(2.64, abs=0.005)


@pytest.mark.parametrize("key,temp,full_area", [("T293_15", 293.15, 1580), ("T300", 300.0, 1413), ("T350", 350.0, 700)])
def test_radiator_area_factor_with_fixed_loads(records, key, temp, full_area):
    """Review point 6: 49 % retained emission does not simply double the area."""
    block = case(records, "SP-01")["retained_emission_0_49"]
    net = 0.49 * 2 * 0.92 * SIGMA * temp**4 - 122.94 - 14.46
    assert block["net_flux_W_m2"][key] == pytest.approx(net, abs=0.01)
    assert block["area_m2_per_MW"][key] == round(1e6 / net)
    assert block["factor_vs_full_view"][key] == pytest.approx(1e6 / net / full_area, abs=0.01)
    assert block["factor_vs_full_view"][key] > 1 / 0.49


def test_summary_counts(text):
    """Review point 7."""
    assert "four of the eleven" in text and "five of the eleven" not in text
    assert "SP-01, is verification only" in text
    assert "Five cases (DC-01, SS-01, FL-01, BT-01, EN-02) add four physics capabilities" in text
    assert "above a few kilowatts per rack" not in text
    assert "areas in AIC-10 double" not in text
