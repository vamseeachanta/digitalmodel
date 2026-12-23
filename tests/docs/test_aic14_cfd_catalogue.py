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


def unrounded_m3(c, rates):
    if c["kernel"] == "none":
        return c["run_hours_estimate"]["M3"]
    return sum(c["cells_million"]) * c["iterations_or_steps"] * rates[c["kernel"]]["M3"] / 3600


def test_m3_total_matches_records(records, text):
    rates = yaml.safe_load(MATRIX.read_text(encoding="utf-8"))["rates_microseconds_per_cell_iteration"]
    displayed = sum(c["run_hours_estimate"]["M3"] for c in records["cases"])
    exact = sum(unrounded_m3(c, rates) for c in records["cases"])
    assert displayed == pytest.approx(289.5, abs=0.01)
    assert exact == pytest.approx(289.47, abs=0.005)
    assert round(exact) == records["totals"]["run_hours_M3_estimate"]
    assert "289.47 h" in text and "289.5 h" in text and "278.87" not in text
    assert "262.5 h" in records["totals"]["coverage"] and "262.5 h" in text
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


def test_dc01_trend_is_a_cfd_comparison_not_measured_data(records):
    """Round 3 point 1: scenario B of S1 is simulated; only scenario C matches the field measurements."""
    c = case(records, "DC-01")
    assert c["measured_data"] is None
    assert "simulated" in c["pass_criterion"] and "not measured data" in c["pass_criterion"]


def test_sw02_scores_measured_locations_not_busbar(records):
    """Round 1 point 3."""
    rule = case(records, "SW-02")["pass_criterion"]
    assert "sensor location" in rule and "not scored" in rule


def test_sw02_is_transient_with_timed_current(records):
    """Round 2 point 1: a steady solver has no elapsed time, so timed traces need a transient run."""
    c = case(records, "SW-02")
    assert "Simple" not in c["solver"] and c["kernel"].startswith("transient")
    assert c["iterations_or_steps"] * c["time_step_s"] == pytest.approx(7200)  # about 2 h of heating [S3]
    assert "t = 0" in c["solver"] and "min after switch-on" in c["pass_criterion"]
    assert "tied to a named sensor" in c["pass_criterion"]


def test_cl01_rise_checks_do_not_claim_steady_validation(records):
    """Round 2 point 2: a 10 K offset leaves every table residual and the rise unchanged."""
    rho, cp = 1020.0, 3900.0
    flow = 8 / 60000 * rho
    for offset in (0.0, 10.0):
        t_in, t_out = 40.0 + offset, 55.2 + offset
        assert flow * cp * (t_out - t_in) / 1000 == pytest.approx(8.06208, abs=1e-5)
        assert (45.2 + offset) - (40.0 + offset) == pytest.approx(5.2)
    c = case(records, "CL-01")
    assert "validated steady" not in c["status_expected"]
    assert "table verification" in c["status_expected"].lower()
    assert "Table verification, not validation" in c["pass_criterion"]


S2_TABLE3 = [  # (T_in, T_out degC, Q L/min, q kW), S2 Table 3: both CRAHs on, then one CRAH on
    (40.0, 55.2, 7.9, 8.05), (40.1, 55.5, 8.0, 8.2), (40.0, 55.5, 8.1, 8.4), (40.2, 55.3, 8.25, 8.3),
    (40.3, 55.6, 8.25, 8.4), (45.4, 60.4, 7.86, 7.9), (45.3, 60.3, 8.09, 8.1), (45.6, 60.0, 8.2, 7.9),
    (45.3, 60.2, 8.2, 8.2), (45.0, 60.1, 8.2, 8.3),
]


def test_cl01_table_closure_uses_all_ten_rows(text):
    """Round 4 note: the closure bound is the maximum over all ten S2 Table 3 rows, not one row."""
    residuals = [
        abs(q / 60000 * 1020 * 3900 * (t_out - t_in) / 1000 - kw) / kw * 100
        for t_in, t_out, q, kw in S2_TABLE3
    ]
    assert len(residuals) == 10
    assert max(residuals) == pytest.approx(1.213, abs=0.001)
    assert "close within 1.2 %" not in text
    assert "largest 1.21 %" in text


def test_cl01_both_crah_rise_range_derived_from_table(text):
    """Round 5 point 1: the stated both-CRAH rise range is derived from the five S2 Table 3 rows."""
    both = S2_TABLE3[:5]
    rises = [round(t_out - t_in, 1) for t_in, t_out, _, _ in both]
    assert rises == [15.2, 15.4, 15.5, 15.1, 15.3]
    flows = [q for _, _, q, _ in both]
    kws = [kw for _, _, _, kw in both]
    stated = (
        f"carried {min(kws):.2f} to {max(kws):.1f} kW each at {min(flows):.1f} to {max(flows):.2f} L/min"
        f" and temperature rises of {min(rises):.1f} to {max(rises):.1f} K"
    )
    assert stated in text
    assert "15.0 to 15.3 K" not in text


def test_en02_cites_piv_lif_study_separately(records, text):
    """Round 1 point 4, with the S35 NRMSE definition."""
    ids = {s["id"]: s for s in yaml.safe_load(SOURCES.read_text(encoding="utf-8"))["sources"]}
    assert "10.3390/w12051324" in ids["S35"]["citation"]
    assert "[S35]" in case(records, "EN-02")["pass_criterion"]
    assert "CORMIX and VISJET" not in text and "CORJET" in text
    assert "NRMSE" in case(records, "EN-02")["pass_criterion"] and "4.62 %" in text and "12.03 %" in text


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


def test_summary_counts(records, text):
    """Round 1 point 7, round 2 point 3, round 3 point 1: the measured-data count follows the stated rule."""
    assert "partial" in records["totals"]["measured_data_rule"] and "reused" in records["totals"]["measured_data_rule"]
    assert "simulated" in records["totals"]["measured_data_rule"]
    measured = [c["id"] for c in records["cases"] if c["measured_data"]]
    assert measured == ["DC-03", "CL-01", "SW-02", "EN-01", "EN-02", "BT-01"]
    data_sets = {s for c in records["cases"] if c["measured_data"] for s in c["measured_data"]["sources"]}
    assert data_sets == {"S2", "S3", "S4", "S15", "S35"}
    assert case(records, "SP-01")["measured_data"] is None
    assert "six of the eleven cases have measured data, from five data sets" in text
    assert "seven of the eleven" not in text and "four of the eleven" not in text
    assert "SP-01, which is verification only" in text
    assert "Five cases (DC-01, SS-01, FL-01, BT-01, EN-02) add four physics capabilities" in text
    assert "above a few kilowatts per rack" not in text
    assert "areas in AIC-10 double" not in text
