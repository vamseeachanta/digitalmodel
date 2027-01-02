# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the economics
module report (#8241). Expected values are the closed forms H1 to H19 of the
report, section 5, never builder output."""

import hashlib
import importlib.util
import json
from math import pi
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_economics_module_report.py"
REPORT = ROOT / "docs/reports/modules/economics"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("economics_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=0)


def assert_oracle(data):
    b, c = data["base"], data["capex"]
    # H1: area 0.09 pi m^2 over 24 m at 1000 kg/m^3; 2 USD/kg.
    close(b["steel_mass_kg"], 2160 * pi)
    close(b["steel_cost"], 4320 * pi)
    # H2: coating 24 pi m^2 at 3 USD/m^2; two 12 m sections, one weld.
    close(b["coating_area_m2"], 24 * pi)
    close(b["coating_cost"], 72 * pi)
    assert b["weld_count"] == 1 and b["weld_ndt_cost"] == 100.0
    close(b["total_cost"], 4392 * pi + 100)
    close(b["cost_per_m"], 183 * pi + 100 / 24)
    # H3: every category priced.
    bd = c["breakdown"]
    close(bd["concrete_coating"], 26.4 * pi)
    assert c["lay_days"] == 2.0
    assert bd["installation"] == 2500.0
    close(bd["survey"], 74.0)
    assert bd["shore_approach"] == 700.0 and bd["tie_in_commissioning"] == 600.0
    close(c["total_cost"], 4418.4 * pi + 3974)
    close(c["cost_per_km"], (4418.4 * pi + 3974) / 0.024)
    assert set(c["category_status"].values()) == {"EVALUATED"}
    # H4: mass = pi t (1 - t) 24 000; total = 2 mass + 72 pi + 100.
    assert [r["wall_thickness_m"] for r in data["sweep"]] == [0.025, 0.05, 0.1, 0.2]
    for r in data["sweep"]:
        t = r["wall_thickness_m"]
        close(r["steel_mass_kg"], pi * t * (1 - t) * 24000)
        close(r["total_cost"], 2 * pi * t * (1 - t) * 24000 + 72 * pi + 100)
    assert_lng_oracle(data["lng"])
    assert_export_oracle(data["export"])
    assert_ppa_oracle(data["ppa"])
    assert_tech_oracle(data["tech"])
    assert_queue_oracle(data["queue"])


def assert_queue_oracle(case):
    a, b, every, f10 = case["at_100_mw"], case["at_150_mw"], case["all_types"], case["f10"]
    # H17. Solar in SY: records 1 to 5; withdrawn 3 and 5, operational 4.
    assert (a["matched_entries"], a["active_entries"], a["withdrawn_entries"]) == (5, 2, 2)
    close(a["active_mw"], 200.0 + 50.0)
    close(a["withdrawal_share_of_exited"], 2 / 3)
    close(a["withdrawal_share_of_matched"], 2 / 5)
    # 2021 and 2019 are not leap years; 1 Jan to 2 Jul 2019 is 182 days.
    assert a["study_durations_days"] == [365, 365, 365 + 182]
    assert a["median_study_duration_days"] == 365
    assert "median study duration rests on 3 entries" in a["warnings"]
    # H18. All active types in SY: 200 + 50 + 120; headroom 500.
    close(a["active_mw_any_type"], 370.0)
    close(a["remaining_headroom_mw"], 130.0)
    assert a["headroom_flag"] == "within headroom"
    assert b["headroom_flag"] == "exceeds headroom"
    assert every["matched_entries"] == 6
    close(every["active_mw"], 370.0)
    close(every["withdrawal_share_of_exited"], 2 / 3)
    # H19 (F10). County Twin in SY and ZZ is two places: no headroom.
    assert f10["remaining_headroom_mw"] is None
    assert f10["headroom_flag"] == "not established: county name in more than one state"
    assert a["queue_basis"] == "not established"


def assert_tech_oracle(case):
    s = case["screen"]
    c = s["components_usd_per_mwh"]
    # H15. Zero rate: CRF = 1 / 20; E = 8760 x 0.5 / 1000 = 4.38; fuel 7.5 x 4.
    close(s["capital_recovery_factor"], 1 / 20)
    close(s["annual_energy_mwh_per_kw"], 4.38)
    close(case["fuel_usd_per_mwh"], 30.0)
    close(c["capital"], 60.0 / 4.38)
    close(c["fixed_om"], 27.6 / 4.38)
    close(c["capital"] + c["fixed_om"], 20.0)
    close(s["lcoe_usd_per_mwh"], 53.0)
    # H16. CF 0.25 and 1.0: 87.6 / 2.19 + 33 and 87.6 / 8.76 + 33; WACC 10 % over 20 years.
    cf = [r["lcoe_usd_per_mwh"] for r in s["sensitivity"]["capacity_factor"]]
    close(cf[0], 73.0)
    close(cf[1], 53.0)
    close(cf[2], 43.0)
    g = 1.1 ** 20
    crf = 0.1 * g / (g - 1)
    rates = [r["lcoe_usd_per_mwh"] for r in s["sensitivity"]["wacc"]]
    close(rates[0], 53.0)
    close(rates[1], 53.0)
    close(rates[2], (1200 * crf + 27.6) / 4.38 + 33.0)
    close(s["lcoe_band_usd_per_mwh"]["low"], 43.0)
    close(s["lcoe_band_usd_per_mwh"]["high"], 73.0)
    assert s["cost_basis"] == "not established" and s["trl"] == 6


def assert_ppa_oracle(case):
    s = case["screen"]
    # H12. Prices 40 and 44 at 1 / 1.1 and 1 / 1.21: L = 88 / 2.1; flat grid 50.
    close(s["levelised_contract_usd_per_mwh"], 88 / 2.1)
    close(s["levelised_grid_usd_per_mwh"], 50.0)
    close(s["premium_over_grid_usd_per_mwh"], 88 / 2.1 - 50.0)
    close(case["zero_rate_usd_per_mwh"], 42.0)
    # H13. min(load, supply) by hour = 0, 5, 10, 10 of 40 MWh; 25 x 0.4 t CO2e.
    close(s["load_mwh"], 40.0)
    close(s["matched_mwh"], 25.0)
    close(s["match_pct"], 62.5)
    close(s["avoided_tco2e"], 10.0)
    assert s["price_basis"] == s["emission_basis"] == "not established"
    # H14 (F9). Geometric series, q = 1.5 / 1.6, d = 1 / 1.6, N = 2000: 40 x 16 / (8 / 3).
    assert case["long_term"]["usd_per_mwh"] == pytest.approx(240.0, rel=1e-9)


def assert_export_oracle(case):
    # H8. 1.6 million tonnes at 50 MMBtu/t, three quarters contracted.
    close(case["annual_mmbtu"], 80e6)
    close(case["contracted_mmbtu_per_year"], 60e6)
    close(case["operating_cost"]["fuel_usd_per_mmbtu"], 1)
    close(case["operating_cost"]["total_usd_per_mmbtu"], 1.375)
    close(case["operating_cost"]["fixed_usd_per_year"], 30e6)
    # H9. One day loses 1% of 2 million MMBtu. Cross-check by cargo value.
    route, = case["routes"]
    close(case["cargoes_per_year"], 40)
    close(case["cargo_loaded_mmbtu"], 2e6)
    close(route["delivered_mmbtu"], 1.98e6)
    close(route["fob_usd_per_mmbtu"], 7)
    close(route["shipping_usd_per_mmbtu"], 396000 / 1.98e6)
    close(route["delivered_cost_usd_per_mmbtu"], 7.2)
    close(route["margin_usd_per_mmbtu"], -0.1)
    close(route["destination_value_usd"] - route["fob_value_usd"] - 256000, -198000)
    close(case["sales"]["annual_sales_usd"], 560e6)
    close(case["sales"]["capex_over_annual_sales_years"], 144 / 560)
    # H10. A = 0.8 + 0.64. The lower fee recovers only 129.6 million USD.
    close(case["breakeven"]["simple_fee_usd_per_mmbtu"], 102 / 60)
    close(case["breakeven"]["discounted_fee_usd_per_mmbtu"], 130 / 60)
    base, low = case["payback"]
    close(base["annual_cash_usd"], 120e6)
    close(base["simple_years"], 1.2)
    close(base["discounted_years"], 1 + 48 / 76.8)
    assert base["cumulative_cash_usd_bn"] == [-0.144, -0.024, 0.096]
    close(low["annual_cash_usd"], 90e6)
    close(low["simple_years"], 1.6)
    assert low["discounted_years"] == "NO_RECOVERY_IN_TERM"
    # [P] NumPy Financial v1.0.0, pmt, Examples (payment magnitude).
    close(case["payment_check_usd_per_period"], 1854.0247200054619)


def test_false_recovery_fails_export_oracle():
    case = builder().calculate_export()
    case["payback"][1]["discounted_years"] = 1.6
    with pytest.raises(AssertionError):
        assert_export_oracle(case)


def lng_close(actual, expected):
    # The fit is exact in real arithmetic; least squares leaves rounding only.
    assert actual == pytest.approx(expected, rel=1e-9, abs=0)


def assert_lng_oracle(g):
    # H5: the chosen coefficients come back from the exact synthetic class.
    assert g["n"] == 10 and g["max_abs_residual_below_1e-9"] is True
    lng_close(g["base_usd_per_tpa"], 1000.0)
    for name, value in {"brownfield": 0.75, "floating": 1.25, "integrated_upstream": 1.5,
                        "scope_unknown": 0.9, "australia": 2.0, "other_region": 1.6}.items():
        lng_close(g["multipliers"][name], value)
    lng_close(g["scale_exponent"], 0.75)
    assert g["excluded"] == {
        "x01": "EPC contract only, not comparable with plant cost",
        "x02": "no USD cost at FID",
        "x03": "development type not stated",
    }
    # H6: 1000 USD/tpa x 10 mtpa; 20 mtpa at 2 ** -0.25.
    lng_close(g["typical"]["total_usd_bn"], 10.0)
    lng_close(g["four_trains"]["usd_per_tpa"], 1000 * 2 ** -0.25)
    lng_close(g["four_trains"]["total_usd_bn"], 20 * 2 ** -0.25)
    # H7: growth 0, 10, 20, 30, 40 %; linear quantiles.
    o = g["overrun"]
    assert o["n"] == 5
    for k, v in {"P10": 4.0, "P50": 20.0, "P80": 32.0, "P90": 36.0}.items():
        close(o["quantiles"][k], v)
    close(o["mean_pct"], 20.0)
    close(o["share_over_budget"], 0.8)
    for k, v in {"P10": 10.4, "P50": 12.0, "P80": 13.2, "P90": 13.6}.items():
        lng_close(g["at_completion_usd_bn"][k], v)


def test_rendered_hand_values():
    assert f"{2160 * pi:,.3f}" == "6,785.840"
    assert f"{4418.4 * pi + 3974:,.3f}" == "17,854.813"
    assert f"{20 * 2 ** -0.25:,.3f}" == "16.818"
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "6,785.840 kg" in text and "17,854.813 USD" in text
    assert "10.000 USD bn" in text and "16.818" in text


def test_missing_county_in_queue_method():
    from digitalmodel.economics.interconnection_queue_screen import interconnection_queue_screen

    report = builder()
    north, south = report.QUEUE_ENTRIES[:2]
    case = dict(report.QUEUE_CASE, mw_requested=100, queue_entries=[north, dict(south, county=None)])
    state = interconnection_queue_screen(**case)
    county = interconnection_queue_screen(**dict(case, state_or_county="North"))
    assert state["remaining_headroom_mw"] == 250  # 500 - 200 - 50
    assert county["remaining_headroom_mw"] is None
    assert county["headroom_flag"] == "not established: missing county for an active request"
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "For a county selection, an active request in the same ISO and state with no county" in text
    assert "Statewide totals include these requests" in text


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["capex"]["breakdown"]["installation"] = 2000.0
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_wrong_ppa_value_fails_oracle():
    data = builder().calculate()
    data["ppa"]["screen"]["match_pct"] = 100.0 * 30 / 40  # summed supply, not hourly min
    with pytest.raises(AssertionError):
        assert_ppa_oracle(data["ppa"])


def test_wrong_tech_value_fails_oracle():
    data = builder().calculate()
    data["tech"]["screen"]["lcoe_usd_per_mwh"] = 23.0  # capital over E without fuel and variable O&M
    with pytest.raises(AssertionError):
        assert_tech_oracle(data["tech"])


def test_wrong_queue_value_fails_oracle():
    data = builder().calculate()
    data["queue"]["at_100_mw"]["remaining_headroom_mw"] = 250.0  # solar only, not all types
    with pytest.raises(AssertionError):
        assert_queue_oracle(data["queue"])


def test_wrong_lng_value_fails_oracle():
    data = builder().calculate()
    data["lng"]["scale_exponent"] = 0.8
    with pytest.raises(AssertionError):
        assert_lng_oracle(data["lng"])


def test_unescalated_fit_fails_lng_oracle(monkeypatch):
    """Row s02 is stored below its 2026 cost; skipping escalation moves m."""
    from digitalmodel.economics import lng_terminal_cost as lc

    fit = lc.fit_unit_cost_model
    monkeypatch.setattr(lc, "fit_unit_cost_model", lambda p, **k: fit(p, escalate=False))
    with pytest.raises(AssertionError):
        assert_lng_oracle(builder().calculate_lng())


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    assert {p.name for p in REPORT.iterdir()} == set(ARTIFACTS)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    assert set(manifest["artifacts"]) == set(ARTIFACTS) - {"manifest.json"}
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text
    assert "Revision C" in text and "NO_RECOVERY_IN_TERM" in text
    assert "margin of -0.100 USD/MMBtu" in text and "1.625 years" in text
    assert "NumPy Financial v1.0.0" in text
    assert json.loads((REPORT / "changes.json").read_text())[-1]["revision"] == "J"
    assert "[H11]" in text and "742.196 to 1347.354 USD/tpa" in text
    assert "[H14]" in text and "<b>F9, fixed.</b>" in text and "41.905 USD/MWh" in text
    assert "<b>F3, fixed.</b>" in text and "<b>F3, open.</b>" not in text
    assert "<b>F4, fixed in revision H.</b>" in text and "<b>F4, open.</b>" not in text
    assert "π × 0.1 × 1.11 × 24 = 8.369 m³" in text and "8.294 m³" in text
    assert "[H19]" in text and "<b>F10, revisions I and J.</b>" in text


def test_report_names_every_package_module():
    words = {1: "one", 2: "two", 3: "three", 4: "four", 5: "five", 6: "six", 7: "seven", 8: "eight"}
    modules = sorted(p.stem for p in (ROOT / "src/digitalmodel/economics").glob("*.py") if p.stem != "__init__")
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert f"holds {words[len(modules)]} modules" in text
    # Revisions A, B, C, F, G and I review six of the seven modules.
    assert "Revision I reviews <code>interconnection_queue_screen</code>" in text
    assert "<code>public_rate_basis</code> is under issue #3962 and is not reviewed here." in text
    assert "the other module of the package" in text
    assert "Every module of the package is reviewed here." not in text
    for name in modules:
        assert f"<code>{name}</code>" in text, name


def test_module_list_drift_refuses_build(tmp_path, monkeypatch):
    module = builder()
    monkeypatch.delitem(module.MODULE_SCOPE, "interconnection_queue_screen")
    with pytest.raises(ValueError, match="drifted"):
        module.build(tmp_path)
    assert not any(tmp_path.iterdir())


def test_lng_prediction_interval_matches_the_hand_calculation():
    """Revision E (H11): 2 dof, s^2 = 0.02, variance 0.025, t = 0.8 / sqrt(0.18)."""
    import math

    li = builder().calculate_lng_interval()
    assert (li["n"], li["p"]) == (10, 8)
    assert li["residual_variance"] == pytest.approx(0.02, rel=1e-12)
    for pid, e in {"b1": 0.1, "b2": -0.1, "b3": 0.1, "b4": -0.1}.items():
        assert li["residuals"][pid] == pytest.approx(e, abs=1e-12)
    half = 0.8 / math.sqrt(0.18) * math.sqrt(0.025)
    assert half == pytest.approx(0.298142, abs=1e-6)
    assert li["usd_per_tpa"] == pytest.approx(1000.0, rel=1e-12)
    assert li["low_usd_per_tpa"] == pytest.approx(1000.0 * math.exp(-half), rel=1e-9)  # 742.196
    assert li["high_usd_per_tpa"] == pytest.approx(1000.0 * math.exp(half), rel=1e-9)  # 1347.354
