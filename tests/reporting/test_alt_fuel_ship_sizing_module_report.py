# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7115)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_alt_fuel_ship_sizing_module_report.py"
REPORT = ROOT / "docs/reports/modules/alt_fuel_ship_sizing"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("alt_fuel_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=1e-9):
    assert actual == pytest.approx(expected, rel=rel, abs=1e-9)


def itc(v, vc, d, depth, n1, n2):
    """ITC 1969 Annex I Regs 3 and 4 with the provisos."""
    gt = (0.2 + 0.02 * math.log10(v)) * v
    factor = min((4 * d / (3 * depth)) ** 2, 1.0)
    cargo = max((0.2 + 0.02 * math.log10(vc)) * vc * factor, 0.25 * gt)
    if n1 + n2 < 13:
        n1 = n2 = 0
    passengers = 1.25 * (gt + 10000) / 10000 * (n1 + n2 / 10)
    return gt, factor, cargo, passengers, max(cargo + passengers, 0.30 * gt)


def assert_oracle(data):
    cases = data["inputs"]["tonnage_cases"]
    for name, result in data["tonnage"].items():
        gt, factor, cargo, passengers, nt = itc(*cases[name])
        close(result["gross_tonnage"], gt)
        close(result["draught_depth_factor"], factor)
        close(result["cargo_term"], cargo)
        close(result["passenger_term"], passengers)
        close(result["net_tonnage"], nt)
    assert data["tonnage"]["floors"]["cargo_term_floor_applied"] is True
    assert data["tonnage"]["floors"]["nt_floor_applied"] is True
    assert data["tonnage"]["cargo_ship"]["nt_floor_applied"] is False

    aw = data["apparent_wind"]
    close(aw["aws_mps"], math.sqrt(136.0))
    close(aw["awa_deg"], math.degrees(math.atan2(10.0, 6.0)))
    sf = data["sail_forces"]
    frac = (aw["awa_deg"] - 30.0) / 30.0
    cl, cd = 1.2 + 0.4 * frac, 0.2 + 0.1 * frac
    close(sf["cl"], cl)
    close(sf["cd"], cd)
    q = 0.5 * 1.225 * 136.0 * 1000.0
    beta = math.radians(aw["awa_deg"])
    close(sf["thrust_n"], q * cl * math.sin(beta) - q * cd * math.cos(beta))
    side = abs(q * cl * math.cos(beta) + q * cd * math.sin(beta))
    close(sf["side_force_n"], side)
    close(sf["heeling_moment_nm"], 30.0 * side)
    head = data["twa_sweep"][0]
    assert head["twa_deg"] == 0.0
    close(head["aws_mps"], 16.0)
    close(head["thrust_n"], -0.5 * 1.225 * 256.0 * 1000.0 * 0.1)
    assert_fuel_chain_oracle(data["fuel_chain"])
    assert_wind_oracle(data["wind_assist"])


def assert_wind_oracle(wind):
    """Hand check both interpolation axes and the cap before averaging."""
    assert wind["inputs"]["matrix"] == {
        "tws_mps": [5, 10], "twa_deg": [0, 90], "thrust_kn": [[-10, 50], [-20, 100]],
    }
    rose = [[7.5, 300, 0.4], [15, 150, 0.2], [2.5, 90, 0.1], [5, 0, 0.1]]
    assert wind["inputs"]["rose"] == rose
    assert wind["inputs"]["ship_speed_kn"] == 12
    assert wind["inputs"]["propulsive_efficiency"] == 0.70
    assert wind["inputs"]["required_shaft_power_kw"] == wind["required_shaft_power_kw"] == 500
    speed = 12 * 1852 / 3600
    close(wind["ship_speed_mps"], speed)
    close(wind["calm_probability"], 0.2)
    # At 60 degrees interpolate first along each row, then between rows.
    thrust = ((-10 + 60 * 2 / 3) + (-20 + 120 * 2 / 3)) / 2
    signed = [thrust, 100, 50 / 4, -10]
    assert wind["signed_thrust_kn"] == pytest.approx(signed, rel=1e-9)
    savings = [45 * speed / 0.7, 500, 12.5 * speed / 0.7, 0]
    for b, condition, credit, kw in zip(wind["bins"], rose, [45, 100, 12.5, 0], savings, strict=True):
        assert [b["tws_mps"], b["twa_deg"], b["probability"]] == condition
        close(b["thrust_kn"], credit)
        close(b["power_saving_kw"], kw)
    expected = 19.25 * speed / 0.70 + 100
    close(wind["expected_power_saving_kw"], expected)
    close(wind["effective_shaft_power_kw"], 500 - expected)
    close(wind["saving_fraction"], expected / 500)


def test_wind_oracle_detects_cap_applied_after_averaging():
    wind = builder().calculate()["wind_assist"]
    wind["expected_power_saving_kw"] = (19.25 + 20) * (12 * 1852 / 3600) / 0.7
    with pytest.raises(AssertionError):
        assert_wind_oracle(wind)


def assert_fuel_chain_oracle(fc):
    """Energy chain, tank geometry, boil-off and the tank fixed point by hand."""
    rho, lhv, hvap = 70.85, 119.96, 446.0  # constants.py LH2 presets
    assert fc["inputs"]["fuel"]["density_kg_per_m3"] == rho
    assert fc["inputs"]["fuel"]["lhv_mj_per_kg"] == lhv
    assert fc["inputs"]["fuel"]["heat_of_vaporization_kj_per_kg"] == hvap
    close(fc["electrical_power_kw"], 950.0 / 0.95 + 100.0)
    mdot = 1100.0 / 0.5 * 3.6 / lhv
    close(fc["fuel_mass_flow_kg_per_h"], mdot)
    voyage_fuel = mdot * 30.0 * 1.10

    def bog_per_day(mass):
        gross = mass / rho / 0.92
        d = (4.0 * gross / (math.pi * 5.0)) ** (1.0 / 3.0)
        area = math.pi * d * 5.0 * d + math.pi * d**2 / 2.0
        return 5.0 * area * 86400.0 / (hvap * 1000.0), gross, d, area

    for mode, lost_hours in (("consumed", 24.0), ("lost", 54.0)):
        r = fc[mode]
        m = r["required_fuel_mass_kg"]
        bog, gross, d, area = bog_per_day(m)
        close(r["voyage_fuel_kg"], voyage_fuel)
        close(r["gross_tank_volume_m3"], gross)
        close(r["tank"]["diameter_m"], d)
        close(r["tank"]["surface_area_m2"], area)
        close(r["boil_off"]["bog_kg_per_day"], bog)
        close(r["bog_lost_kg"], bog * lost_hours / 24.0)
        close(m, voyage_fuel + bog * lost_hours / 24.0)  # fixed point
        close(r["boil_off"]["bog_rate_percent_per_day"], 100.0 * bog / (rho * gross * 0.92))
        assert [leg["leg_type"] for leg in r["legs"]] == ["sea", "port", "sea"]
        close(r["legs"][0]["fuel_burned_kg"], mdot * 20.0)
        close(r["legs"][1]["bog_lost_kg"], bog)
        assert r["bog_exceeds_consumption"] is False


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["tonnage"]["with_passengers"]["net_tonnage"] *= 1.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_wrong_tank_volume_fails_oracle():
    data = builder().calculate()
    data["fuel_chain"]["lost"]["required_fuel_mass_kg"] *= 1.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text
    assert "269.767 kW" in text and "230.233 kW" in text
    assert "NIST SP 811 (2008), Appendix B.8" in text
    assert "Assumed wind rose" in text and "NOT_EVALUATED (wind assist)" in text


def _lh2_rows():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    return {row.split("</td>")[0].removeprefix("<tr><td>"): row
            for row in text.splitlines() if row.startswith("<tr><td>LH2")}


def test_lh2_values_not_in_their_cited_sources_are_marked_assumed():
    """After-merge read of #8541: 70.85 kg/m3 and 20.28 K are not the cited parahydrogen values.

    Leachman et al. (2009) Table 13 at 101.325 kPa: 70.828 kg/m3, 20.271 K, h_vap 446.06 kJ/kg.
    NBS Monograph 168 section 1.2.15: 70.78 kg/m3, 20.268 K (NBS-55 scale)."""
    rows = _lh2_rows()
    density, nbp = rows["LH2 density"], rows["LH2 NBP (storage temperature)"]
    assert "[A] assumed" in density and "70.828" in density and "70.78" in density
    assert "[A] assumed" in nbp and "20.271" in nbp and "20.268" in nbp
    assert round(70.828, 2) != 70.85 and round(70.78, 2) != 70.85
    assert round(20.271, 2) != 20.28 and round(20.268, 2) != 20.28
    assert abs((70.85 - 70.828) / 70.828 * 100 - 0.031) < 5e-4  # the deviation the row states


def test_lh2_lhv_and_latent_heat_cite_checkable_sources():
    rows = _lh2_rows()
    lhv, hvap = rows["LH2 LHV"], rows["LH2 latent heat"]
    assert "[S]" in lhv and "241.826" in lhv and "2.01588" in lhv and "not confirmed" in lhv
    assert round(241.826 / 2.01588, 4) == 119.9605 and round(241.826 / 2.01588, 2) == 119.96
    assert "Table 13" in hvap and round(446.06 - (-0.00251)) == 446


def assert_trade_study_oracle(ts):
    """Revision C: cube law from 950 kW at 10 kn; curve (8, 500)-(12, 1600)."""
    assert ts["inputs"]["speeds_kn"] == [6.0, 8.0, 10.0, 12.0]
    for got, want in zip(ts["cube_law_kw"], (205.2, 486.4, 950.0, 1641.6), strict=True):
        assert got == pytest.approx(want, rel=1e-9)
    assert ts["curve_kw"] == pytest.approx(500.0 + 1100.0 * 2.0 / 4.0, rel=1e-12)
    assert ts["f8_zero_iterations"].startswith("ValueError: max_iterations")
    assert ts["f9_zero_reference_speed"].startswith("ValueError: reference_speed_kn")
    assert ts["f10_wind_only_saving_percent"] is None


def test_trade_study_matches_hand_calculation():
    assert_trade_study_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["trade_study"])
    assert_trade_study_oracle(builder().calculate()["trade_study"])


def test_wrong_trade_study_value_fails_oracle():
    data = builder().calculate()["trade_study"]
    data["cube_law_kw"][3] = 950.0 * 1.2  # linear, not the cube law
    with pytest.raises(AssertionError):
        assert_trade_study_oracle(data)


# Revision G: the constants re-read from the NIST Chemistry WebBook (SRD 69).
# Fluid values: "Thermophysical Properties of Fluid Systems", isobaric data at
# 0.101325 MPa, default reference state; enthalpy of vaporization is the vapour
# minus the liquid enthalpy at the saturation point. Formation and combustion
# enthalpies: the gas and liquid thermochemistry pages (CODATA, Cox et al. 1984;
# methanol combustion, Chao and Rossini 1965). Molar masses from the same pages.
H2O_VAP_KJ_PER_MOL = 285.830 - 241.826
NIST_CONSTANTS = {
    "LH2_DENSITY_KG_PER_M3": 70.8281,
    "LH2_HEAT_OF_VAPORIZATION_KJ_PER_KG": 446.065,
    "LH2_NBP_K": 20.2713,
    "H2_LOWER_HEATING_VALUE_MJ_PER_KG": 241.826 / 2.01588,
    "NH3_LIQUID_DENSITY_KG_PER_M3": 681.635,
    "NH3_HEAT_OF_VAPORIZATION_KJ_PER_KG": 1564.07 - 194.405,
    "NH3_NBP_K": 239.834,
    "NH3_LOWER_HEATING_VALUE_MJ_PER_KG": (1.5 * 241.826 - 45.94) / 17.0305,
    "METHANOL_DENSITY_KG_PER_M3": 791.012,
    "METHANOL_HEAT_OF_VAPORIZATION_KJ_PER_KG": 1101.07,
    "METHANOL_NBP_K": 337.632,
    "METHANOL_LOWER_HEATING_VALUE_MJ_PER_KG": (725.7 - 2 * H2O_VAP_KJ_PER_MOL) / 32.0419,
}


def assert_constants_oracle(rows):
    from digitalmodel.alt_fuel_ship_sizing import constants

    assert [r["name"] for r in rows] == list(NIST_CONSTANTS)
    for r in rows:
        module, nist = getattr(constants, r["name"]), NIST_CONSTANTS[r["name"]]
        assert r["module_value"] == module, r["name"]
        close(r["nist_value"], nist, rel=1e-6)
        close(r["relative_difference_percent"], 100.0 * (module - nist) / nist, rel=1e-6)
        assert abs(r["relative_difference_percent"]) < 0.1, r["name"]
        assert r["locator"], r["name"]


def test_constants_review_matches_nist_reread():
    assert_constants_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["constants_review"])
    assert_constants_oracle(builder().calculate()["constants_review"])


def test_stated_constants_bound_matches_largest_difference():
    rows = builder().calculate()["constants_review"]
    worst = max(rows, key=lambda r: abs(r["relative_difference_percent"]))
    assert worst["name"] == "METHANOL_HEAT_OF_VAPORIZATION_KJ_PER_KG"
    close(worst["relative_difference_percent"], 100.0 * (1100.0 - 1101.07) / 1101.07, rel=1e-6)
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "0.06 %" not in page and "within 0.1 %" in page
    assert f"{worst['relative_difference_percent']:+.3f} %" in page


def test_wrong_constant_fails_oracle():
    rows = builder().calculate()["constants_review"]
    rows[4]["module_value"] = 610.0  # pressurised ambient NH3, not the NBP liquid
    with pytest.raises(AssertionError):
        assert_constants_oracle(rows)


def assert_workflow_oracle(wf):
    """Revision H: 200 nm at 10 kn, 950 kW shaft, 100 kW hotel, eta 0.95 and
    0.5, LHV 119.96 MJ/kg, 10 % margin, one sea leg, consumed BOG, 6 per kg."""
    mdot = (950.0 / 0.95 + 100.0) / 0.5 * 3.6 / 119.96
    mass = mdot * 200.0 / 10.0 * 1.10
    s = wf["summary"]
    close(s["endurance_hours"], 20.0)
    close(s["voyage_fuel_kg"], mass)
    assert s["bog_lost_kg"] == 0.0
    close(s["required_fuel_mass_kg"], mass)
    close(wf["direct_required_fuel_mass_kg"], mass)
    close(s["gross_tank_volume_m3"], wf["direct_gross_tank_volume_m3"])
    close(s["fuel_cost"], 6.0 * mass)
    assert wf["f14_nan_text_price"].startswith("ValueError")
    assert wf["f14_negative_price"].startswith("ValueError")
    assert wf["f15_list_economics"] == "ValueError: alt_fuel_ship_sizing economics must be a mapping"


def test_workflow_matches_hand_calculation():
    assert_workflow_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["workflow"])
    assert_workflow_oracle(builder().calculate()["workflow"])


def test_wrong_workflow_cost_fails_oracle():
    wf = builder().calculate()["workflow"]
    wf["summary"]["fuel_cost"] *= 1.001
    with pytest.raises(AssertionError):
        assert_workflow_oracle(wf)


def test_f5_side_force_is_signed_to_windward():
    """Revision I: CL -1.0, CD 0.1, q A = 6125 N at 60 deg gives Y < 0 (F5)."""
    f5 = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["f5_side_sign"]
    y = -6125.0 * 0.5 + 612.5 * math.sqrt(3.0) / 2.0
    close(f5["side_force_n"], y)
    close(f5["heeling_moment_nm"], 30.0 * y)
    close(f5["thrust_n"], -6125.0 * math.sqrt(3.0) / 2.0 - 612.5 * 0.5)
