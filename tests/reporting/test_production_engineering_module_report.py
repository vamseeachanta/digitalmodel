# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7109)."""

import datetime
import hashlib
import importlib.util
import json
import math
import re
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_production_engineering_module_report.py"
REPORT = ROOT / "docs/reports/modules/production_engineering"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("production_engineering_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=1e-12):
    assert actual == pytest.approx(expected, rel=rel, abs=1e-12)


@pytest.fixture(scope="module")
def results():
    return json.loads((REPORT / "results.json").read_text(encoding="utf-8"))


def composite_hand(pwf, pr=3000.0, pb=2000.0, pi=1.0):
    q_b = pi * (pr - pb)
    if pwf >= pb:
        return max(0.0, pi * (pr - pwf))
    s = pwf / pb
    return q_b + pi * pb / 1.8 * (1.0 - 0.2 * s - 0.8 * s * s)


def traverse_hand(q, watercut, gor, depth=5000.0, d_in=2.441, eps_in=0.0006,
                  api=35.0, gg=0.65, t_f=150.0, whp=200.0):
    """Revision C: the documented single-pass traverse, written out independently."""
    rho_l = 141.5 / (131.5 + api) * 62.4 * (1 - watercut) + 62.4 * watercut
    p_avg = whp + rho_l * depth / 144.0 / 2.0
    t_r = t_f + 459.67
    q_l = q * 5.615 / 86400.0  # ft3/s
    q_g = q * (1 - watercut) * gor * (14.7 / p_avg) * (t_r / 519.67) * 0.85 / 86400.0
    lam = q_l / (q_l + q_g) if q_l + q_g > 0 else 1.0
    h_l = lam ** 0.85 if lam > 0 else 1.0
    rho_g = p_avg * gg * 28.97 / (0.85 * 10.73 * t_r)
    rho_m = rho_l * h_l + rho_g * (1 - h_l)
    d = d_in / 12.0
    v = (q_l + q_g) / (math.pi * d * d / 4.0)
    friction = 0.0
    if v > 0:
        re = rho_m * v * d / (2.0 * 6.72e-4)
        if re < 2100:
            f = 64.0 / re
        else:
            a = (-2.457 * math.log((7.0 / re) ** 0.9 + 0.27 * eps_in / d_in)) ** 16
            b = (37530.0 / re) ** 16
            f = 8.0 * ((8.0 / re) ** 12 + (a + b) ** -1.5) ** (1.0 / 12.0)
        friction = f * rho_m * v * v * depth / (2.0 * 32.174 * d * 144.0)
    return whp + rho_m * depth / 144.0 + friction


def vogel_pwf_hand(q, pr=3000.0, qmax=2000.0):
    x = max(0.0, 1.0 - q / qmax)
    return pr * (-0.2 + math.sqrt(0.04 + 3.2 * x)) / 1.6


def test_vlp_and_nodal_match_hand_traverse(results):
    """Revision C: vlp_correlations and nodal_solver worked by hand (#7109)."""
    v = results["vlp"]
    # Water column only: 200 + 62.4 x 5000 / 144 = 2366.667 psia plus friction.
    close(v["water_static_psi"], 200.0 + 62.4 * 5000.0 / 144.0)
    close(v["water_pwf_psi"], traverse_hand(1000.0, 1.0, 0.0))
    assert 2366.667 < v["water_pwf_psi"] < 2400.0
    close(v["gas_pwf_psi"], traverse_hand(1000.0, 0.0, 500.0))
    assert v["gas_pwf_psi"] < traverse_hand(1000.0, 0.0, 0.0)  # gas lightens the column
    assert v["aliases_equal"] is True
    for row in v["curve"]:
        close(row["pwf_psi"], traverse_hand(row["q_bwpd"], 1.0, 0.0))
    # Numerical crossing of a prescribed Vogel curve and assumed gas-free outflow.
    lo, hi = 0.1, 2000.0
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if vogel_pwf_hand(mid) > traverse_hand(mid, 0.0, 0.0):
            lo = mid
        else:
            hi = mid
    n = v["nodal"]
    assert n["q_bopd"] == pytest.approx(lo, abs=1e-8)
    close(n["pwf_psi"], traverse_hand(n["q_bopd"], 0.0, 0.0))
    assert (n["confidence"], n["q_uncertainty_fraction"]) == ("Amber", 0.15)
    close(n["q_low_bopd"], n["q_bopd"] * 0.85)
    assert v["nodal_green"]["confidence"] == "Green"


def test_wrong_vlp_value_fails_oracle(results):
    bad = json.loads(json.dumps(results))
    bad["vlp"]["water_pwf_psi"] *= 1.0001
    with pytest.raises(AssertionError):
        test_vlp_and_nodal_match_hand_traverse(bad)


def test_worked_example_matches_hand_arithmetic(results):
    w = results["worked"]
    assert w["linear_q_bopd"] == 2000.0
    assert w["composite_q_at_pb_bopd"] == 1000.0
    close(w["composite_q_bopd"], 1000.0 + 2000.0 / 1.8 * 0.7)
    close(w["composite_aof_bopd"], 1000.0 + 2000.0 / 1.8)
    s = (-0.2 + math.sqrt(0.04 + 4 * 0.8 * 0.55)) / 1.6
    assert w["composite_pwf_at_rate_psi"] == pytest.approx(2000.0 * s, abs=0.1)
    close(w["fetkovich_q_bopd"], 1e-3 * 8.0e6 ** 0.8)
    close(w["fetkovich_pwf_round_trip_psi"], 1000.0, rel=1e-9)
    close(w["vogel_qmax_bopd"], 800.0 / (0.4 * 1.48))
    close(w["vogel_q_bopd"], 800.0 / 0.592 * 0.868)
    r = (-0.2 + math.sqrt(0.04 + 4 * 0.8 * 0.26)) / 1.6
    close(w["vogel_pwf_at_rate_psi"], 2000.0 * r)


def test_sweep_rows_follow_the_closed_forms(results):
    for row in results["sweep"]:
        p = row["pwf_psi"]
        close(row["linear_bopd"], max(0.0, 3000.0 - p))
        close(row["composite_bopd"], composite_hand(p))
        close(row["fetkovich_bopd"], 1e-3 * max(0.0, 9.0e6 - p * p) ** 0.8)


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_digests_bind_sources_and_artifacts():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name


def test_report_has_ten_sections_and_change_panel():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for n in range(1, 11):
        assert f'id="s{n}"' in page
    assert 'id="changes-panel"' in page
    assert "Revision history" in page


def assert_esp_oracle(esp):
    """Revision B, esp_pump_hydraulics: TDH, stages and brake power by hand."""
    q = 100.0 / 86400.0  # m3/s
    hf = 10.67 * 1200.0 * q**1.852 / (120.0**1.852 * 0.062**4.87)
    discharge = 1000.0e3 / (1.0 * 1000.0 * 9.81)
    tdh = 1000.0 + hf + discharge
    d = esp["design"]
    close(d["friction_head_m"], hf)
    close(d["discharge_head_m"], discharge)
    close(d["total_dynamic_head_m"], tdh)
    assert d["total_dynamic_head_m"] == pytest.approx(1106.941, abs=5e-4)
    stages = math.ceil(tdh / 6.0)
    assert d["stages_required"] == stages == 185
    close(d["brake_power_hp"], stages * 0.25 * 1.0)
    # Rate 100 m3/d in 80 to 250: utilization max(100/250, 80/100) = 0.8.
    close(d["utilizations"]["rate_within_range"], 0.8)
    close(d["utilizations"]["pump_stages"], stages / 250.0)
    close(d["utilizations"]["motor_power"], stages * 0.25 / 80.0)
    assert (d["screening_status"], d["governing_check"]) == ("pass", "rate_within_range")
    # 50 m3/d is below the 80 m3/d minimum: the rate check fails and governs (fix F8).
    low = esp["below_minimum"]
    close(low["rate_utilization"], 80.0 / 50.0)
    assert (low["screening_status"], low["governing_check"]) == ("fail", "rate_within_range")


def test_esp_worked_example_matches_hand_arithmetic(results):
    assert_esp_oracle(results["esp"])
    assert_esp_oracle(builder().calculate()["esp"])


def test_wrong_esp_value_fails_oracle():
    esp = builder().calculate()["esp"]
    esp["design"]["total_dynamic_head_m"] += 0.01
    with pytest.raises(AssertionError):
        assert_esp_oracle(esp)


def ipr_hand(pr, pb, pwf, multirate=False, solution_gas=True, phase="oil", skin=False):
    """Decision rule of report section 4 (revision D), written from the docstring."""
    if phase != "oil" or skin:
        return None
    if multirate:
        return "fetkovich"
    if pwf >= pb:
        return "linear"
    if not solution_gas:
        return None
    return "composite" if pr > pb else "vogel"


def assert_selector_oracle(sel):
    """Revision D: method_selector decisions, refusals and the F14 regime fix."""
    assert len(sel["ipr"]) == 9
    for row in sel["ipr"]:
        expected = ipr_hand(row["pr_psi"], row["pb_psi"], row["pwf_psi"], row["multirate"],
                            row["solution_gas_drive"], row["phase"], row["significant_skin"])
        assert row["method"] == expected, row["case"]
        assert row["qualification_status"] == "NOT_EVALUATED"
        assert (row["method"] is None) == (row["rationale"] in sel["unsupported_reasons"])
    assert sel["vlp"] == {
        "screening_oil": "simplified_homogeneous", "vertical_oil": None,
        "screening_gas": None, "gas_condensate": None,
    }
    assert sel["ipr_refusals"] == {
        "pwf_above_pr": "Require positive reservoir/bubble pressures and 0 <= Pwf <= Pr",
        "zero_bubble_point": "Require positive reservoir/bubble pressures and 0 <= Pwf <= Pr",
        "negative_pwf": "minimum_pwf_psi must be a finite nonnegative pressure in psi",
        "boolean_pressure": "reservoir_pressure_psi must be a finite pressure in psi",
        "text_flag": "solution_gas_drive must be a boolean",
    }
    # F14, fixed: a list regime raised TypeError (unhashable), not the documented ValueError.
    assert sel["vlp_refusals"] == {"unknown_text": "Unknown VLP regime: annular",
                                   "list": "Unknown VLP regime: ['screening']"}


def test_committed_selector_matches_hand_rule(results):
    assert_selector_oracle(results["selector"])


def test_api_replay_selector_matches_hand_rule():
    assert_selector_oracle(builder().calculate()["selector"])


def test_wrong_selector_value_fails_oracle():
    data = builder().calculate()["selector"]
    data["ipr"][0]["method"] = "vogel"
    with pytest.raises(AssertionError):
        assert_selector_oracle(data)


def test_report_records_revision_d_and_f14():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<b>F14, fixed (revision D).</b>" in page and "<code>method_selector</code>" in page


# Revision E: expected triage outcome per case, from the step order of the
# pre_stimulation_triage docstring (1 Pwf, 2 depletion, 3 mobility, 4 comparability, 5 skin).
PI_EXPECTED = {
    "skin damage": ("skin_damage", 5),
    "no rock and fluid data": ("insufficient_data", 5),
    "water cut 0.10 to 0.30": ("mobility_change", 3),
    "choke 32 to 40": ("not_comparable", 4),
    "PI held, Pr 3000 to 2800": ("depletion", 2),
    "PI held, rate held": ("no_decline", 2),
    "calculated Pwf, error 100 psi": ("pwf_uncertainty", 1),
    "zero rate": ("insufficient_data", 1),
}


def assert_pi_oracle(pi):
    """Revision E: PI band and Darcy/skin chain from the closed forms; triage order; F15."""
    band = pi["band"]
    close(band["pi_stb_d_psi"], 300.0 / 300.0)
    close(band["pi_low_stb_d_psi"], 300.0 / 400.0)
    close(band["pi_high_stb_d_psi"], 300.0 / 200.0)
    close(band["low_change_fraction"], -0.25)
    close(band["high_change_fraction"], 0.5)
    c = pi["chain"]
    x = math.log(1000.0 / 0.25) - 0.75
    j_ideal = 100.0 * 50.0 / (141.2 * 1.0 * 1.2 * x)
    skin = x * (j_ideal / 0.8 - 1.0)
    dp = 141.2 * 800.0 * 1.0 * 1.2 * skin / (100.0 * 50.0)
    close(c["geometry_term"], x)
    close(c["pi_ideal_stb_d_psi"], j_ideal)
    close(c["skin"], skin)
    close(c["dp_skin_psi"], dp)
    close(c["flow_efficiency"], (1000.0 - dp) / 1000.0)
    close(c["pi_ratio_if_skin_removed"], (x + skin) / x)
    # Rounded values quoted in the report summary.
    assert (round(j_ideal, 3), round(skin, 2), round(dp, 1)) == (3.912, 29.34, 795.5)
    assert {r["case"]: (r["cause"], r["step"]) for r in pi["triage"]} == PI_EXPECTED
    skin_row = pi["triage"][0]
    close(skin_row["skin"], skin)
    assert pi["refusals"] == {
        "choke NaN (F15)": "choke_64ths must be finite, got nan",
        "water cut 1.5 (F15)": "water_cut_fraction must be between 0 and 1, got 1.5",
        "GOR -100 scf/STB (F15)": "gor_scf_stb must not be negative, got -100.0",
    }


def test_committed_pi_diagnostics_match_hand_values(results):
    assert_pi_oracle(results["pi"])


def test_api_replay_pi_diagnostics_match_hand_values():
    assert_pi_oracle(builder().calculate()["pi"])


def test_wrong_pi_value_fails_oracle():
    data = builder().calculate()["pi"]
    data["chain"]["skin"] += 0.01
    with pytest.raises(AssertionError):
        assert_pi_oracle(data)


def test_report_records_revision_e_and_f15():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<b>F15, fixed (revision E).</b>" in page and "<code>pi_diagnostics</code>" in page
    assert "either input triggered mobility_change at step 3" in page


def test_triage_table_includes_current_oil_rates(results):
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    table = page.split("Table 4c.")[0].rsplit("<table>", 1)[1]
    assert "<th>Current oil rate (STB/d)</th>" in table
    pi = results["pi"]
    for row in pi["triage"]:
        rate = row["current"].get("q_oil_stb_d", pi["inputs"]["base_test"]["q_oil_stb_d"])
        assert f"<td>{row['case']}</td><td>{rate:g}</td><td>{row['cause']}</td>" in table


# Revision F: test quality credits written from the criteria of section 4,
# independent of the module's constants.
MIN_HOURS = {"flowing": 4.0, "gas_lift": 8.0, "esp": 6.0, "rod_pump": 12.0}


def quality_hand(f):
    points = 25.0 if f["duration_hours"] >= MIN_HOURS[f["well_type"]] else 0.0
    start, end = f.get("rate_start_bopd"), f.get("rate_end_bopd")
    if start is None or end is None:
        points += 15.0
    else:
        variation = abs(end - start) / ((start + end) / 2)
        points += 30.0 if variation <= 0.05 else 15.0 if variation <= 0.10 else 0.0
    static = f.get("static_wellhead_pressure_psi")
    if static is not None:
        drawdown = (static - f["flowing_wellhead_pressure_psi"]) / static
        points += 20.0 if drawdown >= 0.05 else 0.0
    points += 15.0 if f["separator_pressure_psi"] < 0.8 * f["flowing_wellhead_pressure_psi"] else 0.0
    if f["well_type"] != "gas_lift":
        points += 10.0
    else:
        a, b = f["gas_lift_rate_start_mscfd"], f["gas_lift_rate_end_mscfd"]
        points += 10.0 if abs(b - a) / ((a + b) / 2) <= 0.10 else 0.0
    return points


def assert_quality_oracle(quality):
    expected = [(100.0, "Green"), (65.0, "Amber"), (25.0, "Red")]
    assert [(c["score"], c["confidence"]) for c in quality["cases"]] == expected
    for case in quality["cases"]:
        assert case["score"] == quality_hand(case["fields"])
    assert quality["cases"][0]["flags"] == []
    assert quality["cases"][1]["flags"] == ["pressure_drawdown_low"]
    assert set(quality["cases"][2]["flags"]) == {
        "test_duration_short", "rate_unstable", "no_static_pressure",
        "separator_back_pressure_high"}
    assert len(quality["refusals"]) == 4
    assert "static_wellhead_pressure_psi must be positive" in quality["refusals"]["static WHP 0 psi (F16)"]


def test_committed_quality_scores_match_hand_credits(results):
    assert_quality_oracle(results["quality"])


def test_api_replay_quality_scores_match_hand_credits():
    assert_quality_oracle(builder().calculate()["quality"])


def test_wrong_quality_value_fails_oracle():
    data = builder().calculate()["quality"]
    data["cases"][1]["score"] = 70.0
    with pytest.raises(AssertionError):
        assert_quality_oracle(data)


def test_report_records_revision_f_and_f16_f17():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F16, fixed (revision F).</b>", "<b>F17, fixed (revision F).</b>",
                   "<b>F18, open (revision F).</b>", "Table 3d.", "Table 4e.", "Table 4f."):
        assert marker in page


def test_f17_reports_the_separator_pressure_that_earned_full_credit(results):
    fields = results["quality"]["cases"][0]["fields"]
    invalid = dict(fields, static_wellhead_pressure_psi=-100, flowing_wellhead_pressure_psi=50)
    assert quality_hand(invalid) == 85
    assert quality_hand(dict(invalid, separator_pressure_psi=10)) == 100
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("F17: invalid records", "<b>F17, fixed"):
        assert "separator pressure of 10 psi" in page.split(marker)[1].split("gave")[0]
    assert "static WHP -100 psi, FWHP 50 psi, separator 10 psi (F17)" in results["quality"]["refusals"]
    assert "FWHP 50 psi, separator 10 psi (F17)" in page.split("Table 4f.")[0]


# Revision G: nonlinearity flags written from the rules of section 4,
# independent of the module's constants.
def nonlinearity_hand(f):
    flags = []
    if f["duration_hours"] < 2.0 * MIN_HOURS[f["well_type"]]:
        flags.append("transient_flow")
    oil, gas, water = f["oil_rate_bopd"], f["gas_rate_mscfd"], f["water_rate_bwpd"]
    watercut = water / (oil + water)
    if oil > 0 and watercut > 0.30 and 1000.0 * gas / oil < 500.0:
        flags.append("slug_flow_likely")
    if f["well_type"] == "gas_lift":
        a, b = f["gas_lift_rate_start_mscfd"], f["gas_lift_rate_end_mscfd"]
        if abs(b - a) / ((a + b) / 2) > 0.15:
            flags.append("gas_lift_instability")
    if f["separator_pressure_psi"] / 800.0 <= 0.528:
        flags.append("choke_near_critical")
    if watercut >= 0.80:
        flags.append("high_watercut")
    return flags


def assert_nonlinearity_oracle(nl):
    assert [c["flags"] for c in nl["cases"]] == [
        [],
        ["transient_flow", "slug_flow_likely", "gas_lift_instability",
         "choke_near_critical", "high_watercut"],
        ["high_watercut"],
    ]
    for case in nl["cases"]:
        assert case["flags"] == nonlinearity_hand(case["fields"])
    close(nl["cases"][1]["watercut"], 0.9)
    close(nl["cases"][1]["gor_scf_bbl"], 100.0)
    close(nl["cases"][2]["watercut"], 0.8)
    close(nl["cases"][0]["separator_ratio"], 0.625)
    # F20: the isentropic critical ratio for k = 1.4 is 0.5283 (hand value).
    assert nl["ideal_gas_critical_ratio_k1_4"] == pytest.approx(0.52828, abs=5e-6)
    assert len(nl["refusals"]) == 4
    assert "duration_hours" in nl["refusals"]["duration NaN (F19)"]
    assert "flowing_wellhead_pressure_psi must be nonnegative" in nl["refusals"]["flowing WHP -800 psi (F19)"]


def test_committed_nonlinearity_flags_match_hand_rules(results):
    assert_nonlinearity_oracle(results["nonlinearity"])


def test_api_replay_nonlinearity_flags_match_hand_rules():
    assert_nonlinearity_oracle(builder().calculate()["nonlinearity"])


def test_wrong_nonlinearity_value_fails_oracle():
    data = builder().calculate()["nonlinearity"]
    data["cases"][2]["flags"] = []
    with pytest.raises(AssertionError):
        assert_nonlinearity_oracle(data)


def test_report_records_revision_g_and_f19_f21():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F19, fixed (revision G).</b>", "<b>F20, fixed (revision G).</b>",
                   "<b>F21, open (revision G).</b>", "Table 3e.", "Table 4g.", "Table 4h."):
        assert marker in page


# Revision H: model-to-test check written from the rules of section 4,
# independent of the module's constants. The traverse Pwf is the API value
# (revision C works that traverse by hand); the rest is repeated here.
def gigo_hand(case):
    f, options = case["fields"], case["options"]
    model = 1.0 * (3000.0 - case["pwf_psi"])
    test = f["oil_rate_bopd"] + f["water_rate_bwpd"]
    divergence = abs(model - test) / model if model > 0 else 1.0
    causes = []
    if divergence >= 0.20:
        watercut = f["water_rate_bwpd"] / (f["oil_rate_bopd"] + f["water_rate_bwpd"])
        if watercut >= 0.60:
            causes.append("watercut_change")
        if (1000.0 - 200.0) / 1000.0 < 0.03:
            causes.append("reservoir_pressure_wrong")
        gor = 1000.0 * f["gas_rate_mscfd"] / f["oil_rate_bopd"]
        model_gor = options.get("model_gor_scf_per_bbl")
        if model_gor is not None and abs(gor / model_gor - 1.0) > 0.25:
            causes.append("gor_pvt_mismatch")
        if options.get("skin", 0.0) > 0.0 and test < model:
            causes.append("scale_or_formation_damage")
        causes = causes or ["unknown"]
    return model, divergence, causes


def assert_gigo_oracle(gg):
    assert [c["causes"] for c in gg["cases"]] == [
        [], ["unknown"], ["watercut_change"]]
    assert [c["flagged"] for c in gg["cases"]] == [False, True, True]
    for case in gg["cases"]:
        model, divergence, causes = gigo_hand(case)
        close(case["model_rate_bopd"], model, rel=1e-9)
        close(case["divergence"], divergence, rel=1e-9)
        assert case["causes"] == causes
        close(case["pwf_psi"], traverse_hand(model, case["watercut"], case["gor_scf_bbl"]), rel=1e-9)
        close(case["test_rate_bopd"], case["fields"]["oil_rate_bopd"] + case["fields"]["water_rate_bwpd"])
    close(gg["cases"][1]["pwf_psi"], 1316.602899, rel=1e-9)
    # Dead oil: GOR 0 is used; the unfixed 500 scf/bbl gives the revision C model rate (F23).
    assert gg["cases"][0]["gor_scf_bbl"] == 0.0
    close(gg["f23_unfixed"]["model_rate_bopd"], 3000.0 - 1257.4046970339627, rel=1e-9)
    assert gg["f23_unfixed"]["divergence"] >= 0.20 > gg["cases"][0]["divergence"]
    assert gg["refusals"]["end rate infinite (F22)"] == "rate_end_bopd must be finite, got inf"
    assert "static_wellhead_pressure_psi must be positive" in gg["refusals"]["static WHP 0 psi (F22)"]
    assert "non-finite model rate" in gg["refusals"]["IPR returns NaN (F24)"]
    assert "gas but no oil" in gg["refusals"]["gas without oil (F25)"]


def test_committed_gigo_matches_hand_rules(results):
    assert_gigo_oracle(results["gigo"])


def test_api_replay_gigo_matches_hand_rules():
    assert_gigo_oracle(builder().calculate()["gigo"])


def test_wrong_gigo_value_fails_oracle():
    data = builder().calculate()["gigo"]
    data["cases"][1]["divergence"] = 0.1
    with pytest.raises(AssertionError):
        assert_gigo_oracle(data)


def test_report_states_fetkovich_coefficient_checks():
    """F4: a negative C is refused, not turned into a negative rate."""
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<b>F4, partly fixed.</b> Fetkovich now requires finite positive C and n" in page
    assert "Fetkovich does not check C or n" not in page
    assert "A negative C gives a negative rate" not in page


def test_report_records_revision_h_and_f22_f26():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F22, fixed (revision H).</b>", "<b>F23, fixed (revision H).</b>",
                   "<b>F24, fixed (revision H).</b>", "<b>F25, fixed.</b>",
                   "<b>F26, open (revision H).</b>", "Table 3f.", "Table 4i.", "Table 4j."):
        assert marker in page


def assert_reconciliation_oracle(rc, gg):
    """Revision I: the confidence step and the recommendation lines by hand."""
    lower = {"Green": "Amber", "Amber": "Red", "Red": "Red"}
    no_flag = ("No QC, nonlinearity or model-to-test divergence flag was raised. "
               "Proceed with nodal analysis calibration.")
    names = [c["case"] for c in rc["cases"]]
    assert names == ["no flag", "choke ratio 0.500 only (F27)", "divergence flagged"]
    for case in rc["cases"]:
        f = case["fields"]
        # Scorer credits of revision F: 12 h, no endpoints, drawdown 0.8, separator < 0.8 WHP.
        assert f["duration_hours"] >= 4.0 and f["separator_pressure_psi"] < 0.8 * f["flowing_wellhead_pressure_psi"]
        assert case["qc_score"] == 25 + 15 + 20 + 15 + 10 == 85 and case["qc_confidence"] == "Green"
        ratio = f["separator_pressure_psi"] / f["flowing_wellhead_pressure_psi"]
        close(case["separator_ratio"], ratio)
        assert case["nonlinearity_flags"] == (["choke_near_critical"] if ratio <= 0.528 else [])
        flagged = case["divergence"] >= 0.20
        assert case["gigo_flagged"] is flagged
        assert case["confidence"] == (lower[case["qc_confidence"]] if flagged else case["qc_confidence"])
        if not flagged and not case["nonlinearity_flags"]:
            assert case["recommendations"] == [no_flag]
        else:
            assert len(case["recommendations"]) == 1
            assert "Proceed" not in case["recommendations"][0]
    # The divergence comes from the revision H comparisons of the same records.
    close(rc["cases"][0]["divergence"], gg["cases"][0]["divergence"])
    close(rc["cases"][1]["divergence"], gg["cases"][0]["divergence"])
    close(rc["cases"][2]["divergence"], gg["cases"][1]["divergence"])
    assert "0.528" in rc["cases"][1]["recommendations"][0]
    assert rc["cases"][2]["recommendations"][0].startswith("Model/test divergence 41%")


def test_committed_reconciliation_matches_hand_rules(results):
    assert_reconciliation_oracle(results["reconciliation"], results["gigo"])


def test_api_replay_reconciliation_matches_hand_rules():
    data = builder().calculate()
    assert_reconciliation_oracle(data["reconciliation"], data["gigo"])


def test_wrong_reconciliation_value_fails_oracle():
    data = builder().calculate()
    data["reconciliation"]["cases"][2]["confidence"] = "Green"
    with pytest.raises(AssertionError):
        assert_reconciliation_oracle(data["reconciliation"], data["gigo"])


def test_report_records_revision_i_and_f27_f28():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F27, fixed (revision I).</b>", "<b>F28, open (revision I).</b>",
                   "Table 3g.", "Table 4k.", "<td>I</td>"):
        assert marker in page


F20_RECON_TEXT = ("Since revision I (F27) the flag adds one recommendation line in "
                  "<code>reconciliation_workflow</code>, and it does not change the "
                  "confidence (F28). Changing the rule changes which tests receive that line.")


def test_f20_bullet_matches_reconciliation_behaviour(results):
    """After-merge read of #7666: the F20 bullet said the choke flag feeds no
    recommendation, which F27 made false."""
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    f20 = next(li for li in page.split("<li>") if li.startswith("<b>F20, fixed"))
    assert "feeds no recommendation" not in f20
    assert F20_RECON_TEXT in f20
    # The sentence is checked against the committed run: the choke-only case
    # gets one choke line in place of the no-flag line, at the same confidence.
    none, choke, _ = results["reconciliation"]["cases"]
    assert none["nonlinearity_flags"] == [] and choke["nonlinearity_flags"] == ["choke_near_critical"]
    assert len(choke["recommendations"]) == 1
    assert choke["recommendations"][0].startswith("Separator-to-wellhead pressure ratio is at or below")
    assert choke["recommendations"] != none["recommendations"]
    assert choke["confidence"] == choke["qc_confidence"] == none["confidence"]


# Revision J: marginal well economics and the engine route, by closed form.
def annuity(months, rate=0.10):
    r = (1.0 + rate) ** (1.0 / 12.0) - 1.0
    return (1.0 - (1.0 + rate) ** (-months / 12.0)) / r


def assert_economics_oracle(ec):
    days = 365.25 / 12.0
    net_price = 70.0 * (1.0 - 0.125)
    keep, shut, plug = ec["cases"]
    month1 = 3.0 * days * net_price - 300.0
    close(keep["month1_net_cash_usd"], month1)
    close(keep["npv_keep_usd"], month1 * annuity(12) - 30000.0 / 1.1, rel=1e-10)
    close(keep["npv_shut_in_usd"], -30000.0 / 1.1, rel=1e-10)
    assert keep["economic_limit_month"] is None and keep["decision"] == "keep"
    close(shut["month1_net_cash_usd"], 0.5 * days * net_price - 1000.0)
    close(shut["npv_shut_in_usd"], -200.0 * annuity(12) - 30000.0 / 1.1, rel=1e-10)
    assert not shut["keep_offered"] and shut["decision"] == "shut_in"
    close(plug["npv_shut_in_usd"], -500.0 * annuity(360) - 30000.0 * 1.1 ** -30, rel=1e-10)
    assert plug["decision"] == "plug_now" and plug["npv_plug_now_usd"] == -30000.0
    assert "no month of positive cash remains" in plug["rationale"]
    breakeven = 300.0 / (3.0 * days * (1.0 - 0.125))
    assert abs(ec["breakeven_usd_per_bbl"] - breakeven) <= ec["breakeven_tolerance"]
    assert set(ec["refusals"]) == {"NaN oil price (F29)", "NaN discount rate (F29)",
                                   "NaN workover cost (F30)", "NaN workover uplift (F30)",
                                   "horizon True (F31)"}


def test_committed_economics_match_closed_forms(results):
    assert_economics_oracle(results["economics"])


def test_api_replay_economics_match_closed_forms():
    assert_economics_oracle(builder().calculate()["economics"])


def test_wrong_economics_value_fails_oracle():
    data = builder().calculate()
    data["economics"]["cases"][0]["npv_keep_usd"] += 1.0
    with pytest.raises(AssertionError):
        assert_economics_oracle(data["economics"])


def test_workflow_route_reproduces_revision_c_nodal_point(results):
    wf, nodal = results["workflow"], results["vlp"]["nodal"]
    close(wf["pi_bopd_psi"], 2000.0 * 1.8 / 3000.0)
    close(wf["q_bopd"], nodal["q_bopd"])
    close(wf["pwf_psi"], nodal["pwf_psi"])
    assert wf["confidence"] == nodal["confidence"]
    assert wf["inputs_not_used"] == ["nodal_analysis.reservoir.bubble_point_psi"]


def test_report_records_revision_j_and_f29_to_f33():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F29, fixed (revision J).</b>", "<b>F30, fixed (revision J).</b>",
                   "<b>F31, fixed (revision J).</b>", "<b>F32, open (revision J).</b>",
                   "<b>F33, fixed (revision J).</b>", "Table 3h.", "Table 3i.",
                   "Table 4l.", "Table 4m.", "<td>J</td>"):
        assert marker in page


# Follow-up to #7682: the section 5 hand lines must replay to the cents they state.
def _economics_paragraph():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    start = page.index("<b>Marginal well economics (revision J).</b> Monthly rate")
    return page[start:page.index("</p>", start)]


def test_printed_annuity_factors_match_closed_form():
    text = _economics_paragraph()
    a12 = float(re.search(r"a<sub>12</sub> = ([0-9]+\.[0-9]+)", text)[1])
    a360 = float(re.search(r"a<sub>360</sub> = ([0-9]+\.[0-9]+)", text)[1])
    assert a12 == pytest.approx(annuity(12), abs=5e-7)
    assert a360 == pytest.approx(annuity(360), abs=5e-7)


def test_printed_economics_lines_replay_to_the_stated_cent():
    text = _economics_paragraph()
    num = r"([−-]?[0-9][0-9,]*\.[0-9]+)"
    keep = re.search(rf"keep = {num} × {num} − 30 000 / 1\.1 = {num} USD", text)
    shut = re.search(rf"shut in = −200 × {num} − 30 000 / 1\.1 = {num} USD", text)
    plug = re.search(rf"shut in = −500 × {num} − 30 000 × 1\.1<sup>−30</sup> = {num} USD", text)
    assert keep and shut and plug

    def value(s):
        return float(s.replace(",", "").replace("−", "-"))

    replay = [
        (value(keep[1]) * value(keep[2]) - 30000.0 / 1.1, value(keep[3])),
        (-200.0 * value(shut[1]) - 30000.0 / 1.1, value(shut[2])),
        (-500.0 * value(plug[1]) - 30000.0 * 1.1 ** -30, value(plug[2])),
    ]
    for computed, stated in replay:
        assert round(computed, 2) == stated


def test_annuity_factor_matches_closed_form():
    factor = builder().annuity_factor
    assert factor(0.10, 12) == pytest.approx(annuity(12), rel=1e-14)
    assert factor(0.10, 360) == pytest.approx(annuity(360), rel=1e-14)
    assert factor(0.10, 1) == pytest.approx(1.0 / 1.1 ** (1.0 / 12.0), rel=1e-14)
    assert factor(np.float64(0.10), np.int64(12)) == pytest.approx(annuity(12), rel=1e-14)
    assert factor(0.10, 12.0) == pytest.approx(annuity(12), rel=1e-14)


@pytest.mark.parametrize("rate, months", [
    (0.0, 12), (-0.1, 12), (math.nan, 12), (math.inf, 12), (0.10, 0), (0.10, -12),
    (0.10, 12.5), (0.10, math.nan), (0.10, math.inf),
])
def test_annuity_factor_refuses_out_of_domain_values(rate, months):
    with pytest.raises(ValueError):
        builder().annuity_factor(rate, months)


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), None, "12", "", np.timedelta64(12, "D"),
    np.datetime64("2026-12-26"), datetime.timedelta(days=12), datetime.datetime(2026, 12, 26),
    complex(12, 0), np.complex128(12), np.ma.masked,
])
def test_annuity_factor_refuses_non_real_values(bad):
    factor = builder().annuity_factor
    with pytest.raises(TypeError):
        factor(bad, 12)
    with pytest.raises(TypeError):
        factor(0.10, bad)


def test_review_282_gassy_oil_shut_in(results):
    v = results["vlp"]
    close(v["gas_static_psi"], traverse_hand(0.0, 0.0, 500.0))
    close(v["gas_low_rate_psi"], traverse_hand(1e-6, 0.0, 500.0))
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "2041.341 psia" in page and "1218.489 psia" in page
    assert "10⁻⁶ bbl/d is continuous with it" not in page


def test_review_282_crossing_is_a_numerical_regression(results):
    from digitalmodel.production_engineering.method_selector import assess_ipr_selection

    vlp = results["vlp"]
    pr = results["inputs"]["vlp"]["nodal_pr_psi"]
    selection = assess_ipr_selection(
        {"reservoir_pressure_psi": pr, "bubble_point_psi": pr,
         "minimum_pwf_psi": vlp["nodal"]["pwf_psi"]},
        {"phase": "oil", "solution_gas_drive": False},
    )
    assert selection.method is None
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for start in ("Revision C adds <code>vlp_correlations", "<b>Nodal point.</b>", "<b>Workflow (revision J).</b>"):
        paragraph = page.split(start, 1)[1].split("</p>", 1)[0]
        assert "numerical regression" in paragraph
        assert "assumed gas-free outflow" in paragraph
    assert "dead-oil Vogel" not in page
