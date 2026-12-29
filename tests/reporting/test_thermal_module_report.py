# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7116)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_thermal_module_report.py"
REPORT = ROOT / "docs/reports/modules/thermal"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("thermal_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-12)


def assert_oracle(data):
    w = data["worked"]
    r = w["row"]
    m = 40_000.0 / (1006.0 * 15.0)
    close(r["rack_kg_s"], m)
    close(r["rack_m3_s"], m / 1.19)
    close(r["supply_kg_s"], 10 * m * 1.1)
    close(r["return_c_hand"], 20.0 + 15.0 / 1.1)
    close(r["rti_hand_pct"], 100.0 / 1.1)
    close(w["rci_hi_pct"], (1 - 4.0 / (6 * 5.0)) * 100)
    close(w["rci_lo_pct"], (1 - 2.0 / (6 * 3.0)) * 100)
    assert w["classes"] == ["recommended"] * 3 + ["A1 allowable"] * 3
    v = w["ventilation"]
    gs_kw = 1000.0 / 0.96
    heat = 0.012 * 9000.0 + 2 * (0.030 * gs_kw + 1000.0 * 0.04 / 0.96)
    comb = 9000.0 * 0.0023 + 2 * gs_kw * 0.0020
    qc = comb / 1.13
    qh = heat / (1.13 * 1.01 * 12.5) - 0.4 * qc
    close(v["heat_kw"], heat)
    close(v["q_combustion_m3s"], qc)
    close(v["q_heat_m3s"], qh)
    close(v["q_total_m3s"], 1.5 * qc)
    assert v["governing"] == "1.5 q_c"
    assert v["q_total_m3s"] == pytest.approx(33.009, abs=5e-4)
    close(v["rise_exhaust_ducted_combustion_k"], heat / ((1.5 * qc - qc) * 1.13 * 1.01))
    assert w["f1_nan_inlets"].startswith("ValueError")
    for p in data["liquid_sweep"]:
        x = p["liquid_fraction"]
        close(p["rack_kg_s"], 100_000.0 * (1 - x) / (1006.0 * 15.0))
    assert_natick_oracle(data["natick"])
    assert_network_oracle(data["network"])
    assert_liquid_oracle(data["liquid"])
    assert_cold_plate_oracle(data["cold_plate"])


def cap_area_quadrature(a, b, n=20_000):
    """Half oblate spheroid as a surface of revolution, x = a cos t, r = b sin t,
    dA = 2 pi r sqrt(a^2 sin^2 t + b^2 cos^2 t) dt, midpoint rule; no closed form used."""
    dt = (math.pi / 2) / n
    total = 0.0
    for k in range(n):
        t = (k + 0.5) * dt
        total += math.sin(t) * math.sqrt(a**2 * math.sin(t) ** 2 + b**2 * math.cos(t) ** 2)
    return 2 * math.pi * b * total * dt


def natick_hand(h_internal=3.0, current=0.5):
    """Default NatickNetwork worked by hand: module constants and stated assumptions."""
    rho, cp, mu, k = 1027.0, 3990.0, 1.39e-3, 0.58
    area = 2 * math.pi * 1.4 * (12.2 - 2.0) + 2 * cap_area_quadrature(1.0, 1.4)
    re = current * 12.2 * rho / mu
    pr = mu * cp / k
    h_o = 1.2 * 0.0308 * re**0.8 * pr ** (1 / 3) * k / 12.2
    ua = 1 / (1 / (h_internal * area) + 0.025 / (45.0 * area) + 1 / (h_o * area))
    q, c_gas = 240e3, 240e3 / 12.0
    c_sw = 240e3 / (cp * 1.0) * cp
    e_c = 0.8 * min(c_gas, c_sw)
    # Q = e Cmin (Tca + Q/Cg - Tsw) + UA (Tca + Q/(2 Cg) - Tsw), solved for Tca
    t_ca = 10.0 + (q - e_c * q / c_gas - ua * q / (2 * c_gas)) / (e_c + ua)
    q_hull = ua * (t_ca + q / (2 * c_gas) - 10.0)
    return {"area": area, "h_o": h_o, "ua": ua, "t_ca": t_ca, "t_hot": t_ca + 12.0,
            "q_hull": q_hull, "discharge_rise": (q - q_hull) / c_sw}


def assert_natick_oracle(n):
    rel = 1e-9  # the quadrature of the cap area converges to about 1e-10
    w, hand = n["worked"], natick_hand()
    assert w["inputs"]["vessel"]["area_m2"] == pytest.approx(hand["area"], rel=rel)
    assert w["h_external"] == pytest.approx(hand["h_o"], rel=1e-12)
    assert w["ua_hull_w_k"] == pytest.approx(hand["ua"], rel=rel)
    assert w["t_cold_aisle_c"] == pytest.approx(hand["t_ca"], rel=rel)
    assert w["t_hot_aisle_c"] == pytest.approx(hand["t_hot"], rel=rel)
    assert w["q_hull_w"] == pytest.approx(hand["q_hull"], rel=rel)
    assert w["discharge_rise_k"] == pytest.approx(hand["discharge_rise"], rel=rel)
    assert w["t_cold_aisle_c"] == pytest.approx(12.819, abs=5e-4)
    # energy balance closes: hull plus rack heat exchanger carry the IT load
    hx = 0.8 * (240e3 / 12.0) * (w["t_hot_aisle_c"] - 10.0)
    assert hx + w["q_hull_w"] == pytest.approx(240e3, rel=1e-12)
    for h_i, row in zip(n["inputs"]["sweep_h_internal"], n["h_internal_sweep"], strict=True):
        assert row["t_cold_aisle_c"] == pytest.approx(natick_hand(h_internal=h_i)["t_ca"], rel=rel)
    for u, row in zip(n["inputs"]["sweep_current_m_s"], n["current_sweep"], strict=True):
        assert row["t_cold_aisle_c"] == pytest.approx(natick_hand(current=u)["t_ca"], rel=rel)
    assert n["f6_effectiveness_1_5"].startswith("ValueError")
    assert n["f6_effectiveness_1_0"].startswith("ValueError") and "over-cools the gas" in n["f6_effectiveness_1_0"]


def network_hand(re_, correlation):
    """README duct and fin array by hand; textbook forms, not the module code."""
    dh = 4 * (0.005 * 0.025) / (2 * (0.005 + 0.025))
    if correlation == "db":
        nu = 0.023 * re_**0.8 * 0.70**0.4
    else:
        f = (0.790 * math.log(re_) - 1.64) ** -2
        nu = (f / 8) * (re_ - 1000) * 0.70 / (1 + 12.7 * math.sqrt(f / 8) * (0.70 ** (2 / 3) - 1))
    h = nu * 0.026 / dh
    perimeter, area_c = 2 * (0.200 + 0.001), 0.200 * 0.001
    m_h = 0.025 * math.sqrt(h * perimeter / (200.0 * area_c))
    eta = math.tanh(m_h) / m_h
    r = 1 / (h * (0.011 + 10 * eta * perimeter * 0.025))
    return {"nu": nu, "h": h, "eta": eta, "r": r, "base": 25.0 + 100.0 * r}


def assert_network_oracle(n):
    hand = network_hand(20_000.0, "db")
    close(n["nusselt"], hand["nu"])
    close(n["h_w_m2k"], hand["h"])
    close(n["fin_efficiency"], hand["eta"])
    close(n["sink_r_k_w"], hand["r"])
    close(n["base_c"], hand["base"])
    close(n["junction_c"], 25.0 + 100.0 * (0.20 + hand["r"]))
    # the README pins these rounded values
    assert (round(n["nusselt"], 2), round(n["h_w_m2k"], 2), round(n["sink_r_k_w"], 5)) == (
        55.03, 171.69, 0.06755)
    ratios = []
    for row in n["correlation_sweep"]:
        db, gn = network_hand(row["reynolds"], "db"), network_hand(row["reynolds"], "gn")
        close(row["nu_dittus_boelter"], db["nu"])
        close(row["nu_gnielinski"], gn["nu"])
        close(row["base_c_dittus_boelter"], db["base"])
        close(row["base_c_gnielinski"], gn["base"])
        ratios.append(1 - gn["nu"] / db["nu"])
    # the prose of section 7 quotes 5.7 % and 10.4 %, 0.20 K and 0.55 K
    assert (round(ratios[0] * 100, 1), round(ratios[-1] * 100, 1)) == (5.7, 10.4)
    rises = [r["base_c_gnielinski"] - r["base_c_dittus_boelter"] for r in n["correlation_sweep"]]
    assert (round(min(rises), 2), round(max(rises), 2)) == (0.20, 0.55)
    assert n["f9_boolean_thickness"].startswith("ValueError")


def liquid_hand_resistance(k):
    """Darcy-Weisbach branch resistance by hand, h = r Q^2: (f L / D + K) 8 / (g pi^2 D^4)."""
    return (0.03 * 2.0 / 0.02 + k) * 8.0 / (9.80665 * math.pi**2 * 0.02**4)


def assert_liquid_oracle(q):
    """Rack loop, CDU, three-branch manifold and pump by hand; textbook forms, not the module code."""
    m = 40_000.0 / (4180.0 * 10.0)
    close(q["coolant"]["mass_flow_kg_s"], m)
    close(q["coolant"]["volume_flow_lpm"], m / 1000.0 * 60_000.0)
    lmtd = (8.0 - 6.0) / math.log(8.0 / 6.0)
    close(q["cdu"]["lmtd_k"], lmtd)
    close(q["cdu"]["ua_w_k"], 40_000.0 / lmtd)
    close(q["cdu"]["approach_k"], 6.0)
    assert q["parallel_flow"].startswith("ValueError")
    r = [liquid_hand_resistance(k) for k in (2.0, 4.0, 8.0)]
    for got, want in zip(q["resistances_s2_m5"], r):
        close(got, want)
    c = [1 / math.sqrt(x) for x in r]
    v = m / 1000.0
    head = (v / sum(c)) ** 2
    split = q["split"]
    close(split["head_loss_m"], head)
    for got, ci in zip(split["branch_flows_m3_s"], c):
        close(got, v * ci / sum(c))
    close(split["imbalance_ratio"], math.sqrt(r[2] / r[0]))
    close(q["pump"]["hydraulic_power_w"], 1000.0 * 9.80665 * v * head)
    close(q["pump"]["shaft_power_w"], 1000.0 * 9.80665 * v * head / 0.5)
    for row in q["cdu_sweep"]:
        d1, d2 = 40.0 - (row["cold_in_c"] + 8.0), 30.0 - row["cold_in_c"]
        close(row["lmtd_k"], (d1 - d2) / math.log(d1 / d2) if d1 != d2 else d1)
        close(row["ua_w_k"], 40_000.0 / row["lmtd_k"])
    for row in q["k_sweep"]:
        close(row["imbalance_ratio"], math.sqrt(liquid_hand_resistance(row["k3"]) / r[0]))
    # the prose of sections 1 and 7 quotes these rounded values
    assert round(q["split"]["imbalance_ratio"], 4) == 1.4832
    sweep = q["cdu_sweep"]
    assert round(sweep[-1]["ua_w_k"] / sweep[0]["ua_w_k"], 2) == 3.80
    ks = q["k_sweep"]
    assert (round(ks[0]["imbalance_ratio"], 3), round(ks[-1]["imbalance_ratio"], 3)) == (1.183, 2.646)
    assert q["f10_pump_overflow"].startswith("ValueError")


def cold_plate_hand(flow_lpm=1.5):
    """Module default cold plate by hand from the published forms, not the module code.

    Shah and London (1978) fits for fRe, K(inf) and Nu_H1 at alpha = 0.6/3.0 = 0.2; Hausen
    mean-Nusselt increment 0.0668 Gz / (1 + 0.04 Gz^(2/3)); fin tanh(mH)/(mH); Lee et al. (1995)
    spreading with circular equivalents of the 26 x 31 mm die and the 50 x 40 mm plate.
    """
    rho, cp_w, mu, k_w = 995.0, 4178.0, 7.5e-4, 0.62
    a = 0.2
    fre = 24 * (1 - 1.3553 * a + 1.9467 * a**2 - 1.7012 * a**3 + 0.9564 * a**4 - 0.2537 * a**5)
    kinf = 0.6796 + 1.2197 * a + 3.3089 * a**2 - 9.5921 * a**3 + 8.9089 * a**4 - 2.9959 * a**5
    nu_fd = 8.235 * (1 - 2.0421 * a + 3.0853 * a**2 - 2.4765 * a**3 + 1.0578 * a**4 - 0.1861 * a**5)
    dh = 4 * 0.6e-3 * 3.0e-3 / (2 * 3.6e-3)  # 1.0 mm
    m_dot = flow_lpm / 60_000 * rho
    v = flow_lpm / 60_000 / (40 * 0.6e-3 * 3.0e-3)
    re = rho * v * dh / mu
    pr = mu * cp_w / k_w
    gz = dh * re * pr / 0.050
    nu = nu_fd + 0.0668 * gz / (1 + 0.04 * gz ** (2 / 3))
    h = nu * k_w / dh
    mh = math.sqrt(2 * h / (390.0 * 0.4e-3)) * 3.0e-3
    eta = math.tanh(mh) / mh
    h_eff = h * (2 * 3.0e-3 * eta + 0.6e-3) / 1.0e-3
    a_die, a_plate = 26e-3 * 31e-3, 50e-3 * 40e-3
    ra, rb = math.sqrt(a_die / math.pi), math.sqrt(a_plate / math.pi)
    eps, tau, bi = ra / rb, 2.0e-3 / rb, h_eff * rb / 390.0
    lam = math.pi + 1 / (math.sqrt(math.pi) * eps)
    phi = (math.tanh(lam * tau) + lam / bi) / (1 + lam / bi * math.tanh(lam * tau))
    r_sp = 0.5 * (1 - eps) ** 1.5 * phi / (math.sqrt(math.pi) * 390.0 * ra)
    r_sp_max = (1 - eps) * phi / math.sqrt(math.pi) / (math.sqrt(math.pi) * 390.0 * ra)
    r_die = 0.75e-3 / (130.0 * a_die)
    r_tim = 0.10e-3 / (5.0 * a_die)
    r_1d = 2.0e-3 / (390.0 * a_plate)
    r_conv = 1 / (h_eff * a_plate)
    r_cal = 1 / (m_dot * cp_w)
    r_ca = r_tim + r_1d + r_sp + r_conv + r_cal / 2
    r_ja = r_die + r_ca
    dp = (4 * fre / re * 0.050 / dh + kinf) * 0.5 * rho * v**2
    return {"re": re, "fre": fre, "nu": nu, "h": h, "eta": eta, "r_sp": r_sp, "r_ja": r_ja, "dp": dp,
            "t_j": 30 + 700 * r_ja, "t_j_max": 30 + 700 * (r_ja + r_sp_max - r_sp),
            "t_out": 30 + 700 * r_cal}


def assert_cold_plate_oracle(c):
    w, hand = c["worked"], cold_plate_hand()
    close(w["flow"]["re"], hand["re"])
    close(w["flow"]["fRe"], hand["fre"])
    close(w["flow"]["dp_with_entry_pa"], hand["dp"])
    close(w["heat"]["nu_mean_hausen"], hand["nu"])
    close(w["heat"]["h_w_m2k"], hand["h"])
    close(w["heat"]["fin_eff"], hand["eta"])
    close(w["resistance_k_w"]["spreading_avg"], hand["r_sp"])
    close(w["summary"]["r_ja_k_w"], hand["r_ja"])
    close(w["summary"]["t_junction_avg_c"], hand["t_j"])
    close(w["summary"]["t_junction_max_c"], hand["t_j_max"])
    close(w["summary"]["t_out_c"], hand["t_out"])
    assert w["flow"]["dh_mm"] == pytest.approx(1.0, rel=1e-12)
    assert round(w["summary"]["t_junction_max_c"], 3) == 90.022
    for p in c["flow_sweep"]:
        close(p["r_ja_k_w"], cold_plate_hand(p["flow_lpm"])["r_ja"])
        close(p["dp_pa"], cold_plate_hand(p["flow_lpm"])["dp"])
    assert c["f12_source_larger_than_plate"].startswith("ValueError")
    assert c["f12_negative_power"].startswith("ValueError")
    assert c["f13_high_flow_re"] > 2300
    assert c["f13_refusal"].startswith("ValueError: laminar")


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["rci_hi_pct"] = 100.0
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


def test_natick_distinguishes_electrical_power_from_server_heat():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "project/natick/facts-and-figures/" in text
    assert "240 kW of electrical power" in text
    assert "assumed server heat" in text
    assert "published vessel facts and 240 kW IT load" not in text


def test_natick_hull_resistance_order():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    for row in data["natick"]["current_sweep"]:
        assert 0.025 / 45 < 1 / row["h_external"] < 1 / 3
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "steel has the smallest resistance" in text
    assert "external film is the smallest" not in text
