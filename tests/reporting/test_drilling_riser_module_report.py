# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7102)."""

import hashlib
import importlib.util
import json
import math
import numpy as np
from pathlib import Path
import re

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_drilling_riser_module_report.py"
REPORT = ROOT / "docs/reports/modules/drilling_riser"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
KIPS_TO_KN = 4.44822


def builder():
    spec = importlib.util.spec_from_file_location("drilling_riser_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-12)


def chain(mud):
    t_sr = 2000.0 * 1.05 - 1500.0 * 0.96 + 0.18 * (mud * 1500.0 - 10.05 * 1500.0)
    t_min = t_sr * 6.0 / (0.9 * 5.0)
    capacity = 6 * 150.0 * KIPS_TO_KN
    return t_sr, t_min, capacity, t_min / capacity


def assert_oracle(data):
    w = data["worked"]
    t_sr, t_min, capacity, util = chain(15.0)
    close(w["t_srmin_kn"], t_sr)
    close(w["t_srmin_kn"], 1996.5)
    close(w["system_factor"], 6.0 / 4.5)
    close(w["t_min_kn"], t_min)
    close(w["t_min_kn"], 2662.0)
    close(w["capacity_kn"], capacity)
    close(w["utilization"], util)
    assert w["verdict"] == "PASS"
    close(w["flat_screen_kn"], 500.0 * 1.25)
    close(w["effective_tension_kn"], 1996.5 - (500.0 + 0.18 * (15 - 10.05) * 1500) * 0.5)
    close(w["barlow_wall_mm"], 10.0 * 533.4 * 1.5 / (2 * 552.0))
    assert round(w["barlow_wall_mm"], 3) == 7.247
    assert w["f1_negative_n_fail"].startswith("ValueError") and "n_fail" in w["f1_negative_n_fail"]
    assert w["f1_negative_demand"].startswith("ValueError")
    assert w["f2_fractional_n_fail"].startswith("ValueError")
    assert w["f3_depth_share_1_5"].startswith("ValueError: depth_factor")
    assert w["f4_fractional_count"].startswith(("ValueError", "TypeError")) and "count" in w["f4_fractional_count"]
    for p in data["mud_sweep"]:
        t_sr, t_min, capacity, util = chain(p["mud_density_kn_m3"])
        close(p["t_srmin_kn"], t_sr)
        close(p["t_min_kn"], t_min)
        close(p["utilization"], util)
        assert p["verdict"] == ("PASS" if util <= 1.0 else "EXCEEDS")
    assert_heave_oracle(data)
    assert_section_oracle(data)
    assert_joint_oracle(data)
    assert_tool_oracle(data)
    assert_landing_oracle(data)


def assert_landing_oracle(data):
    """Revision F: landing_string and oilfield_weight_buildup by hand."""
    f = data["landing"]
    a_o, a_i = math.pi * 0.2**2 / 4, math.pi * 0.16**2 / 4
    a_s = a_o - a_i
    w_e = 10.0 * a_s * (7850.0 - 1000.0)
    te_top = 1.0e5 + w_e * 1000.0
    tw_bot = 1.0e5 - 1000.0 * 10.0 * 1000.0 * a_s
    base = f["base"]
    close(base["effective_tension_top_n"], te_top)
    close(base["wall_tension_bottom_n"], tw_bot)
    close(base["hook_load_n"], te_top)
    close(base["axial_stretch_m"], (te_top + tw_bot) / 2 * 1000.0 / (2.0e11 * a_s))
    close(f["overpull"]["hook_load_n"], te_top + 50000.0)
    close(f["pressure"]["wall_tension_top_n"], te_top + 10.0e6 * a_i)
    close(f["pressure"]["hook_load_n"], te_top)
    hoop = 10.0e6 * (0.08**2 + 0.1**2) / (0.1**2 - 0.08**2)
    close(f["bore"]["hoop_pa"], hoop)
    vm = math.sqrt(((50e6 - hoop) ** 2 + (hoop + 10e6) ** 2 + (-60e6) ** 2) / 2)
    close(f["bore"]["von_mises_pa"], vm)
    close(f["bore"]["utilisation"], vm / (400.0e6 * 0.8))
    o = f["oilfield"]
    area = math.pi / 4 * (21.0**2 - 19.5**2)
    close(o["area_in2"], area)
    close(o["steel_lb_per_ft"], area / 144.0 * 490.0)
    close(o["steel_weight_lb"], area / 144.0 * 490.0 * 1000.0)
    bbl = 42 * 231 / 1728
    bore_ft3 = math.pi / 4 * (19.5 / 12) ** 2 * 1000.0
    close(o["mud_weight_lb"], bore_ft3 / bbl * 42 * 12.0)
    close(o["displaced_lb"], -math.pi / 4 * (21.0 / 12) ** 2 * 1000.0 / bbl * 42 * (64 * 231 / 1728))
    close(o["module_upthrust_lb"], math.pi / 4 * ((40 / 12) ** 2 - (21 / 12) ** 2) * 400.0 * (30.0 - 64.0))
    wet = o["steel_weight_lb"] + o["mud_weight_lb"] + o["displaced_lb"] + o["module_upthrust_lb"]
    close(o["wet_weight_lb"], wet)
    assert round(wet) == 108618  # net weight, not net uplift
    close(o["top_tension_lb"], wet * 1.25)
    close(o["mud_gradient_psi_ft"], 12.0 * 1728 / 231 / 144)
    close(o["seawater_head_psi"], 5000.0 * 64.0 / 144.0)
    close(o["shut_in_psi"], 4000.0)
    for key in ("f14_gradient", "f14_top_tension", "f14_head", "f14_overflow"):
        assert o[key].startswith("ValueError"), key


def test_wrong_landing_value_fails_oracle():
    data = builder().calculate()
    data["landing"]["pressure"]["hook_load_n"] = data["landing"]["pressure"]["wall_tension_top_n"]
    with pytest.raises(AssertionError):
        assert_landing_oracle(data)


def assert_tool_oracle(data):
    """Revision E: tool_passage by hand (450.0 mm tool, 480.0 mm bore)."""
    t = data["tool"]
    close(t["clearance_mm"], (480.0 - 450.0) / 2)
    close(t["minimum_id_mm"], 450.0 + 2 * 12.7)
    close(t["spacing_m"], 1.2 + 9.0 + 1.5)
    close(t["spacing_zero_margin_m"], 1.2 + 9.0)
    for p in t["sweep"]:
        close(p["clearance_mm"], (480.0 - p["tool_od_mm"]) / 2)
    assert t["sweep"][-1]["clearance_mm"] < 0  # sign kept; F11 fixed by the check below
    # Revision V (F11): 15.0 - 12.7 = 2.3 mm passes; (480 - 490) / 2 - 0 = -5.0 mm fails.
    close(t["check_pass"]["margin_mm"], (480.0 - 450.0) / 2 - 12.7)
    assert t["check_pass"]["passes"] is True
    close(t["check_oversize"]["margin_mm"], (480.0 - 490.0) / 2)
    assert t["check_oversize"]["passes"] is False
    for key in ("f10_minimum_id", "f10_spacing"):
        assert t[key].startswith("ValueError") and "float range" in t[key], key


def test_wrong_tool_value_fails_oracle():
    data = builder().calculate()
    data["tool"]["minimum_id_mm"] += 0.1
    with pytest.raises(AssertionError):
        assert_tool_oracle(data)


def assert_section_oracle(data):
    """Revision C: section by hand (OD 0.5 m, ID 0.45 m, E 207 GPa, nu 0.3)."""
    m = data["section"]["metric"]
    area = math.pi / 4 * (0.5**2 - 0.45**2)
    inertia = math.pi / 64 * (0.5**4 - 0.45**4)
    g = 207.0e9 / (2 * 1.3)
    close(m["area"], area)
    close(m["moment_of_inertia"], inertia)
    close(m["polar_moment"], 2 * inertia)
    close(m["shear_modulus"], g)
    close(m["axial_stiffness"], 207.0e9 * area)
    close(m["bending_stiffness"], 207.0e9 * inertia)
    close(m["torsional_stiffness"], g * 2 * inertia)
    od, bore = 21.0 * 0.0254, 19.25 * 0.0254
    close(data["section"]["imperial"]["area"], math.pi / 4 * (od**2 - bore**2))
    for key in ("f8_overflow_od", "f8_infinite_ei"):
        assert data["section"][key].startswith("ValueError") and "float" in data["section"][key]


def assert_joint_oracle(data):
    """Revision D: riser_properties by hand (10 joints of 25 m of the revision C tube)."""
    j = data["joint"]
    p = j["properties"]
    close(p["inner_diameter_m"], 0.45)
    close(p["area_m2"], math.pi / 4 * 0.0475)
    close(p["total_length_m"], 250.0)
    close(p["total_dry_mass_kg"], 50000.0)
    close(p["total_submerged_mass_kg"], 40000.0)
    close(p["dry_mass_kg_per_m"], 200.0)
    close(p["submerged_mass_kg_per_m"], 160.0)
    # Db = sqrt(4 x 40 / (pi x 1025) + 0.45^2) = 0.502183 m.
    close(j["buoyancy_diameter_m"], math.sqrt(160.0 / (math.pi * 1025.0) + 0.2025))
    close(j["tension"]["inservice_weight_n"], 392266.0)
    close(j["tension"]["bottom_tension_n"], 1607734.0)
    close(j["uplift_tension"]["bottom_tension_n"], 1196133.0)
    close(j["soil_pressure_pa"], 1.0e5)
    close(j["ratio_mass_kg"], 4000.0)
    close(j["linear_mass_kg"], 5000.0)
    close(j["imperial"]["joint_length_m"], 22.86)
    close(j["imperial"]["dry_mass_per_joint_kg"], 4535.9237)
    for key in ("f9_mass_per_metre", "f9_buoyancy_diameter", "f9_soil_pressure", "f9_linear_mass"):
        assert j[key].startswith("ValueError") and "float range" in j[key], key


def test_wrong_joint_value_fails_oracle():
    data = builder().calculate()
    data["joint"]["tension"]["bottom_tension_n"] += 1.0
    with pytest.raises(AssertionError):
        assert_joint_oracle(data)


def assert_heave_oracle(data):
    """Revision B: heave_response and motion_clearance by hand."""
    h = data["heave"]
    k_w = 4 * 10.0 * 8.0 * 10050.0
    close(h["waterplane"]["total_stiffness_n_m"], k_w)
    close(k_w, 3_216_000.0)
    close(h["period"]["period_s"], 20.0 / math.sqrt(1.0 + 4 * 100_000.0 / k_w))
    close(h["wave"]["amplitude_m"], 10.0 * 1.86 * 0.5 / 2)
    close(h["budget"]["upstroke_m"], 1.0 + 4.65)
    close(h["budget"]["downstroke_m"], 4.65 + 0.7 + 0.3 + 0.5 + 1.0)
    close(h["budget"]["net_upstroke_m"], 5.65)
    close(h["stop_margin_m"], 5.0 - 5.65)
    close(h["stretch"]["buoyancy_force_n"], k_w * 0.5)
    close(h["stretch"]["quasi_static_stretch_m"], k_w * 0.5 / 400_000.0)
    close(h["stretch"]["dynamic_load_per_riser_n"], 1.3 * k_w * 0.5 / 4)
    set_down = 1500.0 - math.sqrt(1500.0**2 - 45.0**2)
    stretch = (3.0e6 * 1500.0 - 1000.0 * 1500.0**2 / 2) / 5.0e9
    for basis, extra in (("tensioned", 0.0), ("untensioned", stretch)):
        t = h["travel"][basis]
        assert t["set_down_total_m"] == pytest.approx(set_down, rel=1e-9)
        close(t["stretch_m"], stretch)
        close(t["up_travel_m"], 3.5 + extra)
        assert t["down_travel_m"] == pytest.approx(set_down + 3.5, rel=1e-9)
        close(t["up_margin_m"], 8.0 - 3.5 - extra)
        assert t["verdict"].startswith("PASS")
    for p in data["clearance_sweep"]:
        c = 25.0 + p["upward_heave_m"] - 1.5 - 12.0
        close(p["clearance_m"], c)
        close(p["margin_m"], c - 1.5)
        assert p["meets"] == (c >= 1.5)
    assert h["f7_huge_int_heave"] == "ValueError: upward_heave_m must be a finite number"


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["t_min_kn"] = 1996.5  # the slip-ring value without the tensioner factor
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_wrong_heave_value_fails_oracle():
    data = builder().calculate()
    data["heave"]["period"]["period_s"] = 20.0  # the period without the risers
    with pytest.raises(AssertionError):
        assert_heave_oracle(data)


def test_wrong_section_value_fails_oracle():
    data = builder().calculate()
    data["section"]["metric"]["polar_moment"] = data["section"]["metric"]["moment_of_inertia"]
    with pytest.raises(AssertionError):
        assert_section_oracle(data)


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


def assert_drift_oracle(data):
    """Revision G, drift_off: force, kinematics and the F15 status by hand."""
    dr = data["drift"]
    rows = dr["rows"]
    wave = 1025.0 * 9.81 * 3.0**2 * 40.0 * 1.0**2 / 16.0 / 1000.0
    current = 0.5 * 1025.0 * 1.0 * 230.0 * 12.0 * 0.3**2 / 1000.0
    wind = 0.5 * 1.225 * 1.0 * 4000.0 * 15.0**2 / 1000.0
    c = rows[0]["components_kn"]
    close(c["wave_drift_kn"], wave)
    close(c["current_kn"], current)
    close(c["wind_kn"], wind)
    assert (wave, current, wind) == pytest.approx((226.243125, 127.305, 551.25), abs=1e-9)
    force = (wave + current + wind) * 1000.0  # collinear headings
    assert rows[0]["f_env_n"] == pytest.approx(force, rel=1e-12)
    a = force / 1.5e8
    r = rows[0]["r_watch_m"]
    assert r == pytest.approx(0.02 * 1500.0, abs=1e-9)  # 2.00 % on the 0.25 % grid
    t = math.sqrt(2.0 * (r - 5.0) / a)
    for row, t_now in zip(rows, (0.0, 50.0, 100.0)):
        assert row["t_now_s"] == t_now
        assert row["time_to_limit_s"] == pytest.approx(t, rel=1e-12)
        assert row["lead_time_margin_s"] == pytest.approx(t - 60.0 - t_now, rel=1e-12)
    close(rows[0]["point_of_disconnect_m"], 5.0 + 0.5 * a * (t - 60.0) ** 2)
    assert [row["status"] for row in rows] == ["drift_off", "escalate", "escalate"]
    assert dr["inputs"]["bottom_tension_n"] == 3e6
    assert rows[1]["lead_time_margin_s"] == pytest.approx(-18.955, abs=0.001)
    assert rows[2]["lead_time_margin_s"] < 0.0
    assert rows[2]["point_of_disconnect_m"] == 5.0


def test_committed_drift_off_matches_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_drift_oracle(data)


def test_api_replay_drift_off_matches_hand_values():
    assert_drift_oracle(builder().calculate())


def test_wrong_drift_value_fails_oracle():
    data = builder().calculate()
    data["drift"]["rows"][2]["status"] = "drift_off"
    with pytest.raises(AssertionError):
        assert_drift_oracle(data)


def test_report_records_revision_g_and_f15_f16():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F15, fixed (revision G).</b>", "<b>F16, fixed (revision H).</b>",
                   "Table 8.", "Revision G: drift-off", "<td>H</td>"):
        assert marker in text
    assert "<b>F16, open" not in text


def assert_damping_oracle(data):
    """Revision I, damping: Rayleigh coefficients and modal ratios by hand."""
    dm = data["damping"]
    w1, w2 = 2.0 * math.pi * 0.05, 2.0 * math.pi * 0.5
    alpha = 2.0 * 0.01 * w1 * w2 / (w1 + w2)
    beta = 2.0 * 0.01 / (w1 + w2)
    close(dm["alpha"], alpha)
    close(dm["beta"], beta)
    assert (alpha, beta) == pytest.approx((0.00571198664, 0.00578745), rel=1e-6)
    for row in dm["rows"]:
        w = 2.0 * math.pi * row["freq_hz"]
        close(row["zeta"], alpha / (2.0 * w) + beta * w / 2.0)
    by_f = {row["freq_hz"]: row["zeta"] for row in dm["rows"]}
    assert by_f[0.05] == pytest.approx(0.01, rel=1e-12)
    assert by_f[0.5] == pytest.approx(0.01, rel=1e-12)
    assert by_f[0.158113883008419] == pytest.approx(0.02 * math.sqrt(10.0) / 11.0, rel=1e-12)
    assert dm["table"]["steel"]["bare"] == 0.003
    assert dm["f17_unknown_material"].startswith("ValueError: material must be one of")
    assert dm["f17_unknown_joint"].startswith("ValueError: joint_type must be one of")


def test_committed_damping_matches_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_damping_oracle(data)


def test_api_replay_damping_matches_hand_values():
    assert_damping_oracle(builder().calculate())


def test_wrong_damping_value_fails_oracle():
    data = builder().calculate()
    data["damping"]["beta"] *= 1.001
    with pytest.raises(AssertionError):
        assert_damping_oracle(data)


def test_report_records_revision_i_and_f17_f19():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F17, fixed (revision I).</b>", "<b>F18, fixed (revision I).</b>",
                   "<b>F19, open (revision I).</b>", "Table 9.", "Table 10.",
                   "Revision I: damping", "<td>I</td>"):
        assert marker in text


def assert_correction_oracle(data):
    """Revision J, response_correction: fitted line, angles and utilisation by hand."""
    rk = data["correction"]
    close(rk["fit_up"]["upper"]["scale"], 1.2)
    close(rk["fit_up"]["upper"]["bias"], 0.1)
    close(rk["fit_up"]["lower"]["scale"], 0.8)
    close(rk["fit_up"]["lower"]["bias"], 0.0)
    up, down = rk["up"], rk["down"]
    close(up["raw_deg"], 1.5)
    close(up["corrected_deg"], 1.2 * 1.5 + 0.1)
    close(up["decision_deg"], 1.9)
    close(up["utilisation"], max(1.9 / 2.0, (1.9 + 0.5) / 4.0))
    close(down["corrected_deg"], 0.8 * 1.5)
    close(down["decision_deg"], 1.5)
    close(down["utilisation"], max(1.5 / 2.0, (1.5 + 0.5) / 4.0))
    for key, raw in (("seven_pairs", 1.5), ("out_of_domain", 2.5)):
        assert rk[key]["status"] == "escalate"
        close(rk[key]["corrected_deg"], raw)
        close(rk[key]["decision_deg"], raw)
    assert up["status"] == down["status"] == "active"
    close(rk["f20_minus_one_deg"], 0.5)
    assert rk["f21_zero_limit"].startswith("ValueError: fj_max_limit_deg")
    assert rk["f21_nan_limit"].startswith("ValueError: fj_max_limit_deg")


def test_committed_correction_matches_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_correction_oracle(data)


def test_api_replay_correction_matches_hand_values():
    assert_correction_oracle(builder().calculate())


def test_wrong_correction_value_fails_oracle():
    data = builder().calculate()
    data["correction"]["up"]["utilisation"] *= 1.001
    with pytest.raises(AssertionError):
        assert_correction_oracle(data)


def test_report_records_revision_j_and_f20_f21():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F20, fixed (revision J).</b>", "<b>F21, fixed (revision J).</b>",
                   "Table 11.", "Revision J: response correction", "<td>J</td>"):
        assert marker in text


def assert_conductor_oracle(data):
    """Revision K, conductor_response: beta, M0, analytic peak and profile by hand."""
    cd = data["conductor"]
    close(cd["beta_per_m"], (4.0e5 / (4.0 * 1.0e9)) ** 0.25)
    close(cd["beta_per_m"], 0.1)
    close(cd["stand_off_moment_nm"], 100.0e3 * 5.0)
    bx = math.atan(0.5)
    close(cd["peak_x_m"], bx / 0.1)
    close(cd["peak_moment_nm"], math.exp(-bx) * (500.0e3 * (math.cos(bx) + math.sin(bx))
                                                 + 1.0e6 * math.sin(bx)))
    assert cd["grid_max_moment_nm"] <= cd["peak_moment_nm"]
    assert 0.0 <= cd["grid_shortfall_pct"] < 0.05
    close(cd["soil_only_peak_nm"], math.exp(-math.pi / 4.0) * math.sin(math.pi / 4.0) * 1.0e6)
    close(cd["peak_ratio"], cd["peak_moment_nm"] / cd["soil_only_peak_nm"])
    close(cd["profile"][0]["moment_nm"], 500.0e3)
    x = 10.0
    close(cd["profile"][2]["moment_nm"], math.exp(-1.0) * (500.0e3 * (math.cos(1.0) + math.sin(1.0))
                                                           + 1.0e6 * math.sin(1.0)))
    for key in ("f22_large_beta", "f22_zero_beta", "f22_moment_overflow"):
        assert cd[key].startswith("ValueError:"), cd[key]
    assert x == cd["profile"][2]["x_m"]


def test_committed_conductor_matches_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_conductor_oracle(data)


def test_api_replay_conductor_matches_hand_values():
    assert_conductor_oracle(builder().calculate())


def test_wrong_conductor_value_fails_oracle():
    data = builder().calculate()
    data["conductor"]["peak_moment_nm"] *= 1.001
    with pytest.raises(AssertionError):
        assert_conductor_oracle(data)


def test_report_records_revision_k_and_f22_f23():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F22, fixed (revision K).</b>", "<b>F23, fixed (revision K).</b>",
                   "Table 12.", "Revision K: conductor moment", "<td>K</td>"):
        assert marker in text


def revision_k_history_pct(entries):
    """The grid shortfall the revision K history line prints, as text."""
    (entry,) = [c for c in entries if c["revision"] == "K"]
    found = re.findall(r"reads (\d+\.\d+) % below it", entry["change"])
    assert len(found) == 1, entry["change"]
    return found[0]


def test_revision_k_history_shortfall_matches_results():
    """After-merge read of #7698: the K history line printed 0.027 %; the value rounds to 0.026 %."""
    cd = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["conductor"]
    shortfall = 100.0 * (cd["peak_moment_nm"] - cd["grid_max_moment_nm"]) / cd["peak_moment_nm"]
    close(round(shortfall, 9), cd["grid_shortfall_pct"])
    assert f"{shortfall:.3f}" == "0.026"
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    assert revision_k_history_pct(changes) == f"{cd['grid_shortfall_pct']:.3f}"
    assert revision_k_history_pct(builder().CHANGES) == f"{cd['grid_shortfall_pct']:.3f}"
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "0.027 %" not in text


def assert_capacity_oracle(data):
    """Revision L, conductor_capacity: overburden, averaged Su, friction, Q(t) and Matlock by hand."""
    cc = data["capacity"]
    close(cc["sv_kpa"][-1], 6.0 * 60.0)
    close(cc["su_avg_kpa"][-1], 2.0 + 0.75 * 60.0)
    close(cc["friction_kpa"][-1], 0.5 * (92.0 / 360.0) ** -0.5 * 92.0)
    close(cc["q0_kn"], 0.8 * 1250.0)
    set_up = 0.055 * 47.0 * math.pi * 0.9144 * 60.0
    close(cc["jetted"][0]["q_kn"], 1000.0)
    close(cc["jetted"][1]["q_kn"], 1000.0 + 2.0 * set_up)
    close(cc["jetted"][2]["q_kn"], 1000.0 + 3.0 * set_up)
    close(cc["f27_below_0_01_day_kn"], 1000.0 - set_up)
    close(cc["matlock"][0]["ultimate_kpa"], 15.0 + 12.0 + 0.5 * 5.0 * 2.0 / 0.9144)
    close(cc["matlock"][1]["ultimate_kpa"], 9.0 * 17.0)
    for key in ("f24_huge_integer", "f25_boolean_length", "f25_minus_inf_length",
                "f26_negative_width", "f26_negative_diameter"):
        assert cc[key].startswith("ValueError:"), cc[key]


def test_committed_capacity_matches_hand_values():
    assert_capacity_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_capacity_matches_hand_values():
    assert_capacity_oracle(builder().calculate())


def test_wrong_capacity_value_fails_oracle():
    data = builder().calculate()
    data["capacity"]["jetted"][1]["q_kn"] *= 1.001
    with pytest.raises(AssertionError):
        assert_capacity_oracle(data)


def test_report_records_revision_l_and_f24_f27():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F24, fixed (revision L, by #7712).</b>", "<b>F25, fixed (revision L).</b>",
                   "<b>F26, fixed (revision L).</b>", "<b>F27, open (revision L).</b>",
                   "Table 13.", "Table 14.", "Revision L: conductor capacity", "<td>L</td>"):
        assert marker in text


def assert_operability_oracle(data):
    """Revision M, operability: Hs limit, fraction and watch circle by hand."""
    om = data["operability"]
    close(om["hs_limit_m"], 2.0 / 0.8)
    close(om["fraction"], 3.0 / 5.0)
    close(om["watch_circle_m"], 0.05 * 1500.0)
    assert [r["operable"] for r in om["rows"]] == [True, True, True, False, False]
    assert "at least one sea state" in om["f30_empty_scatter"]
    for key in ("f28_nan_entry", "f28_negative_entry", "f28_boolean_entry",
                "f29_hs_limit_overflow", "f29_watch_circle_overflow", "f30_empty_scatter"):
        assert om[key].startswith("ValueError:"), om[key]


def test_committed_operability_matches_hand_values():
    assert_operability_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_operability_matches_hand_values():
    assert_operability_oracle(builder().calculate())


def test_wrong_operability_value_fails_oracle():
    data = builder().calculate()
    data["operability"]["hs_limit_m"] *= 1.001
    with pytest.raises(AssertionError):
        assert_operability_oracle(data)


def test_report_records_revision_m_and_f28_f31():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F28, fixed (revision M).</b>", "<b>F29, fixed (revision M).</b>",
                   "<b>F31, open (revision M).</b>",
                   "Table 15.", "Revision M: operability", "<td>M</td>"):
        assert marker in text


def test_report_records_revision_n_f30_fixed():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F30, fixed (revision N).</b>", "<td>N</td>"):
        assert marker in text
    assert "<b>F30, open" not in text


def assert_screening_oracle(data):
    """Revision O, operability_screening: verdict band uc x (1 -/+ eps) by hand."""
    sg = data["screening"]
    lights = []
    for r in sg["rows"]:
        lo, hi = r["uc"] * (1 - r["eps"]), r["uc"] * (1 + r["eps"])
        lights.append("ESCALATE" if lo <= 1.0 <= hi else ("OPERABLE" if r["uc"] <= 1.0 else "INOPERABLE"))
    assert [r["light"] for r in sg["rows"]] == lights == ["OPERABLE", "ESCALATE"]
    assert sg["node_direct_uc"] == pytest.approx(sg["node_atlas_uc"], rel=1e-12)
    assert sg["negative_offset_light"] == "ESCALATE"
    for key in ("f32_boolean_offset", "f32_string_current", "f32_boolean_depth",
                "f33_negative_current", "f34_zero_length", "f34_offset_overflow"):
        assert sg[key].startswith("ValueError:"), sg[key]


def test_committed_screening_matches_hand_values():
    assert_screening_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_screening_matches_hand_values():
    assert_screening_oracle(builder().calculate())


def test_wrong_screening_value_fails_oracle():
    data = builder().calculate()
    data["screening"]["rows"][0]["uc"] = 1.0
    with pytest.raises(AssertionError):
        assert_screening_oracle(data)


def test_report_records_revision_o_and_f32_f34():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F32, fixed (revision O).</b>", "<b>F33, fixed (revision O).</b>",
                   "<b>F34, fixed (revision O).</b>", "Table 16.",
                   "Revision O: operability screening", "<td>O</td>"):
        assert marker in text


@pytest.mark.parametrize("claim", ["no public index lists", "no public record confirms"])
def test_report_limits_source_claims_to_the_review(claim):
    for name in ("changes.json", "index.html"):
        assert claim not in (REPORT / name).read_text(encoding="utf-8")


def test_report_f19_marks_not_public_and_identity_as_assumed():
    """Revision S: 'not public' and the DeepStar test identity are assumptions."""
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    changes = (REPORT / "changes.json").read_text(encoding="utf-8")
    for body in (text, changes):
        assert "Neither is a public document" not in body
        assert "documents that are not public" not in body
        assert "same DeepStar test" not in body
    assert "Sec. 5.2 is not public" not in text

    def item(anchor, end="</li>"):
        start = text.index(anchor)
        return text[start:text.index(end, start)]

    f19 = item("<b>F19, open (revision I).</b>")
    f31 = item("<b>F31, open (revision M).</b>")
    rev_i = item("<p>Revision I adds <code>damping</code>.", "</p>")
    table3 = item("<td><code>damping.DAMPING_RATIOS</code></td>", "</tr>")
    for part in (f19, f31, rev_i, table3):
        assert "assumed not public" in part, part[:80]
    assert "link is not established" in f19
    assert "ISOPE 2012" in f19
    assert "assumed to be the test the document number cites" in f19
    # The changes panel repeats the citation and cannot establish what section 9 says.
    s9 = item('<h2 id="s9">', "</p>")
    assert "each ratio" in s9 and "buoyant" in s9
    assert "ISOPE 2012" in s9 and "F19" in s9
    assert "assumed to be the test the document number cites" in s9
    assert "assumed to be the cited one" in rev_i
    ref = item("<li>[P] 2H Offshore")
    url = "https://2hoffshore.com/knowledge/drilling-riser-structural-damping-test"
    assert f'<a href="{url}">' in ref
    assert "assumed to be the test the document number cites" in ref
    history = json.loads(changes)
    (rev_i_entry,) = [c for c in history if c["revision"] == "I"]
    assert "assumed not public" in rev_i_entry["change"]
    (rev_s,) = [c for c in history if c["revision"] == "S"]
    assert "assumed not public" in rev_s["change"]
    assert "assumed to be the test the document number cites" in rev_s["change"]
    assert "<td>S</td>" in text


def assert_integrity_oracle(data):
    """Revision P, integrity: screens by hand on synthetic SI inputs."""
    ig = data["integrity"]
    close(ig["effective_tension_n"], 1000e3 - 2e3 * 300.0)
    close(ig["minimum_top_tension_n"], (2e3 * 300.0 + 50e3) * 1.2)
    close(ig["collapse_pressure_pa"], 2.0 * 207e9 * (0.025 / 0.5) ** 3 / (1.0 - 0.3 ** 2))
    close(ig["tensile_utilization"], 400e3 / (0.04 * 500e6))
    close(ig["bending_moment_nm"], 500e3 * 2.0)
    close(ig["combined_utilization"], 400e3 / 1000e3 + 1000e3 / 4000e3)
    close(ig["annual_damage"], 1e5 / 1e7 + 2e4 / 4e6)
    close(ig["life_years"], 1.0 / (1e5 / 1e7 + 2e4 / 4e6))
    for key in ("f37_boolean_w_sub", "f38_moment_overflow", "f39_collapse_overflow",
                "f40_tensile_overflow", "f40_combined_overflow", "f41_boolean_n_f",
                "f41_text_n_f", "f41_missing_key", "f41_damage_overflow"):
        assert ig[key].startswith("ValueError:"), ig[key]


def test_committed_integrity_matches_hand_values():
    assert_integrity_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_integrity_matches_hand_values():
    assert_integrity_oracle(builder().calculate())


def test_wrong_integrity_value_fails_oracle():
    data = builder().calculate()
    data["integrity"]["combined_utilization"] = 0.6
    with pytest.raises(AssertionError):
        assert_integrity_oracle(data)


def test_report_records_revision_p_and_f37_f41():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F37, fixed (revision P).</b>", "<b>F38, fixed (revision P).</b>",
                   "<b>F39, fixed (revision P).</b>", "<b>F40, fixed (revision P).</b>",
                   "<b>F41, fixed (revision P).</b>", "Table 17.",
                   "Revision P: integrity", "<td>P</td>"):
        assert marker in text


def assert_operations_envelope_oracle(data):
    """Revision Q, operations_envelope: ABS 2017 Eqs. (3.1), (3.2) and St U / D by hand."""
    oe = data["operations_envelope"]
    g = 9.80665
    sub = 480.0 * g * (1.0 - 1025.0 / 7850.0)
    steel = sub * 999.0 + 480.0 * g
    lift = 0.9 * sub * 999.0
    bore = math.pi / 4.0 * (0.5334 - 2 * 0.022225) ** 2 + 0.0286
    mud = bore * g * (1440.0 * 1024.0 - 1025.0 * 999.0)
    ring = 1.05 * steel - 0.96 * lift + mud
    close(oe["steel_weight_n"], steel)
    close(oe["foam_lift_n"], lift)
    close(oe["mud_term_n"], mud)
    close(oe["slip_ring_minimum_n"], ring)
    close(oe["vertical_minimum_n"], ring * 6 / 5)
    close(oe["setting_minimum_n"], ring * 6 / 5 / 0.95)
    close(oe["shedding_bare_hz"], 0.2 * 1.0 / 0.5)
    close(oe["shedding_foam_hz"], 0.2 * 0.5 / 1.2446)
    for key in ("f35_fractional_failed", "f35_nan_mud", "f36_nan_speed", "f36_boolean_diameter",
                "f42_nan_length", "f42_boolean_length", "f42_nan_depth", "f42_negative_drill_floor",
                "f43_budget_overflow", "f44_thick_wall", "f44_nan_diameter", "f44_boolean_mass",
                "f45_nan_depth", "f45_nan_ratio"):
        assert oe[key].startswith("ValueError:"), oe[key]


def test_committed_operations_envelope_matches_hand_values():
    assert_operations_envelope_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_operations_envelope_matches_hand_values():
    assert_operations_envelope_oracle(builder().calculate())


def test_wrong_operations_envelope_value_fails_oracle():
    data = builder().calculate()
    data["operations_envelope"]["setting_minimum_n"] *= 1.001
    with pytest.raises(AssertionError):
        assert_operations_envelope_oracle(data)


def test_report_records_revision_q_and_f35_f36_f42_f43():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F35, fixed (revision Q).</b>", "<b>F36, fixed (revision Q).</b>",
                   "<b>F42, fixed (revision Q).</b>", "<b>F43, fixed (revision Q).</b>",
                   "Table 18.", "Revision Q: operations envelope", "<td>Q</td>"):
        assert marker in text


def test_report_records_revision_r_and_f44_f45_fixed():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<b>F44, fixed (revision R).</b>", "<b>F45, fixed (revision R).</b>",
                   "<td>R</td>"):
        assert marker in text
    assert "F44, open" not in text and "F45, open" not in text


def test_atlas_configuration_sources_and_stackup_lookup():
    from digitalmodel.drilling_riser.operability_screening import atlas_configuration

    config = atlas_configuration("rsu_a__drilling")
    assert (config["smys_pa"], config["youngs_modulus_pa"]) == (448e6, 207e9)
    assert atlas_configuration("rsu_a__bogus") == config
    assert atlas_configuration("unknown__drilling") == {}
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    row = html.split("operability_screening.atlas_configuration", 1)[1].split("</tr>", 1)[0]
    assert "RiserSection defaults" in row and "unknown stack-up" in row


def _item(text, anchor):
    start = text.index(anchor)
    return text[start:text.index("</li>", start)]


def _slip_ring_kn(length_m, seawater=1025.0, drill_floor_m=25.0):
    """ABS 2017 Eq. (3.2) slip-ring tension by hand for the revision Q foam string [kN]."""
    g = 9.80665
    sub = 480.0 * g * (1.0 - seawater / 7850.0)
    wet = 1017.0 - 18.0
    steel = sub * wet + 480.0 * g * (length_m - wet)
    lift = 0.9 * sub * wet
    bore = math.pi / 4.0 * (0.5334 - 2 * 0.022225) ** 2 + 0.0286
    mud = bore * g * (1440.0 * (1017.0 + drill_floor_m - 18.0) - seawater * wet)
    return (1.05 * steel - 0.96 * lift + mud) / 1e3


def test_report_f42_distinguishes_pre_fix_outcomes():
    """Revision T: F42 pre-fix outcomes were NaN, inf or finite, not all NaN."""
    # Hand values: base 1,000 m string; True read as 1 m adds 501 m of dry steel,
    # 1.05 * 480 * 9.80665 * 501 = 2,476.218 kN; a -2,000 m drill floor.
    base, boolean, floor = _slip_ring_kn(1000.0), _slip_ring_kn(1501.0), _slip_ring_kn(1000.0, drill_floor_m=-2000.0)
    assert (round(base, 3), round(boolean, 3), round(floor, 3)) == (1721.464, 4197.682, -4465.803)
    assert round(_slip_ring_kn(1000.0, seawater=-1.0), 3) == 4010.606
    # The current API with an explicit 1 m joint gives the boolean-as-1 tension.
    from digitalmodel.drilling_riser import operations_envelope as oe
    d = builder().OPENV
    foam = oe.JointType("foam", d["outer_diameter_m"], d["wall_thickness_m"], d["dry_mass_kg_m"],
                        d["drag_diameter_m"], d["drag_coefficient"], d["foam_lift_fraction"],
                        d["auxiliary_bore_area_m2"])
    s = oe.RiserString(joints=((foam, 1.0), (foam, 1500.0)), water_depth_m=1017.0,
                       lower_flex_joint_height_m=18.0, drill_floor_height_m=25.0)
    got = oe.minimum_tension(s, 1440.0, tensioners=6, failed=1, reduction_factor=0.95)
    assert got.slip_ring_minimum_n / 1e3 == pytest.approx(boolean, rel=1e-12)
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    item = _item(text, "<b>F42, fixed (revision Q).</b>")
    for value in (boolean, base, floor):
        assert f"{value:,.3f} kN" in item
    assert "returned NaN tensions" not in item
    changes = (REPORT / "changes.json").read_text(encoding="utf-8")
    for body in (text, changes):
        assert "minimum_tension then returned NaN." not in body
        assert f"{boolean:,.3f} kN" in body


def test_report_f36_records_zero_frequency_for_infinite_diameter():
    """Revision T: before #8275 St U / D gave 0.0 Hz for an infinite diameter."""
    assert 0.2 * 1.0 / math.inf == 0.0
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    item = _item(text, "<b>F36, fixed (revision Q).</b>")
    assert "a silent 0.0 Hz for an infinite diameter" in item
    assert "NaN or inf for a NaN or infinite speed or diameter" not in text


def test_report_revision_q_states_the_current_profile_checks_it_had():
    """Revision T: CurrentProfileShape checked lengths and order at revision Q."""
    from digitalmodel.drilling_riser import operations_envelope as oe
    for depths, ratios in (((0.0, 1.0), (1.0,)), ((1.0, 0.0), (1.0, 0.0)), ((0.0,), (1.0,))):
        with pytest.raises(ValueError):
            oe.CurrentProfileShape("c", depths, ratios)
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    changes = (REPORT / "changes.json").read_text(encoding="utf-8")
    for body in (text, changes):
        assert "CurrentProfileShape check no inputs" not in body
        assert "CurrentProfileShape</code> checked no inputs" not in body
        assert "at least two entries and increasing depths" in body
    assert "<td>T</td>" in text


def test_slip_ring_oracle_cites_abs_eq_3_2():
    """ABS 2017 Sec. 3: Eq. (3.1) is the top tension T_MIN, Eq. (3.2) the slip-ring T_SRmin."""
    assert "Eq. (3.2) slip-ring tension" in _slip_ring_kn.__doc__
    assert "Eq. (3.1)" not in _slip_ring_kn.__doc__


@pytest.mark.parametrize("ratios", [(1.0, False), (1.0, np.False_), (1.0, math.nan)])
def test_current_profile_refuses_boolean_and_nan_ratios(ratios):
    """Revision T: revision Q read ratios 1.0 and False as 1.0 and 0.0 (0.0 at 10 m)."""
    from digitalmodel.drilling_riser import operations_envelope as oe
    with pytest.raises(ValueError):
        oe.CurrentProfileShape("c", (0.0, 10.0), ratios)


def test_report_revision_t_states_missing_type_checks():
    """Revision T: revision Q lacked checks for non-finite values and invalid types."""
    assert float(np.interp(10.0, (0.0, 10.0), (1.0, False))) == 0.0
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    changes = (REPORT / "changes.json").read_text(encoding="utf-8")
    for body in (text, changes):
        assert "only finiteness was missing" not in body
        assert "but not finiteness." not in body
        assert "lacked checks for non-finite values and invalid types" in body
        assert "ratios 1.0 and False gave 0.0 at 10 m" in body
    assert "ratios 1.0 and False were used as 1.0 and 0.0, giving 0.0 at 10 m" in _item(
        text, "<b>F45, fixed (revision R).</b>")


def test_report_f36_and_f42_state_boolean_outcomes_by_input():
    """Revision T: before #8275 only True speeds and diameters were read as 1.0."""
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    f36 = _item(text, "<b>F36, fixed (revision Q).</b>")
    assert "read booleans as 1.0" not in f36
    assert "<code>False</code> speed as 0.0 (0.0 Hz)" in f36
    assert "<code>False</code> diameter was refused" in f36
    assert "<code>True</code> Strouhal number raised <code>TypeError</code>" in f36
    # (True, 1500.0) with True read as 1 m is 1 + 1,500 = 1,501 m of string.
    assert "made a 1,501 m string" in _item(text, "<b>F42, fixed (revision Q).</b>")
    changes = (REPORT / "changes.json").read_text(encoding="utf-8")
    assert "True and 1,500 m, a 1,501 m string" in changes


def test_wireline_setting_includes_failure_allowance_once():
    data = builder().calculate()
    rig = data["inputs"]["rig"]
    assert rig["tensioner_type"] == "wireline" and rig["n_tension_wires"] == 6
    mud18 = data["mud_sweep"][4]
    close(mud18["utilization"], 3742 / (6 * 150 * KIPS_TO_KN))
    assert mud18["verdict"] == "PASS"
    assert data["mud_sweep"][5]["verdict"] == "EXCEEDS"
