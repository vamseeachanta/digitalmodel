# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7102)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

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
    capacity = 5 * 150.0 * KIPS_TO_KN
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
    close(w["effective_tension_kn"], 2662.0 - 500.0 * 0.5)
    close(w["barlow_wall_mm"], 10.0 * 533.4 * 1.5 / (2 * 552.0))
    assert round(w["barlow_wall_mm"], 3) == 7.247
    assert w["f1_negative_n_fail"].startswith("ValueError") and "n_fail" in w["f1_negative_n_fail"]
    assert w["f1_negative_demand"].startswith("ValueError")
    assert w["f2_fractional_n_fail"].startswith("ValueError")
    close(w["f3_depth_share_1_5_kn"], -200.0)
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


def assert_tool_oracle(data):
    """Revision E: tool_passage by hand (450.0 mm tool, 480.0 mm bore)."""
    t = data["tool"]
    close(t["clearance_mm"], (480.0 - 450.0) / 2)
    close(t["minimum_id_mm"], 450.0 + 2 * 12.7)
    close(t["spacing_m"], 1.2 + 9.0 + 1.5)
    close(t["spacing_zero_margin_m"], 1.2 + 9.0)
    for p in t["sweep"]:
        close(p["clearance_mm"], (480.0 - p["tool_od_mm"]) / 2)
    assert t["sweep"][-1]["clearance_mm"] < 0  # F11, open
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
    close(h["budget"]["net_upstroke_m"], 5.65 - 2.5)
    close(h["stop_margin_m"], 5.0 - 3.15)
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
