# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7861)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_pump_down_module_report.py"
REPORT = ROOT / "docs/reports/modules/pump_down"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
IN2 = 0.0254**2  # m² per in², 1 in = 0.0254 m exactly


def builder():
    spec = importlib.util.spec_from_file_location("pump_down_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-9, abs=1e-12)


def hand(rate, position):
    """Closed form for the synthetic stage: casing ID 4 in, plug OD 3 in, water
    1000 kg/m³, K 2, mu 0.30, e 0.12, BHA 2000 N, cable 3 N/m, vertical 3000 m,
    EA 5e6 N, weak point 40 000 N; 90-degree lateral, zero heel tension."""
    ac, ab = math.pi * 16 / 4 * IN2, math.pi * (16 - 9) / 4 * IN2
    load = 0.30 * 1.12 * (2000 + 3 * position)
    static = 2.0 * 1000 * (rate / ab) ** 2 * ac / 2
    stall = load >= static
    sigma = 1.0 if stall else math.sqrt(load / static)
    speed = 0.0 if stall else rate / ac * (1 - sigma)
    vb = (rate - speed * ac) / ab
    head = 0.30 * 1.12 * 3 * position
    return {
        "beta": 7 / 16, "resisting_force_N": load, "static_driving_force_N": static,
        "line_speed_m_s": speed, "slip_fraction": sigma, "stall": stall,
        "bypass_velocity_m_s": vb, "pressure_drop_Pa": 2.0 * 1000 * vb**2 / 2,
        "driving_force_N": 2.0 * 1000 * vb**2 / 2 * ac,
        "surface_tension_N": 3 * 3000, "cable_head_tension_N": head,
        "max_tension_N": max(9000, head),
        "weak_point_margin_N": 40000 - max(9000, head),
        "stretch_m": (0.5 * 9000 * 3000 + 0.5 * head * position) / 5e6,
    }


def assert_row(row, expected):
    for key, value in expected.items():
        if key == "stall":
            assert row[key] is value
        else:
            close(row[key], value)


def assert_oracle(data):
    i = data["inputs"]
    assert (i["casing_id_in"], i["plug_od_in"], i["density_kg_m3"]) == (4.0, 3.0, 1000.0)
    assert (i["k"], i["mu"], i["eccentricity"]) == (2.0, 0.30, 0.12)
    assert (i["buoyed_bha_weight_N"], i["buoyed_cable_weight_N_m"]) == (2000.0, 3.0)
    assert (i["vertical_length_m"], i["cable_axial_stiffness_N"], i["weak_point_N"]) == (
        3000.0, 5.0e6, 40000.0)
    g = data["geometry"]
    close(g["casing_area_m2"], math.pi * 4 * IN2)
    close(g["plug_area_m2"], math.pi * 9 / 4 * IN2)
    close(g["bypass_area_m2"], math.pi * 7 / 4 * IN2)
    close(g["beta"], 7 / 16)
    assert data["drift"]["api_drift_in"] == pytest.approx(3.875, abs=1e-12)
    assert data["drift"]["runnable_plug"] is True
    assert data["drift"]["runnable_tight_tool"] is False
    w = data["worked"]
    assert_row(w, hand(i["worked_rate_m3_s"], i["worked_position_m"]))
    # Moving balance: the driving force at the solved speed equals the load.
    close(w["driving_force_N"], w["resisting_force_N"])
    assert w["line_speed_m_s"] == pytest.approx(3.5698, abs=5e-4)
    rows = iter(data["table"])
    for rate in i["rates_m3_s"]:
        for position in i["lateral_positions_m"]:
            assert_row(next(rows), hand(rate, position))
    assert next(rows, None) is None


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["line_speed_m_s"] *= 1.001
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


def test_figure_stops_at_static_force_balance():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    stall = (hand(0.04, 0)["static_driving_force_N"] - 672) / 1.008
    assert f"stalls at {stall:.2f} m" in page
    speed = hand(0.04, 100)["line_speed_m_s"]
    assert f"98.0,{170 - 140 * speed / 15:.1f}" in page
    # At stall and at the next table point (500 m) the line is on the axis.
    assert f"{70 + 560 * stall / 2000:.1f},170.0 210.0,170.0" in page


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text


def test_report_folder_is_listed_in_the_module_index():
    # docs/reports/modules is the index since #8157; the folder must hold index.html.
    assert (ROOT / "docs/reports/modules/pump_down/index.html").is_file()
