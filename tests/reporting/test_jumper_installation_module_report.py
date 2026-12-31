# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#8000)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_jumper_installation_module_report.py"
REPORT = ROOT / "docs/reports/modules/jumper_installation"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
G, RHO = 9.80665, 1025.0


def builder():
    spec = importlib.util.spec_from_file_location("jumper_installation_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def hand(depth, hs):
    """Closed form for the synthetic jumper written out with numbers: L 20 m,
    span 16 m, 100 kg/m, 980.665 N/m in air, 500 N/m submerged, D 0.25 m,
    I 5e-5 m^4, SMYS 450 MPa, E 200 GPa, rigging 1000 kg, SWL 100 te, MBL 200 te,
    RAO 0.5 m/m and the screen settings of the builder."""
    mass = 100.0 * 20.0 + 1000.0
    tp = 4.0 * math.sqrt(hs)
    lift = mass * 1.2 / 1000.0 / 100.0
    span = 0.5 * 16.0
    sigma = 980.665 * 1.2 * span**2 / 8.0 * 0.125 / 5e-5
    bending = sigma / (0.6 * 450e6)
    v_rel = 0.5 + math.pi * hs / tp
    area = 0.25 * 10.0
    slam = 0.5 * RHO * 3.0 * area * v_rel**2
    drag = 0.5 * RHO * 1.2 * area * 0.5**2
    splash = (mass * G + slam + drag) * 1.3 / (G * 1000.0) / 100.0
    static = 500.0 * 20.0 + 50.0 * depth + 1000 * G * (1 - RHO / 7850)
    added = RHO * math.pi / 4.0 * 0.25**2 * 20.0 * 1.0
    dynamic = (mass + added) * (2.0 * math.pi / tp) ** 2 * 0.5 * (hs / 2.0)
    lowering = (static + dynamic) / (G * 1000.0) / (0.85 * 200.0)
    q = 0.5 * RHO * 1.2 * 0.25 * 0.5**2
    deflection_mm = 5.0 * q * (0.28 * 16.0) ** 4 / (384.0 * 2e11 * 5e-5) * 1000.0
    return {
        "lift_off": lift, "in_air_bending": bending, "splash_zone": splash,
        "lowering": lowering, "tie_in": deflection_mm / 50.0,
    }, {"slam_kn": slam / 1000.0, "static_kn": static / 1000.0, "dynamic_kn": dynamic / 1000.0,
        "deflection_mm": deflection_mm, "tp_s": tp}


def assert_case(result, depth, hs):
    utils, parts = hand(depth, hs)
    for phase, value in utils.items():
        assert result["phase_utilisations"][phase] == pytest.approx(value, rel=1e-12), phase
    phases = result["phases"]
    assert phases["splash_zone"]["slamming_force_kn"] == pytest.approx(parts["slam_kn"], abs=5.0001e-3)
    assert phases["lowering"]["static_tension_kn"] == pytest.approx(parts["static_kn"], abs=5.0001e-3)
    assert phases["lowering"]["dynamic_load_kn"] == pytest.approx(parts["dynamic_kn"], abs=5.0001e-3)
    assert phases["tie_in"]["deflection_mm"] == pytest.approx(parts["deflection_mm"], abs=5.0001e-5)
    assert result["tp_s"] == pytest.approx(parts["tp_s"], abs=5.0001e-3)
    governing = max(utils, key=utils.get)
    assert result["governing_phase"] == governing
    assert result["overall_status"] == ("GO" if utils[governing] < 0.85 else "MARGINAL")


def assert_oracle(data):
    case = data["inputs"]["case"]
    assert (case["depth_m"], case["hs_m"]) == (1000.0, 2.0)
    assert_case(data["worked"], 1000.0, 2.0)
    assert data["worked"]["phases"]["lowering"]["static_tension_kn"] == pytest.approx(68.53, abs=1e-9)
    for hs, row in zip(data["inputs"]["sweep_hs_m"], data["hs_sweep"], strict=True):
        assert_case(row, 1000.0, hs)
    for depth, row in zip(data["inputs"]["sweep_depth_m"], data["depth_sweep"], strict=True):
        assert_case(row, depth, 2.0)


def test_lowering_dynamic_load_does_not_depend_on_hs():
    """Finding F8: with Tp = c sqrt(Hs), omega^2 Hs / 2 = 2 pi^2 / c^2."""
    dynamics = {round(hand(1000.0, hs)[1]["dynamic_kn"], 9) for hs in (1.0, 2.0, 3.0)}
    assert len(dynamics) == 1


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["phase_utilisations"]["in_air_bending"] *= 1.01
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


def test_figure_scale_recovers_both_series():
    import re

    module = builder()
    data = module.calculate()
    svg = module.render(data).split("<svg")[1].split("</svg>")[0]
    top = float(re.search(r'y="34">([0-9.]+)</text>', svg)[1])
    assert top == pytest.approx(max(hand(1000, hs)[0]["splash_zone"]
                                    for hs in data["inputs"]["sweep_hs_m"]) * 1.1, abs=5e-6)
    lines = re.findall(r'<polyline points="([^"]+)"', svg)
    for phase, line in zip(("lowering", "splash_zone"), lines, strict=True):
        for row, point in zip(data["hs_sweep"], line.split(), strict=True):
            y = float(point.split(",")[1])
            # Axis label to five decimals and ordinate to one decimal.
            assert top * (170 - y) / 140 == pytest.approx(
                row["phase_utilisations"][phase], abs=5e-6 + top * .05 / 140)


def test_bending_uses_the_same_air_mass_as_lift_off():
    from types import SimpleNamespace
    from digitalmodel.installation.jumper_installation.calculations import calc_phase_2_inair_bending

    b = builder()
    jumper = {"length_m": 60, "configuration": {"horizontal_span_m": 56}}
    common = {**b.COMMON, "weight_per_meter": {"air_n_per_m": 100}}
    result = calc_phase_2_inair_bending(jumper, common, SimpleNamespace(**b.SETTINGS))
    # Report H, simply supported span with mass per metre times standard gravity.
    ratio = 100 * 9.80665 * 1.2 * 28**2 / 8 * 0.125 / (5e-5 * 270e6)
    assert result["utilisation"] == pytest.approx(ratio, abs=5e-5)
    assert result["status"] == "FAIL"


def test_negative_lowering_speed_cannot_cancel_wave_velocity():
    from types import SimpleNamespace
    from digitalmodel.installation.jumper_installation.calculations import calc_phase_3_splash

    b = builder()
    config = SimpleNamespace(**{**b.SETTINGS, "v_lowering": -0.5})
    with pytest.raises(ValueError, match="v_lowering"):
        calc_phase_3_splash(b.JUMPER, b.COMMON, b.VESSEL, 2, config)


def test_bending_rejects_invalid_demand_even_with_rigging():
    from types import SimpleNamespace

    import numpy as np

    from digitalmodel.installation.jumper_installation.calculations import (
        calc_phase_2_inair_bending, run_single_case,
    )

    b = builder()
    jumper = {**b.JUMPER, "length_m": 60, "configuration": {"horizontal_span_m": 56}}
    config = SimpleNamespace(**b.SETTINGS)
    common = {**b.COMMON, "mass_per_meter": {"total_air_kg_per_m": np.int32(100)}}
    assert run_single_case(b.VESSEL, jumper, common, 1000, 2, config)["overall_status"] == "NO_GO"
    for bad in (0, -1, math.nan, math.inf, None, True, np.bool_(True), np.ma.masked,
                np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1j, "bad"):
        with pytest.raises((TypeError, ValueError), match="total_air_kg_per_m"):
            run_single_case(b.VESSEL, jumper, {**common, "mass_per_meter": {
                "total_air_kg_per_m": bad}}, 1000, 2, config)
        with pytest.raises((TypeError, ValueError), match="gravity_m_s2"):
            calc_phase_2_inair_bending(
                jumper, common, SimpleNamespace(**{**b.SETTINGS, "gravity_m_s2": bad})
            )
    with pytest.raises((KeyError, ValueError), match="total_air_kg_per_m"):
        calc_phase_2_inair_bending(jumper, {**common, "mass_per_meter": {}}, config)
