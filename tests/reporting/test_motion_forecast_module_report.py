# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7107)."""

import cmath
import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_motion_forecast_module_report.py"
REPORT = ROOT / "docs/reports/modules/motion_forecast"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
G = 9.80665


def builder():
    spec = importlib.util.spec_from_file_location("motion_forecast_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=1e-12):
    assert actual == pytest.approx(expected, rel=rel, abs=1e-12)


def assert_oracle(data):
    i = data["inputs"]
    assert (i["amplitude_m"], i["period_s"], i["asset_location_m"]) == (0.5, 10.0, [50.0, 0.0])
    assert (i["horizon_s"], i["dt_s"]) == (60.0, 0.2)
    w = 2.0 * math.pi / 10.0
    k = w * w / G
    close(data["omega_rad_s"], w)
    close(data["wavenumber_deep_per_m"], k)
    kh = data["wavenumber_finite_depth_per_m"]
    assert G * kh * math.tanh(kh * 20.0) == pytest.approx(w * w, rel=1e-9)
    assert data["wavenumber_finite_depth_per_m"] > k  # finite depth shortens the wave
    # Fixture RAO at 10 s, 0 deg: heave 0.80 at 30 deg, pitch 1.5 deg/m at 90 deg.
    close(data["rao_heave"]["amplitude"], 0.80)
    close(data["rao_heave"]["phase_deg"], 30.0)
    close(data["rao_pitch"]["amplitude_deg_per_m"], 1.5)
    close(data["rao_pitch"]["phase_deg"], 90.0)
    # Propagated 50 m down-wave: phase -k x 50.
    close(data["heave_at_t0_m"], 0.5 * 0.80 * math.cos(-k * 50.0 + math.radians(30.0)), rel=1e-9)
    close(data["pitch_at_t0_deg"], 0.5 * 1.5 * math.cos(-k * 50.0 + math.radians(90.0)), rel=1e-9)
    c = data["criterion"]
    assert (c["key"], c["caution"], c["limit"], c["poi_offset_m"]) == ("crane_lift", 0.35, 0.5, [55.0, 0.0, 0.0])
    # Crane tip: z = heave - 55 x pitch (rad); velocity amplitude w |Z|.
    Z = 0.5 * (0.80 * cmath.exp(1j * math.radians(30.0)) - 55.0 * math.radians(1.5) * 1j)
    v_amp = w * abs(Z)
    close(v_amp, 0.392559, rel=2e-6)
    assert 0.35 < v_amp < 0.50
    # Sampled peak: at most the amplitude, at least the central-difference factor less one
    # sample of phase (2 pi dt / T = 0.126 rad, cos 0.992).
    peak = data["crane_tip_velocity_peak_ms"]
    assert v_amp * 0.99737 * math.cos(w * 0.2) <= peak <= v_amp
    psi = cmath.phase(Z) - k * 50.0
    t_caution = (-math.pi + math.asin(0.35 / v_amp) - psi) / w
    close(t_caution, 1.5202, rel=1e-4)
    d = data["decision"]
    assert d["state_now"] == "GO" and d["lead_time_to_no_go_s"] is None
    assert t_caution <= d["lead_time_to_caution_s"] <= t_caution + 0.2  # first sample after
    assert d["n_samples"] == 301
    # First sample: one-sided difference (F8), larger than the hand 0.05698 m/s.
    close(abs(v_amp * math.sin(psi)), 0.05698, rel=1e-3)
    assert d["current_value_ms"] == pytest.approx(0.08120, rel=1e-3)
    assert "outside the RAO grid" in data["rao_refusals"]["heading"]
    assert "outside the RAO grid" in data["rao_refusals"]["period"]
    sweep = {p["amplitude_m"]: p for p in data["amplitude_sweep"]}
    for a, p in sweep.items():
        # Linear in amplitude; NO-GO is reached only above a = 0.5 / (v_amp / 0.5) = 0.637 m.
        close(p["peak_velocity_ms"], peak * a / 0.5, rel=1e-9)
        assert (p["lead_time_to_no_go_s"] is None) == (a < 0.5 / (v_amp / 0.5))
        assert (p["lead_time_to_caution_s"] is None) == (p["peak_velocity_ms"] <= 0.35)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["heave_at_t0_m"] *= 1.001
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
