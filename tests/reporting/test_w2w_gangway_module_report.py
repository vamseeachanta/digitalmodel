# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7999)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import numpy as np
import pytest

TRAPEZOID = getattr(np, "trapezoid", None) or np.trapz  # numpy < 2 has trapz only
ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_w2w_gangway_module_report.py"
REPORT = ROOT / "docs/reports/modules/w2w_gangway"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("w2w_gangway_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=1e-12):
    assert actual == pytest.approx(expected, rel=rel, abs=1e-12)


def jonswap_moment(tp, order, cut, gamma=3.3):
    """Moment of a unit-Hs JONSWAP spectrum (Hasselmann et al. 1973 form), own quadrature."""
    wp = 2 * math.pi / tp
    w = np.linspace(0.01 * wp, 200 * wp, 400_001)
    sigma = np.where(w <= wp, 0.07, 0.09)
    shape = w**-5 * np.exp(-1.25 * (wp / w) ** 4) * gamma ** np.exp(
        -((w - wp) ** 2) / (2 * sigma**2 * wp**2))
    shape = shape * (1 / 16) / TRAPEZOID(shape, w)  # m0 = Hs^2 / 16 at Hs = 1 m
    keep = w <= cut * wp
    return float(TRAPEZOID((w**order * shape)[keep], w[keep]))


def assert_oracle(data):
    r = data["relative_rao_heading_0"]
    # Tip heave 1.1 - 20 * 0.01 = 0.9; minus target 0.4.
    close(r["z_m_per_m"], 0.5)
    close(r["sov_pitch_rad_per_m"], 0.01)
    assert abs(r["x_m_per_m"]) < 1e-12 and abs(r["y_m_per_m"]) < 1e-12
    short, long = data["limits"]
    # Heave: 0.55 / (2 * 0.5 * sqrt(1 / 16)) = 2.2 m.
    assert (long["tp_s"], long["criterion"]) == (12.0, "heave")
    close(long["hs_limit_m"], 2.2, rel=1e-9)
    # Velocity: 2 * sqrt(0.5^2 * m2) per metre of Hs against 0.46 m/s.
    assert (short["tp_s"], short["criterion"]) == (6.0, "velocity")
    # The module integrates to 8 wp (finding F7); the limit matches that cut-off.
    close(short["hs_limit_m"], 0.46 / math.sqrt(jonswap_moment(6.0, 2, 8)), rel=1e-3)
    assert 0.46 / math.sqrt(jonswap_moment(12.0, 2, 8)) > 2.2  # heave governs at 12 s
    # F7: m4 does not converge, so the acceleration limit falls with the cut-off.
    study = data["cutoff_study_tp_6s"]
    assert [c["cut_over_wp"] for c in study] == [8, 20, 60, 200]
    for c in study:
        close(c["velocity_hs_limit_m"], 0.46 / math.sqrt(jonswap_moment(6.0, 2, c["cut_over_wp"])), rel=1e-3)
        close(c["acceleration_hs_limit_m"], 3.0 / math.sqrt(jonswap_moment(6.0, 4, c["cut_over_wp"])), rel=1e-3)
    close(study[0]["velocity_hs_limit_m"], short["hs_limit_m"], rel=1e-3)
    acc = [c["acceleration_hs_limit_m"] for c in study]
    assert acc == sorted(acc, reverse=True) and acc[0] > 1.5 * acc[-1]
    # m2 scales as 1 / Tp^2: velocity-governed limits grow in proportion to Tp.
    for row in data["sweep"]:
        if row["criterion"] == "velocity":
            close(row["hs_limit_m"] / row["tp_s"], short["hs_limit_m"] / 6.0, rel=1e-6)
    # Scatter: operable cells 10 + 15 + 30 of 100.
    assert data["operable"] == [[True, True], [False, True], [False, False]]
    close(data["operability_pct"], 55.0)
    # Records at Hs 2 m: pass, pass, stop, stop, pass at 1.5 h each.
    p = data["persistence"]
    assert p["num_windows"] == 2
    close(p["max_window_hours"], 3.0)
    close(p["total_hours_below"], 4.5)
    # Inclination never governs. 20 * tan(10 degrees) / (0.7 * 0.5) = 10.08 m.
    assert all(row["criterion"] != "inclination" for row in data["sweep"])
    for row in data["sweep"]:
        assert row["hs_limit_m"] <= 2.2 * (1 + 1e-9)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["limits"][1]["hs_limit_m"] *= 1.001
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


def test_resultant_screen_distinguishes_rms_from_peaks():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "twice the vector RMS" in text
    assert "any correlation" in text
    assert "distribution of resultant peaks" in text
