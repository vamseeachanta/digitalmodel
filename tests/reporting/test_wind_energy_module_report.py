# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7852)."""

import hashlib
import importlib.util
import json
from math import gamma, log, pi
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_wind_energy_module_report.py"
REPORT = ROOT / "docs/reports/modules/wind_energy"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("wind_energy_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=1e-10):
    assert actual == pytest.approx(expected, rel=rel, abs=1e-12)


def assert_oracle(data):
    close(data["air_density_kg_m3"], 101325.0 / (287.05 * 288.15))
    close(data["air_density_cold_kg_m3"], 100000.0 / (287.05 * 278.15))
    expo = 9.80665 / (287.05 * 0.0065) - 1.0
    close(data["air_density_at_hub_kg_m3"], 1.225 * (1.0 - 0.0065 * 150.0 / 288.15) ** expo)
    close(data["power_law_ms"], 10.0 * 15.0 ** 0.14)
    close(data["log_law_ms"], 10.0 * log(150.0 / 0.0002) / log(10.0 / 0.0002))
    # Series 4..12: mean 8, population variance 8.
    m = data["weibull_moments"]
    close(m["A_ms"] * gamma(1.0 + 1.0 / m["k"]), 8.0, rel=1e-9)
    close(m["A_ms"] ** 2 * gamma(1.0 + 2.0 / m["k"]) - 64.0, 8.0, rel=1e-9)
    u = [4.0, 6.0, 8.0, 10.0, 12.0]
    k, a = data["weibull_mle"]["k"], data["weibull_mle"]["A_ms"]
    uk = [x ** k for x in u]
    score = sum(p * log(x) for p, x in zip(uk, u)) / sum(uk) - 1.0 / k - sum(map(log, u)) / 5
    assert abs(score) < 1e-10
    close(a, (sum(uk) / 5) ** (1.0 / k), rel=1e-10)
    assert data["sector_frequencies"] == pytest.approx([0.6, 0.2] + [0.0] * 5 + [0.2] + [0.0] * 4)
    assert data["joint_frequency"] == [[0.25, 0.0, 0.0], [0.0, 0.25, 0.25],
                                       [0.0, 0.25, 0.0], [0.0, 0.0, 0.0]]
    c = data["curve"]
    close(c["rotor_area_m2"], pi * 80.0 ** 2 / 4.0)
    close(c["power_kw"], 850.0)
    close(c["ct"], 0.75)
    close(c["thrust_kn"], 0.5 * 1.225 * pi * 1600.0 * 0.75 * 7.5 ** 2 / 1000.0)
    close(c["aep_series_mwh"], 587.5 * 8760.0 / 1000.0)
    v_eq = 10.0 * (1.1 / 1.225) ** (1.0 / 3.0)
    close(c["site_power_at_10_kw"], 200.0 + (v_eq - 5.0) / 5.0 * 1300.0)
    # F3: listed cut-in is 5 m/s although power(4) = 100 kW.
    assert (c["cut_in_ms"], c["power_below_listed_cut_in_kw"]) == (5.0, 100.0)
    for p in data["shear_sweep"]:
        close(p["hub_A_ms"], 8.0 * 8.0 ** p["alpha"])


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_weibull_energy_matches_independent_quadrature():
    b = builder()
    data = b.calculate()
    close(data["curve"]["aep_weibull_hub_mwh"], b.quadrature_energy_mwh(data), rel=1e-5)


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["curve"]["thrust_kn"] *= 1.001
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


def test_sector_seven_boundaries():
    from digitalmodel.wind_energy.resource import sector_index

    # Sector 7 is centred at 7 x 30 degrees with a half-width of 15 degrees.
    assert sector_index([190, 195, 220, 225]).tolist() == [6, 7, 7, 8]
    assert "sector 7 [195&deg;, 225&deg;)" in (REPORT / "index.html").read_text(encoding="utf-8")
