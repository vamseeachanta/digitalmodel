# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7118)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_reservoir_module_report.py"
REPORT = ROOT / "docs/reports/modules/reservoir"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")

# [H] hand values for the synthetic log (depths 1000, 1001, 1002, 1004, 1006, 1007, 1008 m).
DZ = [0.5, 1.0, 1.5, 2.0, 1.5, 1.0, 0.5]
PHI = [0.08, 0.15, 0.20, 0.18, 0.12, 0.09, 0.22]
SW = [0.70, 0.50, 0.30, 0.40, 0.70, 0.50, 0.35]
VSH = [0.50, 0.30, 0.10, 0.20, 0.30, 0.60, 0.20]


def builder():
    spec = importlib.util.spec_from_file_location("reservoir_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-12)


def hand_summary(phi_min):
    net = [p >= phi_min and v <= 0.40 for p, v in zip(PHI, VSH)]
    pay = [n and s <= 0.60 for n, s in zip(net, SW)]
    h_net = sum(d for d, n in zip(DZ, net) if n)
    h_pay = sum(d for d, n in zip(DZ, pay) if n)
    mean = (lambda x: sum(d * v for d, v, n in zip(DZ, x, pay) if n) / h_pay) if h_pay else (lambda x: None)
    return {"gross": 8.0, "net": h_net, "pay": h_pay, "net_to_gross": h_net / 8.0,
            "pay_to_gross": h_pay / 8.0, "mean_porosity_pay": mean(PHI), "mean_sw_pay": mean(SW)}


def assert_summary(got, phi_min):
    for key, value in hand_summary(phi_min).items():
        if value is None:
            assert got[key] is None, key
        else:
            close(got[key], value)


def assert_oracle(data):
    w = data["worked"]
    ooip = 7758.0 * 1000.0 * 50.0 * 0.20 * 0.75 / 1.2
    close(w["ooip_stb"], ooip)
    assert w["ooip_stb"] == pytest.approx(48_487_500.0, rel=1e-12)
    close(w["recoverable_primary_stb"], ooip * 0.22)
    close(w["recoverable_secondary_stb"], ooip * 0.30)
    close(w["incremental_stb"], ooip * (0.30 - 0.22))
    for a, b in zip(w["sample_thickness_m"], DZ, strict=True):
        close(a, b)
    assert_summary(w["summary"], 0.10)
    close(w["summary"]["mean_porosity_pay"], 0.184)
    close(w["summary"]["mean_sw_pay"], 0.385)
    zones = [(z["top"], z["base"], z["thickness"]) for z in w["pay_zones"]]
    assert zones == [pytest.approx((1000.5, 1005.0, 4.5)), pytest.approx((1007.5, 1008.0, 0.5))]
    iso = w["isochores_m"]
    close(iso["W1"]["A-B"], 40.0)
    close(iso["W2"]["A-B"], 50.0)
    close(iso["W3"]["A-B"], 60.0)
    close(iso["W1"]["B-C"], 60.0)
    close(iso["W2"]["B-C"], 55.0)
    assert iso["W3"]["B-C"] is None
    assert w["check_order"] == []
    close(w["trend_a_b"]["slope"], 0.01)
    assert w["trend_a_b"]["intercept"] == pytest.approx(40.0, abs=1e-9)
    assert w["trend_a_b"]["n"] == 3
    f1 = w["f1_pay_zones"]
    assert len(f1) == 1
    close(f1[0]["top"], 0.5)
    close(f1[0]["base"], 2.0)
    for point in data["phi_min_sweep"]:
        assert_summary(point, point["phi_min"])


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["pay_zones"][0]["top"] -= 0.25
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


def test_barrel_conversion_and_bias_are_stated_from_the_exact_barrel():
    # [H] 1 bbl = 42 US gal x 231 in3 = 9,702 in3 = 5.614583 ft3 (NIST SP 811 B.9).
    barrel_ft3 = 42 * 231 / 1728
    exact = 43560 / barrel_ft3
    bias = 7758 / exact - 1
    assert exact == pytest.approx(7758.367346938776, rel=1e-15)
    assert bias == pytest.approx(-4.734848484855281e-05, rel=1e-12)
    from digitalmodel.reservoir.volumetrics import BBL_PER_ACRE_FT
    assert BBL_PER_ACRE_FT == round(exact)
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for wrong in ("5.615 ft&sup3;/bbl", "7,757.79", "OOIP is high by"):
        assert wrong not in text, wrong
    assert f"{barrel_ft3:.6f} ft&sup3;/bbl" in text
    assert f"{exact:,.2f}" in text
    assert "OOIP is low by " + f"{-bias:.1e}".replace("e-05", "e-5") in text
    assert "nist-guide-si-appendix-b9" in text
