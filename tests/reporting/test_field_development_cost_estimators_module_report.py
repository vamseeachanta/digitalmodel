# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the cost estimators report (#7104)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_field_development_cost_estimators_module_report.py"
REPORT = ROOT / "docs/reports/modules/field_development_cost_estimators"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
# Screening table values written out from the module docstrings (2024 basis, not sourced).
HOST_CAPEX = {"TLP": (2.0, 4.0, 6.0), "Spar": (3.0, 5.0, 7.0), "Semi": (4.0, 7.0, 10.0),
              "FPSO": (5.0, 8.5, 12.0), "Dry_Tree_Unit": (3.5, 6.0, 8.0)}
HOST_OPEX = {"TLP": (80.0, 160.0, 260.0), "Spar": (90.0, 175.0, 290.0), "Semi": (110.0, 210.0, 360.0),
             "FPSO": (140.0, 270.0, 480.0), "Subsea_Tieback": (20.0, 50.0, 90.0),
             "Dry_Tree_Unit": (95.0, 185.0, 300.0)}
NEAR, FAR, PER_KM = (0.10, 0.35, 0.50), (0.50, 0.85, 1.20), (0.012, 0.020, 0.028)


def builder():
    spec = importlib.util.spec_from_file_location("field_development_cost_estimators_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def hand_capex(c):
    q = c["capacity_bopd"] / 100_000
    if c["host_type"] == "Subsea_Tieback":
        km = c["tieback_km"]
        if km < 10:
            band = NEAR
        elif km <= 20:
            band = tuple(n + (km - 10) / 10 * (f - n) for n, f in zip(NEAR, FAR))
        else:
            band = tuple(f + (km - 20) * k for f, k in zip(FAR, PER_KM))
        return tuple(round(round(b, 3) * q ** 0.4, 3) for b in band)
    depth = 1 + 0.00015 * max(0.0, c["water_depth_m"] - 1500)
    return tuple(round(v * q ** 0.6 * depth, 3) for v in HOST_CAPEX[c["host_type"]])


def hand_opex(c):
    a = c["field_age_y"]
    age = max(0.85, 1 - 0.03 * (5 - a)) if a <= 5 else 1.025 ** (a - 5)
    lo, ba, hi = (round(v * (c["capacity_bopd"] / 100_000) ** 0.7 * age, 2)
                  for v in HOST_OPEX[c["host_type"]])
    return lo, ba, hi, round(ba * 1e6 / (c["capacity_bopd"] * 365), 2)


def assert_oracle(data):
    assert len(data["inputs"]["capex"]) == 4 and len(data["inputs"]["opex"]) == 4
    for c in data["inputs"]["capex"]:
        got = data["capex"][c["case"]]
        expected = hand_capex(c)
        actual = (got["low_usd_bn"], got["base_usd_bn"], got["high_usd_bn"])
        assert actual == pytest.approx(expected, abs=1e-12), c["case"]
        assert got["host_type"] == c["host_type"]
    for c in data["inputs"]["opex"]:
        got = data["opex"][c["case"]]
        actual = (got["low_usd_mm_per_yr"], got["base_usd_mm_per_yr"],
                  got["high_usd_mm_per_yr"], got["opex_per_bbl_usd"])
        assert actual == pytest.approx(hand_opex(c), abs=1e-12), c["case"]
    for host, (lo, _, hi) in HOST_CAPEX.items():
        assert data["reference_capex_range_usd_bn"][host] == [lo, hi]
    # Numbers written out. C2: 0.5^0.6 = 0.659754, depth 1 + 0.00015 x 1000 = 1.15.
    c2 = data["capex"]["C2"]
    assert (c2["low_usd_bn"], c2["base_usd_bn"], c2["high_usd_bn"]) == (3.035, 5.311, 7.587)
    # C4: (0.62, 1.05, 1.48) at 30 km, times 2^0.4 = 1.319508.
    c4 = data["capex"]["C4"]
    assert (c4["low_usd_bn"], c4["base_usd_bn"], c4["high_usd_bn"]) == (0.818, 1.385, 1.953)
    # O2: 160 x 0.5^0.7 x 0.85 = 83.72 USD MM/yr; 83.72e6 / (50,000 x 365) = 4.59 USD/bbl.
    assert data["opex"]["O2"]["base_usd_mm_per_yr"] == 83.72
    assert data["opex"]["O2"]["opex_per_bbl_usd"] == 4.59
    # O3: 175 x 1.025^10 = 224.01 USD MM/yr.
    assert data["opex"]["O3"]["base_usd_mm_per_yr"] == 224.01


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["opex"]["O1"]["base_usd_mm_per_yr"] += 0.01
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
