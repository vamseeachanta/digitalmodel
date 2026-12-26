# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7115)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_alt_fuel_ship_sizing_module_report.py"
REPORT = ROOT / "docs/reports/modules/alt_fuel_ship_sizing"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("alt_fuel_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=1e-9):
    assert actual == pytest.approx(expected, rel=rel, abs=1e-9)


def itc(v, vc, d, depth, n1, n2):
    """ITC 1969 Annex I Regs 3 and 4 with the provisos."""
    gt = (0.2 + 0.02 * math.log10(v)) * v
    factor = min((4 * d / (3 * depth)) ** 2, 1.0)
    cargo = max((0.2 + 0.02 * math.log10(vc)) * vc * factor, 0.25 * gt)
    if n1 + n2 < 13:
        n1 = n2 = 0
    passengers = 1.25 * (gt + 10000) / 10000 * (n1 + n2 / 10)
    return gt, factor, cargo, passengers, max(cargo + passengers, 0.30 * gt)


def assert_oracle(data):
    cases = data["inputs"]["tonnage_cases"]
    for name, result in data["tonnage"].items():
        gt, factor, cargo, passengers, nt = itc(*cases[name])
        close(result["gross_tonnage"], gt)
        close(result["draught_depth_factor"], factor)
        close(result["cargo_term"], cargo)
        close(result["passenger_term"], passengers)
        close(result["net_tonnage"], nt)
    assert data["tonnage"]["floors"]["cargo_term_floor_applied"] is True
    assert data["tonnage"]["floors"]["nt_floor_applied"] is True
    assert data["tonnage"]["cargo_ship"]["nt_floor_applied"] is False

    aw = data["apparent_wind"]
    close(aw["aws_mps"], math.sqrt(136.0))
    close(aw["awa_deg"], math.degrees(math.atan2(10.0, 6.0)))
    sf = data["sail_forces"]
    frac = (aw["awa_deg"] - 30.0) / 30.0
    cl, cd = 1.2 + 0.4 * frac, 0.2 + 0.1 * frac
    close(sf["cl"], cl)
    close(sf["cd"], cd)
    q = 0.5 * 1.225 * 136.0 * 1000.0
    beta = math.radians(aw["awa_deg"])
    close(sf["thrust_n"], q * cl * math.sin(beta) - q * cd * math.cos(beta))
    side = abs(q * cl * math.cos(beta) + q * cd * math.sin(beta))
    close(sf["side_force_n"], side)
    close(sf["heeling_moment_nm"], 30.0 * side)
    head = data["twa_sweep"][0]
    assert head["twa_deg"] == 0.0
    close(head["aws_mps"], 16.0)
    close(head["thrust_n"], -0.5 * 1.225 * 256.0 * 1000.0 * 0.1)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["tonnage"]["with_passengers"]["net_tonnage"] *= 1.001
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
