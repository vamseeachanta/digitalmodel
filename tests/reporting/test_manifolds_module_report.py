# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7871)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_manifolds_module_report.py"
REPORT = ROOT / "docs/reports/modules/manifolds"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("manifolds_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-15)


def assert_oracle(data):
    f = data["flow"]
    for key, value in {"q_oil": 2800, "q_gas": 1400, "q_water": 2000, "q_liquid": 4800,
                       "q_total": 6200, "water_cut": 2000 / 4800, "gor": 0.5}.items():
        close(f[key], value)
    assert f["within_capacity"] is True

    b = data["balance"]
    arrivals = [160 - 10, 140 - 15, 120 - 5, 105 - 8]
    for row, arrival in zip(b["wells"], arrivals, strict=True):
        close(row["p_arrival"], arrival)
        close(row["dp_choke"], arrival - 100)
        assert row["back_pressured"] is (arrival < 100)
        assert row["choke_over_ranged"] is (arrival - 100 > 40)
    assert [r["feasible"] for r in b["wells"]] == [False, True, True, False]
    assert (b["balanced"], b["n_infeasible"]) == (False, 2)

    m = data["mudmat"]
    close(m["bearing_utilisation"], 1.2e6 / 40 / 6.0e4)
    close(m["settlement_m"], 1.2e6 / 40 / 2.0e6)
    assert m["passed"] is True
    close(data["header_operating"]["hoop_utilisation"], (3.45e7 - 1.5e7) * 0.2731 / (2 * 0.0254) / 2.4e8)
    assert data["header_operating"]["external_utilisation"] == 0
    assert data["header_shut_in"]["hoop_utilisation"] == 0
    close(data["header_shut_in"]["external_utilisation"], 1.5e7 / 5.0e7)
    lc = data["load_case"]
    close(lc["installation_utilisation"], 0.4)
    close(lc["trawl_utilisation"], 0.4)
    close(lc["impact_utilisation"], 1000 * 5.0**2 / 2 / 5.0e4)
    assert data["catalog_selected"] == ["SYNTHETIC-G6"]

    c = data["chemical"]
    q, d, length, mu = 5.0e-5, 0.0127, 20000.0, 0.01
    # Hagen-Poiseuille laminar drop, independent of the Darcy friction factor.
    drop = 128 * mu * length * q / (math.pi * d**4)
    reynolds = 1000 * (q / (math.pi * d**2 / 4)) * d / mu
    assert reynolds < 2300 and c["delivery"]["flow_regime"] == "laminar"
    close(c["delivery"]["reynolds"], reynolds)
    close(c["delivery"]["friction_drop"], drop)
    node = 2.0e7 + 1000 * 9.81 * 1000 - drop
    close(c["node_pressure_pa"], node)
    assert node / 1e6 == pytest.approx(14.148, abs=5e-4)
    targets = [1.0e-5, 2.0e-5, 3.0e-5]
    back = [1.2e7, 1.2e7, 1.45e7]
    for well, t, p_back in zip(c["wells"], targets, back, strict=True):
        rate = q * t / sum(targets)
        close(well["rate_m3_s"], rate)
        close(well["dose_ratio"], q / sum(targets))
        margin = node - p_back - 1.0e15 * rate**2
        if margin >= 0:
            close(well["restriction_pa_s2_m6"], margin / rate**2)
            assert well["pressure_deficit_pa"] == 0
        else:
            assert well["restriction_pa_s2_m6"] is None
            close(well["pressure_deficit_pa"], -margin)
    assert c["wells"][2]["pressure_deficit_pa"] > 0
    assert c["hydraulically_feasible"] is False


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    data = json.loads(json.dumps(builder().calculate()))
    assert_oracle(data)


def test_wrong_value_fails_oracle():
    data = json.loads(json.dumps(builder().calculate()))
    data["chemical"]["node_pressure_pa"] *= 1.001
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
