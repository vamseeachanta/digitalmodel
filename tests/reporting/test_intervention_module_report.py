# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7995)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_intervention_module_report.py"
REPORT = ROOT / "docs/reports/modules/intervention"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("intervention_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-15)


def assert_oracle(data):
    # Harmonic fit qi 1000 bbl/day, Di 0.002 1/day, read at days 300, 400 and 500.
    for actual, expected in zip(data["fit_rates_bopd"], (625.0, 1000.0 / 1.8, 500.0), strict=True):
        close(actual, expected)
    c = data["candidate"]
    assert c["candidate"] is True and c["reason"] == "persistent_shortfall"
    close(c["predicted_bopd"], 500.0)
    close(c["shortfall_fraction"], 1.0 - 400.0 / 500.0)
    close(data["uplift_bopd"][0], 100.0 * 0.5)
    close(data["uplift_bopd"][1], 100.0 * 1.0)
    e = data["economics"]
    pairs = {
        "deferred_oil_bbl": (400.0 * 4, 400.0 * 14),
        "incremental_oil_bbl": (50.0 * 351 - 400.0 * 14, 100.0 * 361 - 400.0 * 4),
        "net_cash_usd": (50.0 * 11950 - 500000.0, 50.0 * 34500 - 300000.0),
        "payback_after_restart_days": ((300000.0 + 50 * 400 * 4) / (50 * 100),
                                       (500000.0 + 50 * 400 * 14) / (50 * 50)),
        "payback_from_start_days": (4 + 76.0, 14 + 312.0),
    }
    for key, (low, high) in pairs.items():
        close(e[key][0], low)
        close(e[key][1], high)
    assert e["pays_out_in_all_cases"] is True
    r = data["coiled_tubing_reference"]
    assert r["duration_days"] == [4.0, 14.0]
    # Vendor prices stay out of the published artifacts (AGENTS.md repo rules).
    assert "day_rate_usd" not in r and "unit_hire_sensitivity_usd" not in r
    assert [o["method"] for o in data["sand_options_subsea"]] == ["slickline", "e_line", "coiled_tubing"]


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["economics"]["net_cash_usd"][0] *= 1.001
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


def test_payback_equation_requires_positive_margin_and_uplift():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "(C + p q0 d) / (p u) only when p &gt; 0 and u &gt; 0" in page
    assert "Otherwise there is no finite payback" in page


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text


@pytest.mark.parametrize("destination", ["", "   "])
@pytest.mark.parametrize("cli", [False, True])
def test_blank_destination_preserves_working_directory(tmp_path, monkeypatch, destination, cli):
    monkeypatch.chdir(tmp_path)
    readme = tmp_path / "README.md"
    readme.write_text("unrelated", encoding="utf-8")
    module = builder()
    monkeypatch.setattr("sys.argv", [str(SCRIPT), "--output-dir", destination])
    with pytest.raises(ValueError, match="output"):
        if cli:
            module.main()
        else:
            module.build(destination)
    assert list(tmp_path.iterdir()) == [readme]
    assert readme.read_text(encoding="utf-8") == "unrelated"


def test_report_distinguishes_production_from_intervention_outcomes():
    page = builder().render(builder().calculate())
    section = page.split('id="s6"')[1].split('id="s7"')[0]
    assert "BSEE" in section and "20.5" in section and "53.938" in section
    assert "intervention outcomes remain unvalidated" in section
