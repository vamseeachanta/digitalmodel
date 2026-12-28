# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7122)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_corrosion_allowance_module_report.py"
REPORT = ROOT / "docs/reports/modules/corrosion_allowance"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("corrosion_allowance_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-12)


def splash(life):
    """Hand rules at design life L [yr]: register values, see the report table 2."""
    thick = (life - 10.0) * 0.4 if life > 17.5 else None
    return {
        ("riser", "f101.ca.riser_splash_min", ""): 3.0,
        ("structure", "norsok.splash.rate", "thin"): max(5.0, (life - 5.0) * 0.4),
        ("structure", "norsok.splash.rate", "thick"): thick,
        ("structure", "j101.rate.splash_low", ""): 0.3 * life,
        ("structure", "j101.rate.splash_high", ""): 0.5 * life,
        ("mooring_chain", "norsok.chain.rate_splash", ""): 0.4 * life,
    }


def assert_splash(rows, life):
    got = {(r["service"], r["key"], r["coating"]): r["allowance_mm"]
           for r in rows if r["zone"] == "splash"}
    expected = splash(life)
    assert set(got) == set(expected)
    for key, value in expected.items():
        if value is None:
            assert got[key] is None, key
        else:
            close(got[key], value)


def assert_oracle(data):
    i, w = data["inputs"], data["worked"]
    assert (i["design_life_yr"], i["wall_mm"]) == (25.0, 12.7)
    assert_splash(w["rows"], 25.0)
    close(w["summary"]["splash_ratio"], 12.5 / 3.0)
    close(w["summary"]["norsok_thin_over_thick"], 8.0 / 6.0)
    riser = {r["zone"]: r for r in w["rows"] if r["service"] == "riser" and r["code"] == "DNV-OS-F101"}
    close(riser["splash"]["wall_after_mm"], 12.7 - 3.0)
    close(riser["submerged_cp"]["wall_after_mm"], 12.7)
    t = 10.0 * 323.9 / (2.0 * 0.72 * 1.0 * 448.0)
    close(w["b314_pressure_wall_mm"], t)
    close(w["b314_nominal_wall_mm"], t + 3.0)
    assert w["b314_pressure_wall_mm"] == pytest.approx(5.021, abs=5e-4)
    close(w["api570_rate_mm_per_yr"], (12.7 - 11.5) / 6.0)
    close(w["api570_remaining_life_yr"], (11.5 - 8.0) / 0.2)
    close(w["api570_interval_yr"], min(17.5 / 2.0, 10.0))
    close(w["api579_fca_mm"], 0.2 * 8.75)
    for y, point in zip(i["sweep_life_yr"], data["life_sweep"], strict=True):
        assert point["design_life_yr"] == y
        assert_splash(point["rows"], y)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["b314_pressure_wall_mm"] *= 1.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_sweep_keeps_lives_without_a_thick_coating_value():
    lives = [p["design_life_yr"] for p in builder().calculate()["life_sweep"]]
    assert 15.0 in lives and 0.0 in lives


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


def test_worked_example_marks_pipeline_limit_as_assumed_for_riser_screening():
    from digitalmodel.corrosion_allowance import load_register

    limit = load_register()["norsok.ca.cs_max"]
    assert (limit.value, limit.unit) == (10.0, "mm")
    assert limit.edition == "Rev. 4 (2004)"
    assert limit.clause.startswith("4.3.1:")
    rows = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["worked"]["rows"]
    riser, = (r for r in rows if r["zone"] == "splash" and r["service"] == "riser")
    assert riser["allowance_mm"] == 3.0 < limit.value
    assert riser["above_norsok_max"] is False

    page = (REPORT / "index.html").read_text(encoding="utf-8")
    example = page.split('<h2 id="s5">')[1].split('<h2 id="s6">')[0]
    assert "10.000 mm maximum for carbon-steel submarine pipelines" in example
    assert "The value and its attribution to NORSOK M-001 Rev. 4, clause 4.3.1 are assumed" in example
    assert "This limit is assumed for riser screening" in example
    assert "The 3.000 mm riser allowance is below this limit" in example
    assert "Remaining wall is 12.700 − 3.000 = 9.700 mm" in example
