# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7106)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_power_module_report.py"
REPORT = ROOT / "docs/reports/modules/power"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("power_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def hand_sharing(load_kw):
    """A 1000 kW at 4 %, B 500 kW at 5 %, 60 Hz; returns (frequency or None, P_A, P_B, unserved)."""
    if load_kw <= 1400.0:  # both on their slopes: sum P = 35,000 df / 60
        df = load_kw * 60.0 / 35_000.0
        return 60.0 - df, 25_000.0 * df / 60.0, 10_000.0 * df / 60.0, 0.0
    if load_kw < 1500.0:  # A at rating, B takes the rest: P_B = 10,000 df / 60
        df = (load_kw - 1000.0) * 60.0 / 10_000.0
        return 60.0 - df, 1000.0, load_kw - 1000.0, 0.0
    return None, 1000.0, 500.0, load_kw - 1500.0  # frequency not unique at or below 57 Hz


def assert_row(row, load_kw):
    f, pa, pb, unserved = hand_sharing(load_kw)
    a, b = (o["power_kw"] for o in row["gen_outputs"])
    assert [o["gen_id"] for o in row["gen_outputs"]] == ["a", "b"]
    assert [o["pct_rated"] for o in row["gen_outputs"]] == pytest.approx(
        [pa / 10, pb / 5], abs=0.002
    )
    assert a == pytest.approx(pa, abs=0.01)
    assert b == pytest.approx(pb, abs=0.01)
    assert a + b + row["unserved_kw"] == pytest.approx(load_kw, abs=0.01)
    assert row["unserved_kw"] == pytest.approx(unserved, abs=1e-9)
    if f is not None:
        assert row["frequency_hz"] == pytest.approx(f, abs=1e-4)
    else:
        assert 0 <= row["frequency_hz"] <= 57.0 + 1e-4


def assert_oracle(data):
    w = data["worked"]
    assert w["curve_a_kw"] == pytest.approx(1000.0 * 1.0 / (60.0 * 0.04), rel=1e-12)
    assert w["reactive_kvar"] == pytest.approx(600.0 * 9.6 / (480.0 * 0.04), rel=1e-12)
    assert_row(w["droop_only"], 900.0)
    assert w["droop_only"]["frequency_hz"] == pytest.approx(58.4571, abs=1e-4)
    iso = w["isochronous_a"]
    assert iso["frequency_hz"] == 60.0
    assert [o["power_kw"] for o in iso["gen_outputs"]] == pytest.approx([900.0, 0.0], abs=1e-12)
    assert iso["unserved_kw"] == 0
    assert [o["pct_rated"] for o in iso["gen_outputs"]] == [90, 0]
    assert w["recommended_droop_pct"] == pytest.approx([4.0, 6.0], rel=1e-12)
    assert w["f2_zero_droop"].startswith("ValueError")
    assert data["inputs"]["load_sweep_kw"] == [300, 600, 900, 1200, 1400, 1450, 1500, 1800]
    for load, row in zip(data["inputs"]["load_sweep_kw"], data["load_sweep"], strict=True):
        assert_row(row, load)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["load_sweep"][-2]["gen_outputs"][1]["power_kw"] -= 7.55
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


def test_sweep_covers_the_single_unsaturated_machine():
    data = builder().calculate()
    i = data["inputs"]["load_sweep_kw"].index(1450)
    assert_row(data["load_sweep"][i], 1450)


def test_oracle_rejects_wrong_utilisation():
    data = builder().calculate()
    data["load_sweep"][0]["gen_outputs"][0]["pct_rated"] = 100
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_report_distinguishes_nan_and_infinity():
    page = builder().render(builder().calculate())
    assert "infinite unserved load" in page
    assert "F5, fixed" in page and "F6, fixed" in page


def test_zero_droop_replay_uses_two_1000_kw_units(monkeypatch):
    from digitalmodel.power.microgrid import droop_control as dc

    solve = dc.parallel_load_sharing
    cases = []

    def record(units, load, *args):
        if units[0].governor.droop_percent == 0:
            cases.append((load, [g.governor.rated_power_kw for g in units]))
        return solve(units, load, *args)

    monkeypatch.setattr(dc, "parallel_load_sharing", record)
    builder().calculate()
    assert cases == [(1500, [1000, 1000])]
