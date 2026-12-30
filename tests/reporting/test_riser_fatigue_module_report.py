# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7867)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_riser_fatigue_module_report.py"
REPORT = ROOT / "docs/reports/modules/riser_fatigue"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("riser_fatigue_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12)


KNEE_MPA = 10 ** ((11.299 - 6) / 3)


def allowable(s):
    """DNV-RP-C203 (2011) Table 2-2, F1 with cathodic protection: knee at 1e6 cycles.

    The engine runs the m = 5 segment on from the m = 3 knee stress; the
    tabulated log a2 = 14.832 gives N 0.077 % higher there (finding F6).
    """
    n = 10 ** 11.299 / s ** 3
    return n if n <= 1e6 else 1e6 * (KNEE_MPA / s) ** 5


def hand(wall_mm=32.0, scf=1.2):
    factor = max(wall_mm / 25.0, 1.0) ** 0.25
    bins = [(s * scf * factor, n) for s, n in ((50.0, 1e3), (15.0, 5e5))]
    annual = sum(n / allowable(s) for s, n in bins)
    return {"corrected": [s for s, _ in bins], "allowable": [allowable(s) for s, _ in bins],
            "annual_damage": annual, "design_life_damage": 25 * annual,
            "usage_factor": 250 * annual, "fatigue_life_years": 1 / annual}


def assert_row(row, expected):
    for b, s, n in zip(row["bins"], expected["corrected"], expected["allowable"], strict=True):
        close(b["stress_corrected_mpa"], s)
        close(b["allowable_cycles"], n)
    for key in ("annual_damage", "design_life_damage", "usage_factor", "fatigue_life_years"):
        close(row[key], expected[key])
    assert row["pass_fail"] == ("PASS" if expected["usage_factor"] <= 1 else "FAIL")


def assert_oracle(data):
    i = data["inputs"]
    assert (i["sn_class"], i["environment"], i["dff"]) == ("F1", "seawater_cp", 10.0)
    assert_row(data["worked"], hand())
    # one bin on each S-N segment
    assert data["worked"]["bins"][0]["allowable_cycles"] < 1e6 < data["worked"]["bins"][1]["allowable_cycles"]
    for t, row in zip(i["sweep_wall_mm"], data["wall_sweep"], strict=True):
        assert_row(row, hand(wall_mm=t))
    for s, row in zip(i["sweep_scf"], data["scf_sweep"], strict=True):
        assert_row(row, hand(scf=s))
    tabulated = 10 ** 14.832 / data["worked"]["bins"][1]["stress_corrected_mpa"] ** 5
    assert tabulated / data["worked"]["bins"][1]["allowable_cycles"] == pytest.approx(1.000768, abs=1e-6)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["annual_damage"] *= 1.001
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


def test_report_describes_period_check_and_knee_continuation():
    module = builder()
    page = module.render(module.calculate())
    assert "histogram_period_years" in page and "histogram_basis.period_years" in page
    assert "N = 10⁶ × (ΔS<sub>knee</sub> / ΔS)⁵" in page
    assert "not independently confirmed" in page


def test_worked_verdict_tracks_calculation():
    module = builder()
    data = module.calculate()
    data["worked"] = module.run(scf=1.5)
    data["inputs"] = dict(data["inputs"], scf=1.5)
    worked = module.render(data).split('id="s5"')[1].split('id="s6"')[0]
    assert "FAIL" in worked and "PASS" not in worked
