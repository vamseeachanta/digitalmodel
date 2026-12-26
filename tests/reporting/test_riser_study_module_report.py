# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the riser_study report (#7989)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_riser_study_module_report.py"
REPORT = ROOT / "docs/reports/modules/riser_study"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("riser_study_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-12)


def assert_oracle(data):
    i = data["inputs"]
    smys, extreme, limit = i["smys_mpa"], i["extreme_allowable_mpa"], i["excursion_limit_deg"]
    assert (smys, extreme, limit) == (450, 360.0, 10.0)
    scale = {(w, k): (0.75 if w == "2" else 1) * (1.1 if k == "SLWR" else 1)
             for w in ("1", "2") for k in ("SCR", "SLWR")}
    # U1 = stress / allowable: functional (2/3) SMYS = 300 MPa, extreme 360 MPa.
    u1 = {key: max(210 * s / (2 / 3 * smys), 210 * s / extreme, 288 * s / extreme)
          for key, s in scale.items()}
    close(data["hand"]["functional_allowable_mpa"], 2 / 3 * smys)
    t = data["tokens"]
    close(t["V-STR-UMAX-SCR"], u1[("1", "SCR")])
    close(t["V-STR-UMAX-SCR"], 0.8)
    close(t["V-STR-UMAX-SLWR"], u1[("1", "SLWR")])
    close(t["V-STR-UMAX-SLWR"], 0.88)
    close(t["V-STR-UMAX-GOV"], 0.88)
    # Ties across sizes resolve by sorted case identifier.
    assert t["V-STR-GOV-CASE"] == "R08-W1-SLWR"
    assert t["V-STR-GOV-LOC"] == "50.0 m from hang-off, outer fibre, extreme:dynamic_max"
    w1 = max(u1[("1", "SCR")], u1[("1", "SLWR")])
    w2 = max(u1[("2", "SCR")], u1[("2", "SLWR")])
    close(t["V-STR-WT-DELTA"], 100 * (w2 - w1) / w1)
    close(t["V-STR-WT-DELTA"], -25.0)
    assert t["V-STR-TEFF-MIN"] == -2
    assert t["V-STR-COMP-COUNT"] == 6
    # Excursion: dynamic max(|8 - 10|, |13 - 10|) / 10 against static |11 - 10| / 10.
    close(t["V-STR-UANG-MAX"], max(abs(8 - 10), abs(13 - 10)) / limit)
    close(t["V-STR-TDR-DELTA-REF"], 100 * (9 - 12) / 12)
    assert t["V-STR-DYN-BASIS"] == "nominal offset, two screened directions"
    counts = data["run_counts"]
    assert counts == {"cases": 12, "records": 12 * 9, "qualified": 12 * 9,
                      "dynamic": 12 * 2, "static": 12 * 7}
    sta = data["static_check"]
    close(sta["difference"], 120 - 100)
    close(sta["difference_pct"], 100 * (120 - 100) / 100)
    close(data["hand"]["uniaxial_utilisation"], 60 / 100)
    # Static SLWR records have a zero SCR range: 12 cases / 2 x 7 static loads each.
    assert data["unresolved_ratio_count"] == 6 * 7
    for key, text in data["refusals"].items():
        assert text.startswith("ValueError: "), key


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["tokens"]["V-STR-WT-DELTA"] *= 1.001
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


def test_report_has_ten_sections_revision_table_and_findings():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    for marker in ("<td>A</td>", "<b>F1, fixed.</b>", "<b>F2, fixed.</b>", "NOT_EVALUATED",
                   'id="changes-panel"', "Table 1.", "Table 2."):
        assert marker in text


def test_index_points_to_report():
    assert "reports/modules/riser_study/index.html" in (ROOT / "docs/README.md").read_text(encoding="utf-8")
