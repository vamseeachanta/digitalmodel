# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the riser_study report (#7989)."""

import hashlib
import importlib.util
import json
from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.common import validate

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
    """Compare finite real scalars with only a relative error allowance."""
    actual = validate.finite("actual", actual)
    expected = validate.finite("expected", expected)
    assert actual == pytest.approx(expected, rel=1e-12, abs=0)


def assert_oracle(data):
    """Check the synthetic result mapping with finite numeric values and exact labels."""
    i = data["inputs"]
    smys, extreme, limit = (validate.positive(k, i[k]) for k in (
        "smys_mpa", "extreme_allowable_mpa", "excursion_limit_deg"))
    assert (smys, extreme, limit) == (450, 360.0, 10.0)
    scale = {(w, k): (0.75 if w == "2" else 1) * (1.1 if k == "SLWR" else 1)
             for w in ("1", "2") for k in ("SCR", "SLWR")}
    # U1 = stress / allowable: functional (2/3) SMYS = 300 MPa, extreme 360 MPa.
    u1 = {key: max(210 * s / (2 / 3 * smys), 210 * s / extreme, 288 * s / extreme)
          for key, s in scale.items()}
    close(data["hand"]["functional_allowable_mpa"], 2 / 3 * smys)
    w1 = max(u1[("1", "SCR")], u1[("1", "SLWR")])
    w2 = max(u1[("2", "SCR")], u1[("2", "SLWR")])
    numeric = {
        "V-STR-UMAX-SCR": u1[("1", "SCR")],
        "V-STR-UMAX-SLWR": u1[("1", "SLWR")],
        "V-STR-UMAX-GOV": max(w1, w2),
        "V-STR-WT-DELTA": 100 * (w2 - w1) / w1,
        "V-STR-UANG-MAX": max(abs(8 - 10), abs(13 - 10), abs(11 - 10)) / limit,
        "V-STR-TDR-DELTA-REF": 100 * (9 - 12) / 12,
    }
    text = {
        # Ties across sizes resolve by sorted case identifier.
        "V-STR-GOV-CASE": "R08-W1-SLWR",
        "V-STR-GOV-LOC": "50.0 m from hang-off, outer fibre, extreme:dynamic_max",
        "V-STR-DYN-BASIS": "nominal offset, two screened directions",
        "V-SW-VERSION": "synthetic fixture",
    }
    t = data["tokens"]
    assert t.keys() == numeric.keys() | text.keys() | {"V-STR-TEFF-MIN", "V-STR-COMP-COUNT"}
    for name, expected in text.items():
        assert isinstance(t[name], str) and t[name] == expected, name
    for name, expected in numeric.items():
        close(t[name], expected)
    assert validate.finite("minimum tension", t["V-STR-TEFF-MIN"]) == -2
    assert validate.non_negative("compression count", t["V-STR-COMP-COUNT"]) == 6
    close(t["V-STR-UMAX-SCR"], 0.8)
    close(t["V-STR-UMAX-SLWR"], 0.88)
    close(t["V-STR-UMAX-GOV"], 0.88)
    close(t["V-STR-WT-DELTA"], -25.0)
    counts = data["run_counts"]
    for key, value in counts.items():
        validate.non_negative(key, value)
    assert counts == {"cases": 12, "records": 12 * 9, "qualified": 12 * 9,
                      "dynamic": 12 * 2, "static": 12 * 7}
    sta = data["static_check"]
    close(sta["difference"], 120 - 100)
    close(sta["difference_pct"], 100 * (120 - 100) / 100)
    close(data["hand"]["uniaxial_utilisation"], 60 / 100)
    # Static SLWR records have a zero SCR range: 12 cases / 2 x 7 static loads each.
    assert validate.non_negative("unresolved_ratio_count", data["unresolved_ratio_count"]) == 6 * 7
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


@pytest.mark.parametrize("change", ["missing", "extra", "wrong", "outside-relative-tolerance"])
def test_oracle_rejects_token_drift(change):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    tokens = data["tokens"]
    if change == "missing":
        del tokens["V-SW-VERSION"]
    elif change == "extra":
        tokens["V-EXTRA"] = 1
    elif change == "wrong":
        tokens["V-SW-VERSION"] = "wrong"
    else:
        # 9.5e-13 exceeds 0.88 * 1e-12, but is less than 1e-12.
        tokens["V-STR-UMAX-GOV"] = 0.88000000000095
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_oracle_and_renderer_require_finite_real_numbers():
    report = builder()
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    tokens = data["tokens"]
    tokens["V-STR-COMP-COUNT"] = np.int64(6)
    tokens["V-STR-TEFF-MIN"] = np.int32(-2)
    tokens["V-STR-UMAX-GOV"] = 0.8800000000008
    assert_oracle(data)
    report.render(data)
    for bad in (True, np.bool_(False), np.ma.masked, np.ma.array(6, mask=True),
                np.nan, np.inf, None, np.timedelta64(6), np.datetime64("2026-01-01"),
                timedelta(days=6), datetime(2026, 1, 1), 6 + 0j, "6", "broken"):
        tokens["V-STR-COMP-COUNT"] = bad
        with pytest.raises((TypeError, ValueError)):
            assert_oracle(data)
        with pytest.raises((TypeError, ValueError)):
            report.render(data)


def test_report_rejects_missing_sample_column():
    report = builder()
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    data["inputs"]["static_fibre_mpa"]["outer"] = [None, None, None]
    with pytest.raises(ValueError):
        report.render(data)


def test_report_describes_svg_comparisons():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "every SVG value matches its CSV and source records" not in text
    assert "SVG, CSV and manifest" in text
    assert "source hashes" in text
    assert "effective tension" in text and "selected values" in text


@pytest.mark.parametrize("name", ["index.html", "README.md"])
def test_solver_scope_distinguishes_static_schematic(name):
    text = " ".join((REPORT / name).read_text(encoding="utf-8").split())
    assert "The package post-processes" not in text
    assert "The package is a post-processor" not in text
    assert "it imports no solver interface" not in text
    assert "internal static" in text and "zero offset" in text
    assert "licensed solver" in text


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
    assert (ROOT / "docs/reports/modules/riser_study/index.html").is_file()
