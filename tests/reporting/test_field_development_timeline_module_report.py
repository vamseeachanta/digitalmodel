# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the timeline report (#7104)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_field_development_timeline_module_report.py"
REPORT = ROOT / "docs/reports/modules/field_development_timeline"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
PAIRS = (("concept_to_feed", "year_concept", "year_feed"),
         ("feed_to_fid", "year_feed", "year_fid"),
         ("fid_to_first_oil", "year_fid", "year_first_oil"),
         ("concept_to_first_oil", "year_concept", "year_first_oil"))


def builder():
    spec = importlib.util.spec_from_file_location("field_development_timeline_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def hand_durations(projects, start, end):
    """Whole-year phase lengths; a missing year or a reversed pair gives no value."""
    return [float(p[end] - p[start]) for p in projects
            if p[start] is not None and p[end] is not None and p[end] >= p[start]]


def hand_percentile(values, p):
    """Exclusive rule written out: position (n + 1) p, the bracket clamped to the
    first or last pair so that the line through it extrapolates past the ends."""
    x = sorted(values)
    n = len(x)
    pos = (n + 1) * p
    j = min(max(int(pos), 1), n - 1)
    return x[j - 1] + (pos - j) * (x[j] - x[j - 1])


def hand_stats(values):
    if not values:
        return {"count": 0, "mean": None, "p10": None, "p50": None, "p90": None}
    if len(values) == 1:
        v = values[0]
        return {"count": 1, "mean": v, "p10": v, "p50": v, "p90": v}
    return {"count": len(values), "mean": sum(values) / len(values),
            "p10": hand_percentile(values, 0.1), "p50": hand_percentile(values, 0.5),
            "p90": hand_percentile(values, 0.9)}


def same(actual, expected):
    assert set(actual) == set(expected)
    for key, value in expected.items():
        if value is None:
            assert actual[key] is None, key
        else:
            assert actual[key] == pytest.approx(value, rel=1e-12, abs=1e-12), key


def assert_oracle(data):
    projects = data["inputs"]["projects"]
    assert len(projects) == 6
    for label, start, end in PAIRS:
        same(data["all"][label], hand_stats(hand_durations(projects, start, end)))
        dist = {k: v for k, v in hand_stats(hand_durations(projects, start, end)).items()
                if k in ("p10", "p50", "p90")}
        same(data["distributions"][label], dist)
    types = sorted({p["concept_type"] for p in projects if p["concept_type"] is not None})
    assert list(data["by_concept_type"]) == types
    for ctype in types:
        group = [p for p in projects if p["concept_type"] == ctype]
        for label, start, end in PAIRS:
            same(data["by_concept_type"][ctype][label], hand_stats(hand_durations(group, start, end)))
    # Numbers written out. Concept to FEED: P1 to P4 give 2, 1, 2 and 0 years; P5 has no
    # FEED year and P6 is reversed, so n = 4 and the sorted sample is (0, 1, 2, 2).
    # Positions 0.5, 2.5 and 4.5: P10 = 0 - 0.5 x 1 = -0.5, P50 = 1 + 0.5 x 1 = 1.5,
    # P90 = 2 + 1.5 x 0 = 2.0, mean 5 / 4 = 1.25 years.
    same(data["all"]["concept_to_feed"],
         {"count": 4, "mean": 1.25, "p10": -0.5, "p50": 1.5, "p90": 2.0})
    # FID to first oil: 4, 4, 3, 2, 2 years (P6 has no first-oil year); sorted (2, 2, 3, 4, 4),
    # positions 0.6, 3 and 5.4: P10 = 2 - 0.4 x 0 = 2.0, P50 = 3.0, P90 = 4 + 1.4 x 0 = 4.0.
    same(data["all"]["fid_to_first_oil"],
         {"count": 5, "mean": 3.0, "p10": 2.0, "p50": 3.0, "p90": 4.0})
    # One TLP: every percentile equals its one value.
    same(data["by_concept_type"]["TLP"]["concept_to_first_oil"],
         {"count": 1, "mean": 6.0, "p10": 6.0, "p50": 6.0, "p90": 6.0})


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["all"]["feed_to_fid"]["p50"] += 1e-6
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
