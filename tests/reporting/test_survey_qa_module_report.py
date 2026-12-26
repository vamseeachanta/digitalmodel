# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Independent arithmetic and offline delivery checks for the survey QA report."""

import hashlib
import json
import math
from pathlib import Path
import re

import pytest

from digitalmodel.subsea import survey_qa
from scripts.reports import build_survey_qa_module_report as report

ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports/modules/survey_qa"
TOL = {"rel": 1e-12, "abs": 0}


def read_json(path):
    return json.loads(path.read_text(encoding="utf-8"))


def assert_hand_values(data):
    # H1. At equal spacing the slope is the outer difference divided by the span.
    assert data["synthetic_swaths"] == {
        "across_track_m": [-5, 5, 15],
        "forward_depth_m": [20, 20.875, 21],
        "reverse_depth_m": [20.25, 19.75, 19.25],
    }
    fit = data["fit"]
    assert fit["sample_count"] == 3
    assert fit["roll_deg"] == pytest.approx(math.degrees(math.atan(1 / 20)), **TOL)
    # H2. Mean gap 7/8 less slope times mean position 5/10. Residuals (-1, 2, -1)/8.
    assert fit["vertical_offset_m"] == pytest.approx(3 / 8, **TOL)
    assert fit["fit_rmse_m"] == pytest.approx(math.sqrt(2) / 8, **TOL)
    # H3. Add (1, -1, -3)/4 to the forward profile and subtract it in reverse.
    corrected = data["corrected_swaths"]
    assert corrected["across_track_m"] == [-5, 5, 15]
    assert corrected["forward_depth_m"] == pytest.approx([20.25, 20.625, 20.25], **TOL)
    assert corrected["reverse_depth_m"] == pytest.approx([20, 20, 20], **TOL)
    assert data["boolean_depth_probe_deg"] == pytest.approx(math.degrees(math.atan(0.5)), **TOL)
    assert data["survey_acceptance"] == "NOT_EVALUATED"


def test_fresh_and_delivered_hand_values(tmp_path):
    assert_hand_values(report.calculate(tmp_path))
    assert_hand_values(read_json(REPORT / "results.json"))


def embedded(page):
    return json.loads(re.search(r'<script id="calculation" type="application/json">(.*?)</script>', page, re.S)[1])


def test_regenerated_wrong_sign_fails_hand_check(tmp_path, monkeypatch):
    original = report.calculate

    def wrong_sign(scratch):
        data = original(scratch)
        data["fit"]["roll_deg"] *= -1
        return data

    monkeypatch.setattr(report, "calculate", wrong_sign)
    output = tmp_path / "wrong"
    report.build(tmp_path / "scratch", output)
    data = read_json(output / "results.json")
    assert embedded((output / "index.html").read_text(encoding="utf-8")) == data
    assert read_json(output / "manifest.json")["artifacts"]["results.json"] == digest(output / "results.json")
    with pytest.raises(AssertionError):
        assert_hand_values(data)


def test_offline_page_inventory_and_findings():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert embedded(page) == read_json(REPORT / "results.json")
    assert re.findall(r'<h2 id="s(\d+)">', page) == [str(i) for i in range(1, 11)]
    inventory = page.split('id="s2">')[1].split('id="s3">')[0]
    names = re.findall(r"(?:<code>|<br>)(\w+)(?:\(.*?\))? \[line \d+\]", inventory)
    assert sorted(names) == sorted(survey_qa.__all__)
    assert "F1 (open)" in page and "NOT_EVALUATED" in page
    assert f"atan(0.10 / 2) = +{math.degrees(math.atan(0.05)):.6f}°" in page
    assert f"/ 8 = {math.sqrt(2) / 8:.6f} m" in page
    for row in read_json(REPORT / "changes.json"):
        assert f"<td>{row['revision']}</td><td>{row['date']}</td>" in page
    for link in re.findall(r'(?:href|src)="([^"]+)"', page):
        if link.startswith("#"):
            assert f'id="{link[1:]}"' in page
        else:
            assert (REPORT / link).is_file(), link


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def test_rebuild_and_manifest(tmp_path):
    # The kit's older check_delivery requires an entry in docs/README.md.
    # Since #8157 the report folder itself is the index entry.
    assert (REPORT / "index.html").is_file()
    for run in ("first", "second"):
        output = tmp_path / run
        report.build(tmp_path / "scratch", output)
        for directory in (REPORT, output):
            assert {p.name for p in directory.iterdir()} == set(report.kit.ARTIFACTS)
        for name in report.kit.ARTIFACTS:
            assert (output / name).read_bytes() == (REPORT / name).read_bytes(), name
    manifest = read_json(REPORT / "manifest.json")
    assert manifest["artifacts"] == {
        name: digest(REPORT / name) for name in report.kit.ARTIFACTS if name != "manifest.json"
    }
    assert manifest["sources"] == {
        path: digest(ROOT / path) for path in report.kit.all_sources(report.SPEC)
    }
    for key in ("generator", "kit"):
        assert manifest[f"{key}_sha256"] == digest(ROOT / manifest[key])


def test_reviewed_revision_matches_sources():
    try:
        report.kit.check_reviewed_revision(report.SPEC, read_json(REPORT / "manifest.json"))
    except LookupError as exc:
        pytest.skip(str(exc))


def test_checkout_scratch_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        report.calculate(ROOT)
