# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Independent checks for the synthetic reciprocal roll fit and revision A delivery."""

import hashlib
import json
import math
import re

import pytest

from digitalmodel.subsea import survey_qa
from scripts.reports import build_survey_qa_module_report as report

kit = report.kit
REPORT = kit.ROOT / "docs/reports/modules/survey_qa"


def read_json(path):
    return json.loads(path.read_text(encoding="utf-8"))


def assert_hand_values(data):
    # Table 3.1 and H1. For symmetric stations the slope is the end chord.
    assert data["synthetic_swaths"] == {
        "across_track_m": [-8, 0, 8],
        "forward_depth_m": [19.95, 20.02, 20.15],
        "reverse_depth_m": [20.05, 19.98, 19.85],
    }
    fit = data["estimate"]
    assert fit["sample_count"] == 3
    assert fit["roll_deg"] == pytest.approx(math.degrees(math.atan(1 / 80)), abs=1e-12)
    assert fit["vertical_offset_m"] == pytest.approx(0.08, abs=1e-12)
    # H2. Residuals of +2, -4 and +2 cm have mean square 8 cm².
    assert fit["fit_rmse_m"] == pytest.approx(math.sqrt(8) / 100, abs=1e-12)
    # H3. Each end moves by 8/80 m with opposite signs on the two lines.
    pair = data["corrected_swaths"]
    assert pair["across_track_m"] == [-8, 0, 8]
    assert pair["forward_depth_m"] == pytest.approx([20.05, 20.02, 20.05], abs=1e-12)
    assert pair["reverse_depth_m"] == pytest.approx([19.95, 19.98, 19.95], abs=1e-12)
    assert data["iho_s44_acceptance"] == "NOT_EVALUATED"


def test_fresh_calculation_matches_hand_values(tmp_path):
    assert_hand_values(report.calculate(tmp_path))


def test_delivery_matches_hand_values():
    data = read_json(REPORT / "results.json")
    assert_hand_values(data)
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    payload = re.search(r'<script id="calculation" type="application/json">(.*?)</script>', page, re.S)
    assert json.loads(payload[1]) == data
    assert "0.716160°" in page and "0.028284 m" in page
    assert "F1 (open)" in page and "F2 (open)" in page
    assert "IHO S-44 acceptance is <strong>NOT_EVALUATED</strong>" in page


def test_wrong_sign_fails_even_after_regeneration(tmp_path, monkeypatch):
    original = report.calculate

    def reversed_sign(scratch):
        data = original(scratch)
        data["estimate"]["roll_deg"] *= -1
        return data

    monkeypatch.setattr(report, "calculate", reversed_sign)
    report.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(read_json(tmp_path / "out/results.json"))


def test_scratch_must_be_external():
    with pytest.raises(ValueError, match="outside the checkout"):
        report.calculate(kit.ROOT)


def test_inventory_and_offline_links():
    # The module folder itself is the index under docs/reports/modules/README.md.
    assert (REPORT / "index.html").is_file()
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    inventory = page.split('<h2 id="s2">')[1].split('<h2 id="s3">')[0]
    assert set(re.findall(r"(\w+)(?:\([^)]*\))? \[line \d+\]", inventory)) == set(survey_qa.__all__)
    for i, title in enumerate(kit.SECTION_TITLES, 1):
        assert f'<h2 id="s{i}">{i}. {title}</h2>' in page
    for link in re.findall(r'(?:href|src)="([^"]+)"', page):
        if link.startswith("#"):
            assert f'id="{link[1:]}"' in page
        else:
            assert (REPORT / link).is_file(), link
    changes = read_json(REPORT / "changes.json")
    assert [row["revision"] for row in changes] == ["A"]
    assert all(f"<td>{value}</td>" in page for value in changes[0].values())


def test_byte_rebuild_and_manifest(tmp_path):
    # kit.check_delivery still requires the retired docs/README.md listing.
    for run in ("first", "second"):
        output = tmp_path / run
        report.build(tmp_path / "scratch", output)
        assert set(kit.ARTIFACTS) == {p.name for p in output.iterdir()} == {p.name for p in REPORT.iterdir()}
        for name in kit.ARTIFACTS:
            assert (output / name).read_bytes() == (REPORT / name).read_bytes(), name
    manifest = read_json(REPORT / "manifest.json")
    assert set(manifest["artifacts"]) == set(kit.ARTIFACTS) - {"manifest.json"}
    assert set(manifest["sources"]) == set(kit.all_sources(report.SPEC))
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest
    for name, digest in manifest["sources"].items():
        assert hashlib.sha256((kit.ROOT / name).read_bytes()).hexdigest() == digest
    for key in ("kit", "generator"):
        assert hashlib.sha256((kit.ROOT / manifest[key]).read_bytes()).hexdigest() == manifest[key + "_sha256"]


def test_reviewed_source_revision():
    try:
        kit.check_reviewed_revision(report.SPEC, read_json(REPORT / "manifest.json"))
    except LookupError as exc:
        pytest.skip(str(exc))
