# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the survey_qa module report.

Expected values are the hand calculations H1 to H5 of the report, section 5,
never builder output. The delivery check follows docs/reports/modules/README.md:
the report folder holds index.html; docs/README.md is not required to list it.
"""
import copy
import hashlib
import importlib.util
import json
import math
from html.parser import HTMLParser
from pathlib import Path
from urllib.parse import unquote, urlsplit

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_survey_qa_module_report.py"
REPORT = ROOT / "docs/reports/modules/survey_qa"
EXACT = {"rel": 1e-12, "abs": 1e-15}
TAN = math.tan(math.radians(0.5))
Y = (-10.0, -5.0, 0.0, 5.0, 10.0)
NOISE = (0.01, 0.0, 0.0, 0.0, 0.0)


def builder():
    spec = importlib.util.spec_from_file_location("survey_qa_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    # Synthetic profiles: z_f = 20 + y tan r + n, z_r = 20 - y tan r.
    ro = data["roll"]
    assert ro["forward_depth_m"] == pytest.approx([20 + y * TAN + n for y, n in zip(Y, NOISE)], **EXACT)
    assert ro["reverse_depth_m"] == pytest.approx([20 - y * TAN for y in Y], **EXACT)
    # H1: mean y = 0, sum y^2 = 250, b = 2 tan r + sum(y n)/250 = 2 tan r - 0.0004.
    assert ro["roll_deg"] == pytest.approx(math.degrees(math.atan(TAN - 0.0002)), **EXACT)
    assert ro["vertical_offset_m"] == pytest.approx(0.002, **EXACT)
    # Residuals 0.004, -0.004, -0.002, 0, 0.002 m; RMS = sqrt(40e-6 / 5).
    assert ro["fit_rmse_m"] == pytest.approx(math.sqrt(8e-6), **EXACT)
    assert ro["sample_count"] == 5
    # H2: corrected z_f = 20 + n + 0.0002 y, z_r = 20 - 0.0002 y.
    co = data["corrected"]
    assert co["forward_depth_m"] == pytest.approx([20 + n + 0.0002 * y for y, n in zip(Y, NOISE)], **EXACT)
    assert co["reverse_depth_m"] == pytest.approx([20 - 0.0002 * y for y in Y], **EXACT)
    assert co["max_abs_mismatch_m"] == pytest.approx(0.006, **EXACT)
    # Wrong sign: 4 y tan r - 0.0004 y + n, largest at y = 10 m.
    assert data["wrong_sign_max_abs_mismatch_m"] == pytest.approx(40 * TAN - 0.004, **EXACT)
    # H3 to H5.
    assert data["pitch_deg"] == pytest.approx(math.degrees(math.atan(0.7 / 40)), **EXACT)
    assert data["yaw_deg"] == pytest.approx(math.degrees(math.atan(0.5 / 20)), **EXACT)
    assert data["latency_s"] == pytest.approx(0.08, **EXACT)
    assert data["refused"] == [
        "ReciprocalSwaths mapping keys", "ReciprocalSwaths text profiles",
        "ReciprocalSwaths byte-string profile",
        "estimate_pitch text shift", "estimate_pitch Boolean depth",
        "estimate_pitch depth = nan", "estimate_latency equal speeds", "estimate_yaw equal coordinates",
        "ReciprocalSwaths one coordinate", "synthetic_roll_swaths roll = 90"]
    assert "f1" not in data  # Invalid observations no longer produce pitch or swath values.
    # F2 (open): the generated apparent depth is reported as depth_m.
    assert data["f2_message"] == "depth_m must be positive"


def test_f3_pitch_ratio_overflow_returns_exactly_90_degrees():
    """Characterize the open finding before the report rounds any numbers."""
    from digitalmodel.subsea.survey_qa import estimate_pitch

    shift, depth = 1e308, 1e-308
    assert math.isfinite(shift) and math.isfinite(depth) and depth > 0
    assert shift / depth == math.inf
    pitch = estimate_pitch(shift, depth_m=depth)
    assert pitch == 90.0

    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert data["f3"] == {"along_track_shift_m": shift, "depth_m": depth, "pitch_deg": pitch}
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    findings = page.split('<h2 id="s8">', 1)[1].split('<h2 id="s9">', 1)[0]
    assert "F3 (open)" in findings and "90.0°" in findings


def test_refusals_are_individual_list_items():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    checks = page.split('<h2 id="s6">', 1)[1].split('<h2 id="s7">', 1)[0]
    refused = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["refused"]
    assert "<ul>" in checks and "</ul>" in checks
    assert checks.count("<li>") == len(refused)
    for label in refused:
        assert f"<li>{label}</li>" in checks


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


@pytest.mark.parametrize("key", ["roll_deg", "fit_rmse_m"])
def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch, key):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["roll"][key] *= 1.01
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_scratch_inside_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")
    assert not (ROOT / "scratch-in-checkout").exists()


class Links(HTMLParser):
    def __init__(self):
        super().__init__()
        self.hrefs, self.ids = [], set()

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        if "id" in attrs:
            self.ids.add(attrs["id"])
        if tag == "a" and "href" in attrs:
            self.hrefs.append(attrs["href"])
        if tag in {"script", "link", "img"} and (attrs.get("src") or attrs.get("href")):
            raise AssertionError(f"external asset in report: {attrs}")


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    kit, spec = module.kit, module.SPEC
    module.build(tmp_path / "s1", tmp_path / "a")
    module.build(tmp_path / "s2", tmp_path / "b")
    assert {p.name for p in REPORT.iterdir()} == set(kit.ARTIFACTS)
    for name in kit.ARTIFACTS:
        first = (tmp_path / "a" / name).read_bytes()
        assert first == (tmp_path / "b" / name).read_bytes(), name
        assert first == (REPORT / name).read_bytes(), f"{name} is stale; rebuild with {spec.builder}"
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    assert set(manifest["artifacts"]) == set(kit.ARTIFACTS) - {"manifest.json"}
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path
    assert manifest["generator_sha256"] == hashlib.sha256(SCRIPT.read_bytes()).hexdigest()
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    parser = Links()
    parser.feed(page)
    assert {f"s{i}" for i in range(1, 11)} <= parser.ids
    for href in parser.hrefs:
        parts = urlsplit(href)
        if parts.scheme in {"http", "https"}:
            continue
        if not parts.path:
            assert parts.fragment in parser.ids, href
            continue
        assert (REPORT / unquote(parts.path)).resolve().exists(), href
    for row in json.loads((REPORT / "changes.json").read_text(encoding="utf-8")):
        assert f"<td>{row['revision']}</td><td>{row['date']}</td>" in page
    assert "NOT_EVALUATED" in page and "F1 (fixed)" in page and "F2 (open" in page
    # Index rule of docs/reports/modules/README.md (#8157).
    assert (REPORT / "index.html").is_file()


def test_package_sources_match_the_reviewed_revision():
    module = builder()
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    # Resolve the commit carrying the delivery on this history, even after a squash.
    from dataclasses import replace

    delivery = module.kit._git("log", "-1", "--format=%H", "--", "docs/reports/modules/survey_qa/manifest.json")
    assert delivery.returncode == 0
    revision = delivery.stdout.decode().strip()
    module.kit.check_reviewed_revision(
        replace(module.SPEC, reviewed_revision=revision),
        {**manifest, "reviewed_source_revision": revision},
    )
    assert manifest["reviewed_source_revision_role"] == "baseline for revisions A to C"
    try:
        module.kit.check_reviewed_revision(module.SPEC, {**manifest, "sources": manifest["baseline_sources"]})
    except LookupError as exc:
        pytest.skip(str(exc))


def test_reviewed_revision_is_on_the_checked_out_history():
    # A branch-only commit passes the check above where that branch was fetched
    # and fails in a CI checkout of main (issue 8762).
    import subprocess

    revision = builder().SPEC.reviewed_revision
    git = ["git", "-C", str(ROOT)]
    if subprocess.run([*git, "rev-parse", "--is-shallow-repository"],
                      capture_output=True, text=True).stdout.strip() == "true":
        pytest.skip("shallow checkout: history is incomplete")
    ancestor = subprocess.run([*git, "merge-base", "--is-ancestor", revision, "HEAD"],
                              capture_output=True)
    assert ancestor.returncode == 0, f"reviewed revision {revision} is not an ancestor of HEAD"


def test_reviewed_revision_is_on_main():
    # A squash merge drops the pull request's own commits, so a revision that is
    # only an ancestor of the branch head vanishes from main (issue 8762).
    import subprocess

    revision = builder().SPEC.reviewed_revision
    git = ["git", "-C", str(ROOT)]
    main = subprocess.run([*git, "rev-parse", "--verify", "--quiet", "origin/main^{commit}"],
                          capture_output=True, text=True).stdout.strip()
    if not main or subprocess.run([*git, "rev-parse", "--is-shallow-repository"],
                                  capture_output=True, text=True).stdout.strip() == "true":
        pytest.skip("no full origin/main history in this checkout")
    ancestor = subprocess.run([*git, "merge-base", "--is-ancestor", revision, main],
                              capture_output=True)
    assert ancestor.returncode == 0, f"reviewed revision {revision} is not on origin/main"


def test_rendered_hand_figures_match_the_closed_forms():
    steps = (REPORT / "index.html").read_text(encoding="utf-8").split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    assert f"= {math.degrees(math.atan(TAN - 0.0002)):.6f}°" in steps
    assert "√(8 × 10⁻⁶) = 0.002828 m" in steps
    assert f"= {40 * TAN - 0.004:.6f} m" in steps
    assert f"atan(0.0175) = {math.degrees(math.atan(0.0175)):.6f}°" in steps
    assert f"atan(0.025) = {math.degrees(math.atan(0.025)):.6f}°" in steps
    assert "t = 0.32/(6 − 2) = 0.080000 s" in steps


def test_noaa_manual_date_matches_cover():
    # The NOAA download filename retains 2020. The cover dates the manual February 2021.
    for path in (REPORT / "index.html", ROOT / builder().PACKAGE / "patch_test.py",
                 ROOT / "docs/domains/subsea/survey_qa/patch_test_example.md"):
        text = path.read_text(encoding="utf-8")
        assert "Field Procedures Manual (February 2021)" in text
        assert "Field Procedures Manual (2020)" not in text
        assert "field_procedures_manual_2020.pdf" in text
