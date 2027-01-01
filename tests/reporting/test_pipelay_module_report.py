# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks, delivery integrity and offline links of the pipelay report (#3312).

Expected values come from the closed forms H1 to H6 written out in section 5 of
the report, never from the builder.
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
SCRIPT = ROOT / "scripts/reports/build_pipelay_module_report.py"
REPORT = ROOT / "docs/reports/modules/pipelay"
ARTIFACTS = {"index.html", "results.json", "changes.json", "README.md", "manifest.json"}
EXACT = {"rel": 1e-12, "abs": 0}


def builder():
    spec = importlib.util.spec_from_file_location("pipelay_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    """H1 to H6 of the report, section 5."""
    area = math.pi / 4 * (0.3239**2 - 0.2921**2)
    assert data["steel_area_m2"] == pytest.approx(area, **EXACT)
    ob, sb = data["overbend"], data["sagbend"]
    # H1: overbend, tension 0.4 MN, R = 150 m, f = 0.85.
    bend_ob = 207000 * 0.16195 / 150
    assert ob["axial_stress_MPa"] == pytest.approx(0.4 / area, **EXACT)
    assert ob["bending_stress_MPa"] == pytest.approx(bend_ob, **EXACT)
    assert ob["longitudinal_stress_MPa"] == pytest.approx(0.4 / area + bend_ob, **EXACT)
    assert ob["allowable_stress_MPa"] == pytest.approx(382.5, **EXACT)
    assert ob["utilisation"] == pytest.approx((0.4 / area + bend_ob) / 382.5, **EXACT)
    assert ob["percent_smys"] == pytest.approx((0.4 / area + bend_ob) / 4.5, **EXACT)
    assert ob["passes"] is True
    assert data["overbend_minimum_radius_m"] == pytest.approx(207000 * 0.16195 / 382.5, **EXACT)
    # H2: sagbend, compression -0.4 MN, R = 600 m, f = 0.72; F1 adds |N/A|.
    bend_sb = 207000 * 0.16195 / 600
    assert sb["axial_stress_MPa"] == pytest.approx(-0.4 / area, **EXACT)
    assert sb["bending_stress_MPa"] == pytest.approx(bend_sb, **EXACT)
    assert sb["longitudinal_stress_MPa"] == pytest.approx(0.4 / area + bend_sb, **EXACT)
    assert sb["allowable_stress_MPa"] == pytest.approx(324.0, **EXACT)
    assert sb["utilisation"] == pytest.approx((0.4 / area + bend_sb) / 324, **EXACT)
    # 81.872087 MPa / 450 MPa = 18.19379717 % SMYS.
    assert sb["percent_smys"] == pytest.approx((0.4 / area + bend_sb) / 4.5, **EXACT)
    assert sb["percent_smys"] == pytest.approx(18.19379717, abs=5e-9)
    assert sb["passes"] is True
    assert data["sagbend_minimum_radius_m"] == pytest.approx(207000 * 0.16195 / 324, **EXACT)
    # H3: crushing, SCF 1.2, crushing strain 0.002, FoS 1.
    cr = data["crushing"]
    assert cr["bending_strain"] == pytest.approx(0.16195 / 150, **EXACT)
    assert cr["concrete_strain"] == pytest.approx(1.2 * 0.16195 / 150, **EXACT)
    assert cr["allowable_strain"] == pytest.approx(0.002, **EXACT)
    assert cr["utilisation"] == pytest.approx(1.2 * 0.16195 / (150 * 0.002), **EXACT)
    assert cr["passes"] is True
    # H4: buoyancy of the 0.4239 m coated pipe, catenary H = w R, T = w (R + d).
    displaced = 1025 * 9.80665 * math.pi / 4 * 0.4239**2
    wsub = 2600 - displaced
    assert data["weight"]["displaced_N_per_m"] == pytest.approx(displaced, **EXACT)
    assert data["weight"]["submerged_N_per_m"] == pytest.approx(wsub, **EXACT)
    assert data["tension"]["horizontal_N"] == pytest.approx(wsub * 600, **EXACT)
    assert data["tension"]["top_N"] == pytest.approx(wsub * 650, **EXACT)
    # H5: R_min = F/(S w), FoS = 1000/R_min.
    rmin = 600 / 0.5  # H = wsub * 600 at touchdown, so wsub cancels.
    assert data["route"]["minimum_radius_m"] == pytest.approx(rmin, **EXACT)
    assert data["route"]["factor_of_safety"] == pytest.approx(1000 / rmin, **EXACT)
    # H6: weld length pi OD; 30 % governs over 50 mm; 0.25 m is inside the band.
    assert data["weld"]["total_length_m"] == pytest.approx(math.pi * 0.3239, **EXACT)
    assert data["weld"]["allowable_length_m"] == pytest.approx(0.3 * math.pi * 0.3239, **EXACT)
    assert data["weld"]["repair_accepted"] is True


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    """A consistent rebuild with a wrong value still fails the oracle."""
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["sagbend"]["longitudinal_stress_MPa"] = 70.0
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    manifest = json.loads((tmp_path / "out/manifest.json").read_text(encoding="utf-8"))
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((tmp_path / "out" / name).read_bytes()).hexdigest() == digest
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_nonfinite_result_is_refused():
    with pytest.raises(ValueError, match="finite"):
        builder().canonical_results({"inputs": {}, "steel_area_m2": math.nan})


def test_scratch_inside_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_rebuild_is_byte_identical(tmp_path):
    """Committed bytes equal two clean rebuilds; rebuild after a source change."""
    module = builder()
    module.build(tmp_path / "s1", tmp_path / "a")
    module.build(tmp_path / "s2", tmp_path / "b")
    assert {p.name for p in REPORT.iterdir()} == ARTIFACTS
    for name in ARTIFACTS:
        first = (tmp_path / "a" / name).read_bytes()
        assert first == (tmp_path / "b" / name).read_bytes(), name
        assert first == (REPORT / name).read_bytes(), (
            f"{name} is stale; rebuild with scripts/reports/build_pipelay_module_report.py")


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    assert set(manifest["artifacts"]) == ARTIFACTS - {"manifest.json"}
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path
    assert hashlib.sha256(SCRIPT.read_bytes()).hexdigest() == manifest["generator_sha256"]


def test_changes_match_revision_table():
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for row in changes:
        assert f"<td>{row['revision']}</td><td>{row['date']}</td>" in page


class _Links(HTMLParser):
    def __init__(self):
        super().__init__()
        self.hrefs, self.ids, self.h2 = [], set(), []

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        if "id" in attrs:
            self.ids.add(attrs["id"])
        if tag == "a" and "href" in attrs:
            self.hrefs.append(attrs["href"])
        if tag in {"script", "link", "img"} and (attrs.get("src") or attrs.get("href")):
            raise AssertionError(f"external asset in report: {attrs}")


def test_ten_sections_and_local_links_resolve():
    parser = _Links()
    parser.feed((REPORT / "index.html").read_text(encoding="utf-8"))
    assert {f"s{i}" for i in range(1, 11)} <= parser.ids
    for href in parser.hrefs:
        parts = urlsplit(href)
        if parts.scheme in {"http", "https"}:
            continue
        if not parts.path:
            assert parts.fragment in parser.ids, href
            continue
        assert (REPORT / unquote(parts.path)).resolve().exists(), href


def test_index_entry_points_to_report():
    assert (ROOT / "docs/reports/modules/pipelay/index.html").is_file()


def test_review_282_route_and_compression_are_distinct():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "1000 m route fails" in page
    assert "separate compression regression" in page


def test_review_282_concrete_multiplier_basis():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "assumed concrete-strain multiplier" in page
    assert "published Verley and Ness strain concentration factor" not in page
    assert "field-joint curvature" in page
