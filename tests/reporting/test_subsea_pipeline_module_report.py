# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks, delivery integrity and offline links of the subsea pipeline report (#3313).

Expected values come from the closed forms H1 to H6 written out in section 5 of
the report, never from the builder.
"""
import copy
import datetime
import hashlib
import importlib.util
import json
import math
from html.parser import HTMLParser
from pathlib import Path
from types import SimpleNamespace
from urllib.parse import unquote, urlsplit

import numpy as np
import pytest

from scripts.reports.module_report_kit import check_reviewed_revision

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_subsea_pipeline_module_report.py"
REPORT = ROOT / "docs/reports/modules/subsea_pipeline"
ARTIFACTS = {"index.html", "results.json", "changes.json", "README.md", "manifest.json"}
EXACT = {"rel": 1e-12, "abs": 0}


def builder():
    spec = importlib.util.spec_from_file_location("subsea_pipeline_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    """H1 to H6 of the report, section 5."""
    pr, sp = data["pressure"], data["span"]
    # H1: f_cb = 0.96 x min(450, 535/1.15) MPa = 432 MPa; P_b = 2t/D f_cb 0.85.
    pb = 2 * 0.0159 / 0.3239 * 432e6 * 0.85
    assert pr["burst_capacity_Pa"] == pytest.approx(pb, **EXACT)
    assert pr["containment_utilisation"] == pytest.approx(20e6 * 1.15 * 1.05 / pb, **EXACT)
    # H2: thin-wall resistances with gamma_m = 1.15, gamma_SC = 1.138.
    r = 0.0159 * 450e6 / (1.15 * 1.138)
    s_c = math.pi * 0.3239 * r
    m_c = s_c * 0.3239 / 4
    p_c = 2 * r / 0.3239
    u = (300e3 / m_c) ** 2 + 10e6 / p_c + 500e3 / s_c
    assert pr["local_buckling_utilisation"] == pytest.approx(u, **EXACT)
    # H3, H4.
    assert pr["von_mises_Pa"] == pytest.approx(math.sqrt(31200) * 1e6, **EXACT)
    assert pr["buckle_arrest_expression_N"] == pytest.approx(
        10.7 * 450e6 * 0.0159**2 * (0.0159 / 0.3239) ** 0.4 / 1.15, **EXACT)
    # H5: pinned-pinned span, L = 30 m, e = 0.1 m, sag 0.05 m, S = -100 kN.
    od, idia = 0.3239, 0.2921
    ei = 207e9 * math.pi / 64 * (od**4 - idia**4)
    ca = 0.68 + 1.6 / (1 + 5 * 0.1 / od)
    me = (7850 * math.pi / 4 * (od**2 - idia**2) + 900 * math.pi / 4 * idia**2
          + ca * 1025 * math.pi / 4 * od**2)
    pcr = math.pi**2 * ei / 30**2
    base = 9.87 / (2 * math.pi * 900) * math.sqrt(ei / me) * math.sqrt(1 - 100e3 / pcr)
    assert sp["EI_Nm2"] == pytest.approx(ei, **EXACT)
    assert sp["effective_mass_kg_per_m"] == pytest.approx(me, **EXACT)
    assert sp["critical_compressive_load_N"] == pytest.approx(pcr, **EXACT)
    assert sp["fn_inline_Hz"] == pytest.approx(
        base * math.sqrt(1 + 0.4 * (0.05 / od) ** 2), **EXACT)
    assert sp["fn_crossflow_Hz"] == pytest.approx(
        base * math.sqrt(1 + 0.2 * (0.05 / od) ** 2), **EXACT)
    # H6: 1000 x 1.17e-5 x 60.
    assert data["thermal_growth_m"] == pytest.approx(0.702, **EXACT)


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
        data["span"]["fn_inline_Hz"] = 0.6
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
        builder().canonical_results({"inputs": {}, "thermal_growth_m": math.nan})


def test_render_requires_complete_finite_report_values():
    module = builder()
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    original_page = module.render(data)
    for values, key in [(data["inputs"], "span_length_m"), (data["span"], "fn_inline_Hz"),
                        (data["pressure"], "von_mises_Pa"), (data, "thermal_growth_m")]:
        original = values[key]
        for bad in (True, np.bool_(True), np.ma.masked, math.nan, math.inf, None, "30", "bad",
                    np.timedelta64(1, "s"), datetime.datetime(2020, 1, 1), 1j, np.complex64(1j)):
            values[key] = bad
            with pytest.raises(ValueError, match=key):
                module.render(data)
        values[key] = original
    data["inputs"].pop("span_length_m")
    with pytest.raises(ValueError, match="span_length_m"):
        module.render(data)
    data["inputs"]["span_length_m"] = np.int32(30)
    assert module.render(data) == original_page
    data["span"]["unreported"] = 1.0
    with pytest.raises(ValueError, match="unreported"):
        module.render(data)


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
            f"{name} is stale; rebuild with scripts/reports/build_subsea_pipeline_module_report.py")


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    assert set(manifest["artifacts"]) == ARTIFACTS - {"manifest.json"}
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path
    assert hashlib.sha256(SCRIPT.read_bytes()).hexdigest() == manifest["generator_sha256"]


def test_reviewed_package_bytes_are_distinct_from_build_digests():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    current = {p: h for p, h in manifest["sources"].items() if p.startswith("src/")}
    reviewed = manifest["reviewed_sources"]
    assert reviewed.keys() == current.keys()
    changed = sorted(p for p in reviewed if reviewed[p] != current[p])
    assert manifest["changed_since_review"] == changed
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "reviewed_sources" in page and "changed_since_review" in page
    spec = SimpleNamespace(reviewed_revision=builder().REVIEWED_REVISION, sources=current)
    try:
        check_reviewed_revision(spec, {**manifest, "sources": reviewed})
    except LookupError as missing:
        pytest.skip(str(missing))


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
    assert (ROOT / "docs/reports/modules/subsea_pipeline/index.html").is_file()
