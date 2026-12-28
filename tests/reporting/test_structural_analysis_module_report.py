# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Independent wall-thickness hand arithmetic and separate delivery-integrity checks."""

import copy
import hashlib
import importlib.util
import json
import math
from html.parser import HTMLParser
from pathlib import Path
import re
import subprocess
import sys

import numpy as np
import pytest

from digitalmodel.structural.analysis import (
    DesignCode,
    DesignFactors,
    DesignLoads,
    PipeGeometry,
    PipeMaterial,
    WallThicknessAnalyzer,
)

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_structural_analysis_module_report.py"
REPORT = ROOT / "docs/reports/modules/structural_analysis"
ARTIFACTS = {"index.html", "results.json", "changes.json", "manifest.json", "README.md"}
REVISION = "bedd9be73f52ac124ebb287881fd6b3129226c31"

# Synthetic inputs [H], repeated here rather than read from the builder.
D, T, C, F = 0.324, 0.018, 0.001, 0.125
SMYS, SMTS, E, NU = 450e6, 535e6, 207e9, 0.3
P_I, P_E, M, TENSION = 30e6, 7e6, 100e3, 500e3
# Factors as implemented in the reviewed source [S]; not standards values.
GAMMA = 1.138 * 1.15 * 1.0  # pressure containment
GAMMA_OTHER = 1.14 * 1.15 * 1.0  # collapse, propagation and combined loading (#6112)
ALPHA_U, F_0, ALPHA_FAB = 0.96, 0.005, 1.0
F_D, F_C, F_P = 0.90 * 0.80, 0.70, 0.80  # pipeline zone; seamless pipe


def builder():
    spec = importlib.util.spec_from_file_location("structural_analysis_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=1e-12):
    """Roundoff-only tolerance unless a looser solver tolerance is stated."""
    assert actual == pytest.approx(expected, rel=rel, abs=0)


def collapse_root(t):
    """Smallest positive root of the collapse cubic at wall t, with 0.96 SMYS."""
    p_el = 2 * E * (t / D) ** 3 / (1 - NU ** 2)
    p_p = 2 * ALPHA_U * SMYS * ALPHA_FAB * t / D
    k = p_el * p_p * F_0 * D / t
    roots = np.roots([1.0, -p_el, -(p_p ** 2 + k), p_el * p_p ** 2])
    return p_el, p_p, min(r.real for r in roots if abs(r.imag) < 1e-6 * abs(r) and r.real > 0)


def hand():
    """Independent arithmetic of the implemented forms."""
    t1 = T * (1 - F) - C
    t2 = T - C
    f_cb = min(ALPHA_U * SMYS, ALPHA_U * SMTS / 1.15)
    p_b = 2 * t1 / (D - t1) * 2 / math.sqrt(3) * f_cb
    p_el, p_p, p_c = collapse_root(t1)
    p_c2 = collapse_root(t2)[2]  # the combined check uses t2
    p_pr = 35 * ALPHA_U * SMYS * ALPHA_FAB * (t2 / D) ** 2.5
    m_p = SMYS * ALPHA_FAB * (D - t2) ** 2 * t2
    s_p = SMYS * ALPHA_FAB * math.pi * (D - t2) * t2
    q = (P_I - P_E) / p_c2
    combined = math.sqrt((GAMMA_OTHER * M / m_p) ** 2 + (GAMMA_OTHER * TENSION / s_p) ** 2 + q ** 2)
    a_pb = 0.90 * (SMYS + SMTS) * t2 / (D - t2)  # D/t2 = 19.06 > 15: thin-wall branch
    a_pel = 2 * E * (T / D) ** 3 / (1 - NU ** 2)
    a_py = 2 * SMYS * T / D
    a_pc = a_pel * a_py / math.sqrt(a_pel ** 2 + a_py ** 2)
    a_ppr = 24 * SMYS * (T / D) ** 2.4
    return {
        "t1": t1, "t2": t2, "f_cb": f_cb, "p_b": p_b, "p_el": p_el, "p_p": p_p, "p_c": p_c, "p_c2": p_c2,
        "p_pr": p_pr, "m_p": m_p, "s_p": s_p, "q": q, "combined": combined,
        "dnv": {"pressure_containment": (P_I - P_E) / (p_b / GAMMA),
                "collapse": P_E / (p_c / GAMMA_OTHER),
                "propagation_buckling": P_E / (p_pr / GAMMA_OTHER)},
        "a_pb": a_pb, "a_pel": a_pel, "a_py": a_py, "a_pc": a_pc, "a_ppr": a_ppr,
        "api": {"burst": (P_I - P_E) / (F_D * a_pb), "collapse": P_E / (F_C * a_pc),
                "propagation": P_E / (F_P * a_ppr)},
    }


def assert_hand_balance(data):
    """Independent oracle; the report payload never supplies expected values."""
    h = hand()
    assert data["inputs"]["outer_diameter_m"] == D
    assert data["inputs"]["wall_thickness_m"] == T
    assert data["inputs"]["corrosion_allowance_m"] == C
    assert data["inputs"]["smys_pa"] == SMYS and data["inputs"]["smts_pa"] == SMTS
    assert data["inputs"]["internal_pressure_pa"] == P_I and data["inputs"]["external_pressure_pa"] == P_E
    close(data["geometry"]["t1_m"], h["t1"])
    close(data["geometry"]["t2_m"], h["t2"])
    dnv = data["dnv_pressure_only"]
    detail = dnv["details"]
    close(detail["pressure_containment"]["f_cb"], h["f_cb"])
    close(detail["pressure_containment"]["p_b"], h["p_b"])
    close(detail["collapse"]["p_el"], h["p_el"])
    close(detail["collapse"]["p_p"], h["p_p"])
    assert abs(detail["collapse"]["p_c"] - h["p_c"]) <= 2.0  # 1 Pa bisection stop
    assert abs(detail["combined_loading"]["p_c"] - h["p_c2"]) <= 2.0
    close(detail["propagation_buckling"]["p_pr"], h["p_pr"])
    for name, expected in h["dnv"].items():
        close(dnv["checks"][name], expected, rel=1e-7)
    close(dnv["checks"]["combined_loading"], abs(h["q"]), rel=1e-7)
    assert dnv["governing_check"] == "propagation_buckling"
    assert dnv["is_safe"] is True and dnv["unevaluated_loads"] == []
    loaded = data["dnv_loaded"]
    close(loaded["details"]["combined_loading"]["M_p"], h["m_p"])
    close(loaded["details"]["combined_loading"]["S_p"], h["s_p"])
    close(loaded["checks"]["combined_loading"], h["combined"], rel=1e-7)
    api = data["api_pressure_only"]
    close(api["details"]["burst"]["p_b"], h["a_pb"])
    close(api["details"]["collapse"]["p_el"], h["a_pel"])
    close(api["details"]["collapse"]["p_y"], h["a_py"])
    close(api["details"]["collapse"]["p_c"], h["a_pc"])
    close(api["details"]["propagation"]["p_pr"], h["a_ppr"])
    for name, expected in h["api"].items():
        close(api["checks"][name], expected)
    assert api["governing_check"] == "propagation" and api["is_safe"] is True
    moment = data["api_with_moment"]
    assert moment["is_safe"] is False and moment["unevaluated_loads"] == ["bending_moment"]
    close(moment["max_utilisation"], h["api"]["propagation"])
    assert [(row["field"], row["rejected"]) for row in data["input_domain"]] == [
        ("poissons_ratio", True), ("youngs_modulus", True)]


def test_public_api_matches_hand_arithmetic():
    """Exercise normal public imports independently of report generation."""
    h = hand()
    geometry = PipeGeometry(D, T, corrosion_allowance=C, fabrication_tolerance=F)
    material = PipeMaterial("synthetic", SMYS, SMTS, E, NU)
    loads = DesignLoads(P_I, P_E, M, TENSION)
    dnv = WallThicknessAnalyzer(geometry, material, loads, DesignFactors(), DesignCode.DNV_ST_F101)
    result = dnv.perform_analysis()
    for name, expected in h["dnv"].items():
        close(result.checks[name], expected, rel=1e-7)
    close(result.checks["combined_loading"], h["combined"], rel=1e-7)
    # The direct analyzer methods agree with the registered strategy.
    close(dnv.check_pressure_containment()[0], h["dnv"]["pressure_containment"])
    close(dnv.check_propagation_buckling()[0], h["dnv"]["propagation_buckling"])
    api = WallThicknessAnalyzer(geometry, material, DesignLoads(P_I, P_E), DesignFactors(), DesignCode.API_RP_1111)
    close(api.check_api_burst()[0], h["api"]["burst"])
    close(api.check_api_collapse()[0], h["api"]["collapse"])
    close(api.check_api_propagation()[0], h["api"]["propagation"])


def build_delivery(path):
    output = path / "output"
    subprocess.run(
        [sys.executable, str(SCRIPT), "--scratch", str(path / "scratch"),
         "--output-dir", str(output)], cwd=ROOT, check=True,
        capture_output=True, text=True, timeout=60,
    )
    return output


def test_rebuild_is_byte_identical(tmp_path):
    first = build_delivery(tmp_path / "first")
    second = build_delivery(tmp_path / "second")
    assert {path.name for path in first.iterdir()} == ARTIFACTS
    assert {path.name for path in second.iterdir()} == ARTIFACTS
    for name in ARTIFACTS:
        assert (first / name).read_bytes() == (second / name).read_bytes()
        assert (first / name).read_bytes() == (REPORT / name).read_bytes()


def test_report_values_have_independent_oracles(tmp_path):
    """Neither production replay nor regenerated hashes supply expected numbers."""
    assert_hand_balance(json.loads((REPORT / "results.json").read_text()))
    assert_hand_balance(builder().calculate(tmp_path / "calculation"))


def assert_manifest(directory):
    manifest = json.loads((directory / "manifest.json").read_text())
    assert set(manifest["artifacts"]) == ARTIFACTS - {"manifest.json"}
    assert manifest["reviewed_source_revision"] == REVISION
    # #8557: the revision is a commit of main holding the calculation of
    # revisions A to D. #8978: it is the calculation baseline, not the holder
    # of the hashed bytes, which are the current files.
    # #8730: the hashed files are the current calculation source.
    assert manifest["reviewed_source_revision_role"] == "calculation baseline of revisions A to D"
    assert "current calculation source" in manifest["calculation_source"]
    assert "#6112" in manifest["calculation_source"]
    assert manifest["sources_basis"] == "current bytes at the commit that carries this manifest"
    differs = manifest["sources_differing_from_baseline"]
    assert set(differs) <= set(manifest["sources"])
    assert "#8970" in differs["src/digitalmodel/structural/analysis/wall_thickness.py"]
    assert manifest["changed_since_review"] == [
        name for name, reviewed in manifest["reviewed_sources"].items()
        if hashlib.sha256((ROOT / name).read_bytes()).hexdigest() != reviewed
    ]
    assert set(manifest["reviewed_sources"]) <= set(manifest["sources"])
    # A package file changed since review must carry a reason.
    assert set(manifest["changed_since_review"]) <= set(differs)
    assert manifest["sources"]
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((directory / name).read_bytes()).hexdigest() == digest
    for name, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / name).read_bytes()).hexdigest() == digest
    assert manifest["sources"][SCRIPT.relative_to(ROOT).as_posix()] == hashlib.sha256(SCRIPT.read_bytes()).hexdigest()


def test_manifest_binds_delivered_bytes(tmp_path):
    assert_manifest(REPORT)
    assert_manifest(build_delivery(tmp_path / "manifest"))


@pytest.mark.parametrize("factor", [2, -1])
def test_tampered_result_is_detected(tmp_path, monkeypatch, factor):
    """Even coherent regeneration of wrong values fails the independent oracle."""
    build = builder()
    original = build.calculate

    def changed(scratch):
        data = copy.deepcopy(original(scratch))
        data["dnv_pressure_only"]["checks"]["propagation_buckling"] *= factor
        return data

    monkeypatch.setattr(build, "calculate", changed)
    destination = tmp_path / "coherent"
    build.build(tmp_path / "scratch", destination)
    assert_manifest(destination)  # Internally consistent bytes are insufficient.
    damaged = json.loads((destination / "results.json").read_text())
    with pytest.raises(AssertionError):
        assert_hand_balance(damaged)
    damaged["dnv_pressure_only"]["checks"]["propagation_buckling"] /= factor
    damaged["api_pressure_only"]["checks"]["burst"] *= -1
    (destination / "results.json").write_text(json.dumps(damaged))
    with pytest.raises(AssertionError):
        assert_manifest(destination)
    with pytest.raises(AssertionError):
        assert_hand_balance(damaged)


class Links(HTMLParser):
    def __init__(self):
        super().__init__()
        self.targets = []
        self.ids = set()
        self.scripts = []

    def handle_starttag(self, tag, attributes):
        attrs = dict(attributes)
        if "id" in attrs:
            self.ids.add(attrs["id"])
        for key in ("href", "src"):
            if key in attrs:
                self.targets.append(attrs[key])
        if tag == "script" and "src" in attrs:
            self.scripts.append(attrs["src"])


def test_report_links_and_required_sections():
    page = (REPORT / "index.html").read_text()
    parsed = Links()
    parsed.feed(page)
    assert not parsed.scripts
    assert len(re.findall(r'<h2 id="s\d+">', page)) == 10
    for number in range(1, 11):
        assert f"s{number}" in parsed.ids
    assert page.index("Revision history") < page.index('<h2 id="s2">')
    for target in parsed.targets:
        assert not target.startswith("http"), target  # no external source is cited
        filename, _, anchor = target.partition("#")
        if filename:
            assert (REPORT / filename).is_file(), target
        elif anchor:
            assert anchor in parsed.ids, target
    for term in ("NOT_EVALUATED", "synthetic", "as implemented", "Table 8. Numbers and sources",
                 REVISION, "changes-panel", 'class="hs-doc"', "pipe_capacity"):
        assert term in page
    embedded = re.search(r'<script id="calculation" type="application/json">(.*?)</script>', page, re.S)
    assert json.loads(embedded[1]) == json.loads((REPORT / "results.json").read_text())
    for change in json.loads((REPORT / "changes.json").read_text()):
        assert all(html_value in page for html_value in (change["revision"], change["date"]))
        assert change["change"].replace("'", "&#x27;") in page
    changes = json.loads((REPORT / "changes.json").read_text())
    assert changes[-4]["revision"] == "D" and "#6112" in changes[-4]["change"]
    assert changes[-3]["revision"] == "E" and "#8557" in changes[-3]["change"]
    assert changes[-2]["revision"] == "F" and "#8970" in changes[-2]["change"]
    assert changes[-1]["revision"] == "G" and "#8730" in changes[-1]["change"]
    assert changes[-1]["revision"] == "G" and "2005 collapse" in changes[-1]["change"]
    # #8730: the reviewed revision no longer claims the bytes hashed today.
    assert "a commit of main that holds the package files hashed" not in page
    assert "Calculation baseline: <code>" + REVISION in page
    assert "The current calculation source is the package files hashed in section 10" in page
    assert "differs from the baseline: #8970" in page
    manifest = json.loads((REPORT / "manifest.json").read_text())
    differs = manifest["sources_differing_from_baseline"]
    for name, reviewed in manifest["reviewed_sources"].items():
        current = manifest["sources"][name]
        if current == reviewed:
            note = "byte-identical at the baseline"
        else:
            note = (f"differs from the baseline: {differs[name]}; changed since the reviewed revision, "
                    f"where its SHA-256 was <code>{reviewed}</code>")
        assert f"<code>{name}</code>; SHA-256: <code>{current}</code>; {note}</li>" in page
    assert "Public package source at reviewed revision" not in page


def test_baseline_claim_matches_git_history():
    """#8978: each hashed file is byte-identical at the baseline unless listed.

    Needs the baseline commit in the local history; a shallow clone skips.
    """
    manifest = json.loads((REPORT / "manifest.json").read_text())
    differs = manifest["sources_differing_from_baseline"]
    probe = subprocess.run(["git", "cat-file", "-e", f"{REVISION}^{{commit}}"],
                           cwd=ROOT, capture_output=True)
    if probe.returncode:
        pytest.skip("baseline commit not in local history")
    for path, digest in manifest["sources"].items():
        shown = subprocess.run(["git", "show", f"{REVISION}:{path}"], cwd=ROOT,
                               capture_output=True, check=True).stdout
        same = hashlib.sha256(shown).hexdigest() == digest
        assert same == (path not in differs), path


def test_index_points_to_report():
    assert (ROOT / "docs/reports/modules/structural_analysis/index.html").is_file()


def test_results_replay_public_api_separately(tmp_path):
    """Production replay checks freshness only, independently of the oracle."""
    data = builder().calculate(tmp_path / "replay")
    i = data["inputs"]
    geometry = PipeGeometry(i["outer_diameter_m"], i["wall_thickness_m"],
                            corrosion_allowance=i["corrosion_allowance_m"])
    material = PipeMaterial("synthetic", i["smys_pa"], i["smts_pa"])
    fresh = WallThicknessAnalyzer(
        geometry, material, DesignLoads(i["internal_pressure_pa"], i["external_pressure_pa"]),
        DesignFactors(), DesignCode.API_RP_1111,
    ).perform_analysis()
    assert data["api_pressure_only"]["checks"] == fresh.checks


def test_scratch_must_be_external(tmp_path):
    with pytest.raises(ValueError, match="outside"):
        builder().build(ROOT / "scratch", tmp_path / "output")


def test_embedded_values_are_escaped(tmp_path, monkeypatch):
    build = builder()
    original = build.calculate

    def hostile(scratch):
        data = original(scratch)
        data["inputs"]["pressure_reference"] = '</script><script>alert("text")</script>'
        return data

    monkeypatch.setattr(build, "calculate", hostile)
    output = tmp_path / "escaped"
    build.build(tmp_path / "scratch", output)
    page = (output / "index.html").read_text()
    assert '</script><script>alert("text")' not in page
    assert "&lt;/script&gt;" in page
    embedded = re.search(r'<script id="calculation" type="application/json">(.*?)</script>', page, re.S)
    assert json.loads(embedded[1])["inputs"]["pressure_reference"].startswith("</script>")


@pytest.mark.parametrize("code,check,ratio", [
    (DesignCode.DNV_ST_F101, "pressure_containment", 1.045101),
    (DesignCode.API_RP_1111, "burst", 1.075132),
])
def test_recheck_corrosion_at_analysis(code, check, ratio):
    pipe = PipeGeometry(D, T, C)
    analyzer = WallThicknessAnalyzer(
        pipe, PipeMaterial("synthetic", SMYS, SMTS), DesignLoads(45e6, P_E),
        DesignFactors(), code,
    )
    # 38 MPa divided by the worked design resistances of 36.360 and 35.344 MPa.
    assert analyzer.perform_analysis().checks[check] == pytest.approx(ratio)
    pipe.corrosion_allowance = -C
    with pytest.raises(ValueError, match="Corrosion allowance"):
        analyzer.perform_analysis()


def test_collapse_2005_exception():
    result = WallThicknessAnalyzer(
        PipeGeometry(D, T, C), PipeMaterial("synthetic", SMYS, SMTS),
        DesignLoads(P_I, P_E), DesignFactors(), DesignCode.DNV_ST_F101, edition=2005,
    ).perform_analysis()
    assert result.checks["collapse"] == pytest.approx(P_E * 1.1 * GAMMA_OTHER / collapse_root(T - C)[2])
    page = (REPORT / "index.html").read_text()
    assert "2013 collapse" in page and "2005 collapse uses t2" in page and "divisor 1.1" in page


@pytest.mark.parametrize("key", [2007, 2021])
def test_legacy_factor_mapping(key):
    from digitalmodel.citations.edition_evidence import EditionLabelWarning

    with pytest.warns(EditionLabelWarning):
        result = WallThicknessAnalyzer(
            PipeGeometry(D, T, C), PipeMaterial("synthetic", SMYS, SMTS),
            DesignLoads(P_I, P_E), DesignFactors(), DesignCode.DNV_ST_F101, edition=key,
        ).perform_analysis()
    assert result.code_reference == "DNV-OS-F101 (2013)"
    assert result.max_utilisation == pytest.approx(0.962474)
    assert "2007 and 2021 warn and run as DNV-OS-F101 (2013)" in (REPORT / "index.html").read_text()


def test_pipe_capacity_overlap():
    linked = json.loads((REPORT.parent / "pipe_capacity/results.json").read_text())
    burst = linked["rp1111_burst_MPa"]["15"]
    assert burst == pytest.approx(0.9**2 * 985 * 15 / 285)
    assert f"API RP 1111 burst ({burst:.3f} MPa" in (REPORT / "index.html").read_text()


def test_reviewed_digests_are_the_bytes_of_the_reviewed_revision():
    """#8730: the pinned reviewed digests are read back from the reviewed commit."""
    manifest = json.loads((REPORT / "manifest.json").read_text())
    for name, reviewed in manifest["reviewed_sources"].items():
        shown = subprocess.run(["git", "show", f"{REVISION}:{name}"], cwd=ROOT, capture_output=True)
        if shown.returncode:
            pytest.skip("reviewed revision is not in this clone")
        assert hashlib.sha256(shown.stdout).hexdigest() == reviewed, name
