# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks, delivery integrity and offline links of the jacket_topside module report.

Expected values come from the closed forms H1 to H7 written out in section 5 of
the report, never from the builder. All inputs are the synthetic basis in the
builder's ``INPUTS``; the literals below repeat them so a changed input fails.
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
SCRIPT = ROOT / "scripts/reports/build_jacket_topside_module_report.py"
REPORT = ROOT / "docs/reports/modules/jacket_topside"
ARTIFACTS = {"index.html", "results.json", "changes.json", "README.md", "manifest.json"}
EXACT = {"rel": 1e-12, "abs": 0}


def builder():
    spec = importlib.util.spec_from_file_location("jacket_topside_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def _fa(kl, D=36.0, t=1.0, Fy=50.0, E=29000.0):
    """H1 and H2: Eq. 3.2.2-1/-2 for D/t <= 60 (no local-buckling reduction)."""
    d = D - 2 * t
    r = math.sqrt((math.pi / 64 * (D**4 - d**4)) / (math.pi / 4 * (D**2 - d**2)))
    sl = kl / r
    cc = math.sqrt(2 * math.pi**2 * E / Fy)
    if sl < cc:
        rho = sl / cc
        return (1 - rho**2 / 2) * Fy / (5 / 3 + 3 * rho / 8 - rho**3 / 8), sl
    return 12 * math.pi**2 * E / (23 * sl**2), sl


def _combined(kl, fa=10.0, fb=12.0, cm=0.85, E=29000.0):
    """H4 with Fb = 36.6 ksi (H3)."""
    Fa, sl = _fa(kl)
    if fa / Fa <= 0.15:
        return fa / Fa + fb / 36.6
    fe = math.inf if sl == 0 else 12 * math.pi**2 * E / (23 * sl**2)
    return max(fa / Fa + cm * fb / ((1 - fa / fe) * 36.6), fa / 30.0 + fb / 36.6)


def _joint(pc):
    """H5 to H7: T/Y joint, chord 36 x 1.000 in, brace 20 x 0.625 in at 45 degrees."""
    beta, gamma, fs = 20 / 36, 18.0, 1.6
    py = 50 * math.pi / 4 * (36**2 - 34**2)
    mp = 50 * (36**3 - 34**3) / 6
    ax, mo = fs * pc / py, fs * 1000.0 / mp
    a2 = ax**2 + mo**2
    qf_axial = 1 + 0.3 * ax - 0.8 * a2
    qf_moment = 1 + 0.2 * ax - 0.4 * a2
    qu_axial = 2.8 + 34.4 * beta**1.6
    qu_ipb = 17.6 * beta**1.2
    qu_opb = 2.5 + 8.1 * beta**2.6
    unit = 50 * 1.0**2 / (fs * math.sin(math.radians(45)))
    pa = qu_axial * qf_axial * unit
    ma_ipb = qu_ipb * qf_moment * unit * 20
    ma_opb = qu_opb * qf_moment * unit * 20
    ir = 150 / pa + (500 / ma_ipb) ** 2 + 300 / ma_opb
    return {"qf_axial": qf_axial, "qf_moment": qf_moment, "qu_axial": qu_axial, "qu_ipb": qu_ipb,
            "qu_opb": qu_opb, "pa": pa, "ma_ipb": ma_ipb, "ma_opb": ma_opb, "ir": ir}


def assert_hand_values(data):
    """H1 to H7 of the report, section 5."""
    m = data["member"]
    # H1: A = 35 pi in^2, I = 5363.75 pi in^4.
    assert m["area_in2"] == pytest.approx(35 * math.pi, **EXACT)
    assert m["inertia_in4"] == pytest.approx(5363.75 * math.pi, **EXACT)
    assert m["radius_of_gyration_in"] == pytest.approx(math.sqrt(5363.75 / 35), **EXACT)
    assert m["slenderness"] == pytest.approx(480 / math.sqrt(5363.75 / 35), **EXACT)
    assert m["dt_ratio"] == pytest.approx(36.0, **EXACT)
    # H2: Cc and Fa.
    assert m["Cc"] == pytest.approx(math.sqrt(2 * math.pi**2 * 29000 / 50), **EXACT)
    assert m["Fa_ksi"] == pytest.approx(_fa(480.0)[0], **EXACT)
    assert m["Fa_ksi"] == pytest.approx(26.003, abs=5e-4)  # section 7 rounding
    # H3: Eq. 3.2.3-1b, (0.84 - 0.108) * 50.
    assert m["Fb_ksi"] == pytest.approx(36.6, **EXACT)
    # H4: interactions.
    sl = m["slenderness"]
    fe = 12 * math.pi**2 * 29000 / (23 * sl**2)
    assert m["Fe_prime_ksi"] == pytest.approx(fe, **EXACT)
    assert m["uc_eq1"] == pytest.approx(10 / m["Fa_ksi"] + 0.85 * 12 / ((1 - 10 / fe) * 36.6), **EXACT)
    assert m["uc_eq2"] == pytest.approx(10 / 30 + 12 / 36.6, **EXACT)
    assert m["governing"] == {"check_type": "combined", "unity_check": m["uc_eq1"],
                              "status": "PASS", "equation": "3.3.1-1"}
    assert m["checks"]["hydrostatic_collapse"]["unity_check"] == 0.0
    assert m["checks"]["axial_pressure"]["unity_check"] == 0.0
    # F1: default effective length 0 gives 0.6 Fy.
    assert m["Fa_default_effective_length_ksi"] == pytest.approx(30.0, **EXACT)
    for row in m["sweep"]:
        assert row["Fa_ksi"] == pytest.approx(_fa(row["effective_length_in"])[0], **EXACT)
        assert row["combined_uc"] == pytest.approx(_combined(row["effective_length_in"]), **EXACT)

    j, h = data["joint"], _joint(-500.0)
    # H5: beta, gamma, Fyc and Qu.
    assert j["beta"] == pytest.approx(5 / 9, **EXACT)
    assert j["gamma"] == pytest.approx(18.0, **EXACT)
    assert j["Fyc_ksi"] == pytest.approx(50.0, **EXACT)
    assert j["safety_factor"] == pytest.approx(1.6, **EXACT)
    for key in ("qu_axial", "qu_ipb", "qu_opb", "qf_axial", "qf_moment"):
        name = {"qu_axial": "Qu_axial", "qu_ipb": "Qu_ipb", "qu_opb": "Qu_opb",
                "qf_axial": "Qf_axial", "qf_moment": "Qf_moment"}[key]
        assert j[name] == pytest.approx(h[key], **EXACT), name
    # H7: capacities and Eq. 4.3-5.
    assert j["Pa_kip"] == pytest.approx(h["pa"], **EXACT)
    assert j["Ma_ipb_kip_in"] == pytest.approx(h["ma_ipb"], **EXACT)
    assert j["Ma_opb_kip_in"] == pytest.approx(h["ma_opb"], **EXACT)
    assert j["interaction_ratio"] == pytest.approx(h["ir"], **EXACT)
    assert j["interaction_ratio"] == pytest.approx(0.310, abs=5e-4)  # section 1 rounding
    assert j["passes"] is True and j["joint_type"] == "T/Y"
    for row in j["sweep"]:
        hp = _joint(row["chord_axial_kip"])
        assert row["Pa_kip"] == pytest.approx(hp["pa"], **EXACT)
        assert row["Qf_axial"] == pytest.approx(hp["qf_axial"], **EXACT)
        assert row["interaction_ratio"] == pytest.approx(hp["ir"], **EXACT)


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
        data["joint"]["Pa_kip"] *= 1.5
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
        builder().canonical_results({"inputs": {}, "member": {"x": math.inf}, "joint": {}})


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
            f"{name} is stale; rebuild with scripts/reports/build_jacket_topside_module_report.py")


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
        self.hrefs, self.ids, self.svgs = [], set(), 0

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        if "id" in attrs:
            self.ids.add(attrs["id"])
        if tag == "svg":
            self.svgs += 1
        if tag == "a" and "href" in attrs:
            self.hrefs.append(attrs["href"])
        if tag in {"script", "link", "img"} and (attrs.get("src") or attrs.get("href")):
            raise AssertionError(f"external asset in report: {attrs}")


def test_ten_sections_figures_and_local_links_resolve():
    parser = _Links()
    parser.feed((REPORT / "index.html").read_text(encoding="utf-8"))
    assert {f"s{i}" for i in range(1, 11)} <= parser.ids
    assert {"fig1", "fig2"} <= parser.ids and parser.svgs == 2
    for href in parser.hrefs:
        parts = urlsplit(href)
        if parts.scheme in {"http", "https"}:
            continue
        if not parts.path:
            assert parts.fragment in parser.ids, href
            continue
        assert (REPORT / unquote(parts.path)).resolve().exists(), href


def test_index_entry_points_to_report():
    assert (ROOT / "docs/reports/modules/jacket_topside/index.html").is_file()


def test_length_crossing_279():
    page = (REPORT / "index.html").read_text()
    crossing = json.loads((REPORT / "results.json").read_text())["member"]["crossing_ft"]
    assert _combined(crossing * 12) == pytest.approx(1.0, abs=1e-11)
    assert "81.5485 ft" in page and "first failing sample is 90 ft" in page


def test_lrfd_units_279():
    assert "LRFD hoop check uses mm and MPa" in builder().inventory()


def test_governing_compression_denominator_279():
    from digitalmodel.structural.jacket_topside import MemberLoads, TubularSection, member_checks

    # Eq. 3.3.1-2 governs for the H1 tube at kL = 20 ft.
    result = member_checks(TubularSection(36, 1, 50, 29000, 240),
                           MemberLoads(fa=10, fb=12, Cm=0.85))["combined"]
    assert result.unity_check == pytest.approx(10 / 30 + 12 / 36.6)
    assert result.allowable_stress == 0.6 * 50
