# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks, delivery integrity and offline links of the river_currents report.

Expected values come from the closed forms H1 to H5 written out in section 5 of
the report, never from the builder. Inputs: the profile-test fixture and the
committed basis ``examples/hydrodynamics/river_currents/basis.json``.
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
SCRIPT = ROOT / "scripts/reports/build_river_currents_module_report.py"
REPORT = ROOT / "docs/reports/modules/river_currents"
ARTIFACTS = {"index.html", "results.json", "changes.json", "README.md", "manifest.json"}
EXACT = {"rel": 1e-12, "abs": 0}


def builder():
    spec = importlib.util.spec_from_file_location("river_currents_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    """H1 to H5 of the report, section 5."""
    pr = data["profiles"]
    # H1: u_s (z/H)^(1/m) and u_s m/(m+1), H = 10 m, u_s = 2 m/s, m = 6.
    assert pr["power_law_speed_m_s"] == pytest.approx(2 * 0.5 ** (1 / 6), **EXACT)
    assert pr["power_law_depth_average_m_s"] == pytest.approx(12 / 7, **EXACT)
    # H2: (u*/kappa) ln(z/z0) and u*/(kappa H) [H ln(H/z0) - (H - z0)].
    assert pr["log_law_speed_m_s"] == pytest.approx(0.1 / 0.41 * math.log(100), **EXACT)
    assert pr["log_law_depth_average_m_s"] == pytest.approx(
        0.1 / (0.41 * 10) * (10 * math.log(1000) - 9.99), **EXACT)

    b = data["worked_example"]["bank_and_extremes"]
    # H3: unit-mean lateral shape, continuity, linear bias, radial balance.
    assert b["centre_factor"] == pytest.approx(1.5, **EXACT)
    assert b["quarter_width_factor"] == pytest.approx(1.125, **EXACT)
    assert b["confinement_factor"] == pytest.approx(10 / 9, **EXACT)
    assert b["outer_bank_bias_factor"] == pytest.approx(1.2, **EXACT)
    assert b["superelevation_m"] == pytest.approx(4 / 9.80665 * math.log(250 / 150), **EXACT)
    # H4: the basis series are exact Weibull (k = 2, scale 2 m/s) and Gumbel
    # (location 3 m/s, scale 0.5 m/s) quantiles at (i + 0.5)/10.
    assert b["weibull_shape"] == pytest.approx(2.0, **EXACT)
    assert b["weibull_scale_m_s"] == pytest.approx(2.0, **EXACT)
    assert b["weibull_10_year_m_s"] == pytest.approx(2 * math.sqrt(math.log(10)), **EXACT)
    assert b["gumbel_location_m_s"] == pytest.approx(3.0, **EXACT)
    assert b["gumbel_scale_m_s"] == pytest.approx(0.5, **EXACT)
    assert b["gumbel_10_year_m_s"] == pytest.approx(3 - 0.5 * math.log(-math.log(0.9)), **EXACT)
    assert b["seasons"] == {"dry": {"count": 2, "mean": 1.5, "maximum": 2.0},
                            "flood": {"count": 2, "mean": 3.5, "maximum": 4.0}}

    t = data["worked_example"]["towing"]
    # H5: Q/(WH), mean (m+1)/m, factors 1.5 and 15/14, slot (H/(H-T))^2.
    assert t["section_mean_m_s"] == pytest.approx(2.0, **EXACT)
    assert t["surface_speed_m_s"] == pytest.approx(15 / 4, **EXACT)
    assert t["shallow_drag_factor"] == pytest.approx(9.0, **EXACT)
    # Head current: 1/2 rho u^2 B T (0.45 + 0.1) times the slot multiplier.
    uniform = 0.5 * 1000 * (15 / 4) ** 2 * 10 * 2 * 0.55 * 9
    assert t["uniform_surface_loads"]["Fx_surge_N"] == pytest.approx(uniform, **EXACT)
    # Mean of (z/3)^(1/3) over z = 1..3 m; 1000 midpoint slices.
    ratio = 9 / 8 * (1 - 3 ** (-4 / 3))
    assert t["loads"]["Fx_surge_N"] == pytest.approx(uniform * ratio, rel=1e-6, abs=0)
    assert t["surge_reduction_percent"] == pytest.approx(100 * (1 - ratio), rel=1e-5, abs=0)
    for loads in (t["loads"], t["uniform_surface_loads"]):
        assert loads["Fy_sway_N"] == 0 and loads["Mz_yaw_Nm"] == 0
    required = uniform * ratio * 1.2 / 0.8
    assert t["assessment"]["required_bollard_pull_N"] == pytest.approx(required, rel=1e-6, abs=0)
    assert t["required_bollard_pull_without_slot_N"] == pytest.approx(required / 9, rel=1e-6, abs=0)
    # 903 kN against 150 kN fails; 100 kN without the slot passes.
    assert t["assessment"]["go"] is False and t["go_without_slot"] is True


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
        data["worked_example"]["towing"]["shallow_drag_factor"] = 4.0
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
        builder().canonical_results({"profile_inputs": {}, "basis_revision": "2",
                                     "profiles": {"x": math.nan}, "worked_example": {}})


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
            f"{name} is stale; rebuild with scripts/reports/build_river_currents_module_report.py")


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
    assert (ROOT / "docs/reports/modules/river_currents/index.html").is_file()


def test_weibull_shape_units():
    from digitalmodel.hydrodynamics.river_currents.extremes import fit_weibull

    speeds = json.loads((ROOT / builder().BASIS).read_text())["extremes"]["weibull_series_m_s"]
    fit = fit_weibull([100 * v for v in speeds])
    assert (fit.shape, fit.scale) == pytest.approx((2, 200))
    assert "dimensionless Weibull shape" in (REPORT / "index.html").read_text(encoding="utf-8")


def test_log_profile_reference():
    from digitalmodel.hydrodynamics.river_currents import profiles

    # Julien (2002), publisher index, logarithmic equation p. 92 and profile p. 95.
    assert "Ch. 4" in profiles.__doc__
    assert "River Mechanics, Ch. 4" in (REPORT / "index.html").read_text(encoding="utf-8")
