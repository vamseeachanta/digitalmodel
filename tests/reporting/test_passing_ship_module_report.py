# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Independent hand oracles and separate delivery-integrity checks for the passing-ship report."""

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

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_passing_ship_module_report.py"
REPORT = ROOT / "docs/reports/modules/passing_ship"
ARTIFACTS = {"index.html", "results.json", "changes.json", "manifest.json", "README.md"}
REVISION = "4ee637112ffa856e418b14085de19a95ab8ba9dd"
TOL = 1e-6  # quadrature (about 1e-11 here) and 10-digit encoding; not a design limit

# Generic cross-check hulls (docs/domains/passing_ship/wang_benchmark/REPORT.md).
L1, L2, RHO, U, Y = 160.0, 120.0, 1025.0, 4.0, 48.0
A1, A2 = 20 * 8 * 0.8, 15 * 6 * 0.8  # B T Cm = 128 and 72 m2


def builder():
    spec = importlib.util.spec_from_file_location("passing_ship_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=TOL):
    assert actual == pytest.approx(expected, rel=rel, abs=0)


def sway_integral(x, y, l1=L1, l2=L2):
    """Closed form of the sway double integral, by parts in eta then xi.

    K(u) = y/(u^2+y^2)^1.5; M1..M4 are its successive antiderivatives.
    I = 4/(a^2 b^2) * J with J = integral of xi*eta*K(x+xi-eta).
    """
    a, b = l1 / 2, l2 / 2

    def r(u):
        return math.hypot(u, y)

    def m2(u):
        return r(u) / y

    def m3(u):
        return (u * r(u) / 2 + y * y / 2 * math.asinh(u / y)) / y

    def m4(u):
        return (r(u) ** 3 / 6 + y * y / 2 * (u * math.asinh(u / y) - r(u))) / y

    def p(xi):
        s = x + xi
        return (-a * ((xi * m2(s + a) - m3(s + a)) + (xi * m2(s - a) - m3(s - a)))
                + (xi * m3(s + a) - m4(s + a)) - (xi * m3(s - a) - m4(s - a)))

    return 4 / (a * a * b * b) * (p(b) - p(-b))


def gauss_legendre(x, y, kind, n=96):
    """Independent tensor Gauss-Legendre rule over both hulls [N]."""
    t, w = np.polynomial.legendre.leggauss(n)
    xi = L2 / 2 * t[None, :]
    eta = L1 / 2 * t[:, None]
    weight = np.outer(w, w) * L1 * L2 / 4
    slopes = (-8 * xi / L2**2) * (-8 * eta / L1**2)
    d = x + xi - eta
    r3 = (d**2 + y**2) ** 1.5
    if kind == "surge":
        return float(np.sum(weight * slopes * d / (2 * r3)))
    moment_slope = (-8 * xi / L2**2) * (1 - 12 * eta**2 / L1**2)
    return float(np.sum(weight * moment_slope * y / r3))


def calc_force(integral, speed=U):
    return 1 / math.pi * RHO * speed**2 * A1 * A2 * integral


def test_closed_form_matches_hand_arithmetic():
    """a=80, b=60, y=48: R+=148, R-=52; J=(2/144)(148*7504-52*17104)=3072; I0=1/1875."""
    a, b = 80, 60
    j = 2 / (3 * 48) * (148 * (a * a - a * b + b * b + 48**2) - 52 * (a * a + a * b + b * b + 48**2))
    assert j == pytest.approx(3072, rel=1e-14)
    close(sway_integral(0.0, Y), 1 / 1875, rel=1e-12)
    close(gauss_legendre(0.0, Y, "surge") + 1, 1, rel=1e-12)  # antisymmetric: zero


def assert_hand_values(data):
    """Every expected number is derived here, independently of the package."""
    for name in ("moored", "passing"):
        hull = data["inputs"][name]
        assert hull["midship_coefficient"] == 0.8
        close(hull["block_coefficient"], 2 * 0.8 / 3)
    assert data["inputs"]["stagger_m"] == [0, 40]
    assert data["inputs"]["separation_sweep_m"] == [48, 96, 192, 1600]
    close(data["areas_m2"]["moored"], 128, rel=1e-12)
    close(data["areas_m2"]["passing"], 72, rel=1e-12)
    abeam, staggered = data["stations"]
    deep = abeam["calculator_deep"]
    sway0 = 1 / math.pi * RHO * U**2 * 128 * 72 / 1875  # 25658.730742157313 N
    close(sway0, 25658.730742157313, rel=1e-14)
    close(deep["sway_n"], sway0)
    assert abs(deep["surge_n"]) <= 1e-9 * sway0
    assert abs(deep["yaw_nm"]) <= 1e-9 * sway0 * L1
    close(data["speed_doubling_sway_ratio"], 4)
    # Reference (Wang) prefactors: rho U^2/pi sway, rho U^2/(2 pi) surge.
    close(abeam["wang_deep"]["sway_n"], RHO * U**2 * 128 * 72 / (1875 * math.pi))
    deep40, wang40 = staggered["calculator_deep"], staggered["wang_deep"]
    close(deep40["sway_n"], calc_force(sway_integral(40.0, Y)))
    close(deep40["surge_n"], calc_force(gauss_legendre(40.0, Y, "surge")))
    close(deep40["yaw_nm"], calc_force(gauss_legendre(40.0, Y, "yaw")))
    close(deep40["sway_n"] / wang40["sway_n"], 1.0)
    close(deep40["surge_n"] / wang40["surge_n"], 1.0)
    close(deep40["yaw_nm"] / wang40["yaw_nm"], 1.0)
    for row in data["separation_sweep"]:
        close(row["sway_n"], calc_force(sway_integral(0.0, float(row["separation_m"]))))
    far = data["separation_sweep"][-1]
    y = far["separation_m"]
    series = 4 / 3 * L1 * L2 / y**4 * (1 - 3 / 8 * (L1**2 + L2**2) / y**2)
    close(far["sway_n"], calc_force(series), rel=1e-3)  # neglected O((L/y)^4) = 1e-4
    # Placeholder depth factor changes sway by less than 1e-5 (REPORT.md, F3).
    for row in data["stations"]:
        close(row["calculator_finite"]["sway_n"], row["calculator_deep"]["sway_n"], rel=1e-5)


def build_delivery(path):
    output = path / "output"
    subprocess.run(
        [sys.executable, str(SCRIPT), "--scratch", str(path / "scratch"),
         "--output-dir", str(output)], cwd=ROOT, check=True,
        capture_output=True, text=True, timeout=300,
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
    assert_hand_values(json.loads((REPORT / "results.json").read_text()))
    assert_hand_values(builder().calculate(tmp_path / "calculation"))


def assert_manifest(directory):
    manifest = json.loads((directory / "manifest.json").read_text())
    assert set(manifest["artifacts"]) == ARTIFACTS - {"manifest.json"}
    assert manifest["reviewed_source_revision"] == REVISION
    assert manifest["sources"]
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((directory / name).read_bytes()).hexdigest() == digest
    for name, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / name).read_bytes()).hexdigest() == digest
    assert manifest["sources"][SCRIPT.relative_to(ROOT).as_posix()] == hashlib.sha256(SCRIPT.read_bytes()).hexdigest()


def test_manifest_binds_delivered_bytes():
    assert_manifest(REPORT)


@pytest.mark.parametrize("factor", [2, -1])
def test_tampered_result_is_detected(tmp_path, monkeypatch, factor):
    """Even coherent regeneration of wrong values fails the independent oracle."""
    build = builder()
    original = build.calculate

    def changed(scratch):
        data = copy.deepcopy(original(scratch))
        data["stations"][0]["calculator_deep"]["sway_n"] *= factor
        return data

    monkeypatch.setattr(build, "calculate", changed)
    destination = tmp_path / "coherent"
    build.build(tmp_path / "scratch", destination)
    assert_manifest(destination)  # Internally consistent bytes are insufficient.
    damaged = json.loads((destination / "results.json").read_text())
    with pytest.raises(AssertionError):
        assert_hand_values(damaged)
    damaged["stations"][0]["calculator_deep"]["sway_n"] = 25658.730742157313
    damaged["speed_doubling_sway_ratio"] = 2.0
    (destination / "results.json").write_text(json.dumps(damaged))
    with pytest.raises(AssertionError):
        assert_manifest(destination)
    with pytest.raises(AssertionError):
        assert_hand_values(damaged)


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
        if target.startswith("https://"):
            continue
        filename, _, anchor = target.partition("#")
        if filename:
            assert (REPORT / filename).resolve().is_file(), target
        elif anchor:
            assert anchor in parsed.ids, target
    for term in ("NOT_EVALUATED", "1/1875", "1/π", "1/(2π)", "PS-09", "PS-11",
                 REVISION, "changes-panel", 'class="hs-doc"', "25658.73"):
        assert term in page
    assert "/home/" not in page and "/Users/" not in page
    embedded = re.search(r'<script id="calculation" type="application/json">(.*?)</script>', page, re.S)
    assert json.loads(embedded[1]) == json.loads((REPORT / "results.json").read_text())
    for change in json.loads((REPORT / "changes.json").read_text()):
        assert all(value in page for value in change.values())


def test_results_replay_public_api_separately():
    """Production replay checks freshness only, independently of the oracle."""
    from digitalmodel.hydrodynamics.passing_ship import (
        EnvironmentalConfig, PassingShipCalculator, VesselConfig,
    )
    data = json.loads((REPORT / "results.json").read_text())
    calc = PassingShipCalculator(
        VesselConfig(length=160, beam=20, draft=8, block_coefficient=2 * 0.8 / 3, midship_coefficient=0.8),
        VesselConfig(length=120, beam=15, draft=6, block_coefficient=2 * 0.8 / 3, midship_coefficient=0.8),
        EnvironmentalConfig(water_density=1025),
    )
    for row in data["stations"]:
        x = row["stagger_m"]
        reported = row["calculator_deep"]
        fresh = calc.calculate_forces(Y, x, U, use_cache=False)
        assert fresh == pytest.approx(
            {"surge": reported["surge_n"], "sway": reported["sway_n"],
             "yaw": reported["yaw_nm"]}, rel=1e-9, abs=1e-9,
        )
        first = calc.calculate_forces(Y, x, U)
        cached = calc.calculate_forces(Y, x, U)
        assert cached == first == fresh
    assert calc.get_cache_stats()["hits"] == 2

    # Only Cm changes. A stale abeam cache entry would still use 128 m².
    calc.moored_vessel.midship_coefficient = 0.98
    changed = calc.calculate_forces(Y, 0, U)
    close(changed["sway"], RHO * U**2 * 156.8 * A2 / (1875 * math.pi), rel=1e-9)


def test_scratch_must_be_external(tmp_path):
    with pytest.raises(ValueError, match="outside"):
        builder().build(ROOT / "scratch", tmp_path / "output")


def test_inventory_drift_is_detected(monkeypatch):
    build = builder()
    reduced = dict(build.FUNCTIONS)
    reduced.pop(("formulations.py", "s2_function"))
    monkeypatch.setattr(build, "FUNCTIONS", reduced)
    with pytest.raises(KeyError):
        build.inventory_rows()
