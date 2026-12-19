# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Independent hand calculations and delivery-integrity checks for the river-currents report."""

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

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_river_currents_module_report.py"
REPORT = ROOT / "docs/reports/modules/river_currents"
ARTIFACTS = {"index.html", "results.json", "changes.json", "manifest.json", "README.md"}
REVISION = "bb41176db30a370ebfc59edf892e3fd067f7672f"


def builder():
    spec = importlib.util.spec_from_file_location("river_currents_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=1e-10):
    """Closed forms: 12-significant-digit encoding plus roundoff; zero is exact."""
    if expected == 0:
        assert actual == 0
    else:
        assert actual == pytest.approx(expected, rel=rel, abs=0)


def assert_hand_values(data):
    """Independent oracle from the closed forms in report section 5.

    All inputs are synthetic. Load coefficients 0.55 (head surge), 1.2 (beam
    sway) and 0.4 (beam yaw) are the repository OCIMFLoading values at those
    angles, written here as literals so the oracle does not import them.
    Standard gravity 9.80665 m/s2 is the NIST exact convention.
    """
    p = data["inputs"]["profile"]
    assert (p["depth_m"], p["surface_speed_m_s"], p["exponent_m"]) == (4.0, 2.0, 6.0)
    assert (p["shear_velocity_m_s"], p["roughness_m"], p["von_karman"]) == (0.1, 0.01, 0.41)
    pr = data["profile"]
    for z, u in zip([0, 1, 2, 3, 4], pr["power_speeds_m_s"]):
        close(u, 2 * (z / 4) ** (1 / 6))
    assert pr["sampler_heights_m"] == [0.0, 1.0, 2.0, 3.0, 4.0]
    assert pr["sampler_speeds_m_s"] == pr["power_speeds_m_s"]
    close(pr["power_mean_m_s"], 12 / 7)
    close(pr["log_surface_speed_m_s"], 0.1 / 0.41 * math.log(400))
    close(pr["log_mean_m_s"], 0.1 / (0.41 * 4) * (4 * math.log(400) - 3.99))

    bk = data["bank"]
    for actual, expected in zip(bk["lateral_factors"], [0, 9 / 8, 3 / 2]):
        close(actual, expected)
    close(bk["blockage_factor"], 10 / 9)
    for actual, expected in zip(bk["bend_factors"], [0.8, 1.0, 1.2]):
        close(actual, expected)
    close(bk["superelevation_m"], 4 / 9.80665 * math.log(250 / 150))
    close(bk["corrected_surface_speed_m_s"], 10 / 3)

    ex = data["extremes"]
    close(ex["weibull_shape"], 2)
    close(ex["weibull_scale_m_s"], 1)
    close(ex["weibull_return_levels_m_s"][0], math.sqrt(math.log(10)))
    close(ex["weibull_return_levels_m_s"][1], math.sqrt(-math.log(1 - math.sqrt(0.9))))
    close(ex["gumbel_location_m_s"], 3)
    close(ex["gumbel_scale_m_s"], 0.5)
    close(ex["gumbel_return_level_m_s"], 3 - 0.5 * math.log(-math.log(0.9)))
    assert ex["seasons"] == {"dry": {"count": 2, "mean": 1.5, "maximum": 2.0},
                             "flood": {"count": 2, "mean": 3.5, "maximum": 4.0}}

    ld = data["loads"]
    close(ld["slot_factor"], 9)
    close(ld["head_uniform"]["Fx_surge_N"], 0.5 * 1000 * 4 * 20 * 0.55 * 9)  # 198000
    assert ld["head_uniform"]["Fy_sway_N"] == 0 and ld["head_uniform"]["Mz_yaw_Nm"] == 0
    assert ld["beam_uniform"]["Fx_surge_N"] == 0
    close(ld["beam_uniform"]["Fy_sway_N"], 0.5 * 1000 * 4 * 80 * 1.2 * 9)
    close(ld["beam_uniform"]["Mz_yaw_Nm"], 0.5 * 1000 * 4 * 80 * 40 * 0.4 * 9)
    mean_square = 9 * (1 - 3 ** (-4 / 3)) / 2
    # Midpoint rule, 1000 slices: error estimated below 1e-7 relative.
    close(ld["head_power_law"]["Fx_surge_N"], 0.5 * 1000 * mean_square * 20 * 0.55 * 9, rel=1e-6)
    first, second = ld["towing"]
    for row, pull, go in ((first, 300000, True), (second, 250000, False)):
        close(row["required_bollard_pull_N"], 198000 * 1.2 / 0.8)
        assert row["available_bollard_pull_N"] == pull
        assert row["required_yaw_capacity_Nm"] == 0
        assert row["yaw_ok"] is True
        assert row["go"] is go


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
    for name in ARTIFACTS:
        assert (first / name).read_bytes() == (second / name).read_bytes()
        assert (first / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_report_values_have_independent_oracles(tmp_path):
    """Neither production replay nor regenerated hashes supply expected numbers."""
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
        assert hashlib.sha256((ROOT / name).read_bytes()).hexdigest() == digest, name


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
        data["loads"]["head_uniform"]["Fx_surge_N"] *= factor
        return data

    monkeypatch.setattr(build, "calculate", changed)
    destination = tmp_path / "coherent"
    build.build(tmp_path / "scratch", destination)
    assert_manifest(destination)  # Internally consistent bytes are insufficient.
    damaged = json.loads((destination / "results.json").read_text())
    assert damaged["loads"]["head_uniform"]["Fx_surge_N"] == factor * 198000
    with pytest.raises(AssertionError):
        assert_hand_values(damaged)
    damaged["loads"]["head_uniform"]["Fx_surge_N"] = 198000.0
    damaged["bank"]["blockage_factor"] = 1.0
    (destination / "results.json").write_text(json.dumps(damaged))
    with pytest.raises(AssertionError):
        assert_manifest(destination)
    with pytest.raises(AssertionError):
        assert_hand_values(damaged)


class Links(HTMLParser):
    def __init__(self):
        super().__init__()
        self.targets, self.ids, self.scripts = [], set(), []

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
    for term in ("NOT_EVALUATED", "Synthetic", "Numbers table", REVISION,
                 "changes-panel", 'class="hs-doc"', "O1", "O2", "O3"):
        assert term in page
    embedded = re.search(r'<script id="calculation" type="application/json">(.*?)</script>', page, re.S)
    assert json.loads(embedded[1]) == json.loads((REPORT / "results.json").read_text())
    for change in json.loads((REPORT / "changes.json").read_text()):
        assert all(value in page for value in change.values())


def test_no_private_paths_in_delivery():
    for name in ARTIFACTS:
        text = (REPORT / name).read_text()
        assert "/home/" not in text and "\\Users\\" not in text, name


def test_results_replay_public_api_separately(tmp_path):
    """Production replay checks freshness only, independently of the oracle."""
    from digitalmodel.hydrodynamics.river_currents import bend_superelevation, blockage_factor

    data = builder().calculate(tmp_path / "replay")
    b = data["inputs"]["bank"]
    close(data["bank"]["blockage_factor"],
          blockage_factor(b["width_m"], b["depth_m"], b["beam_m"], b["draft_m"]))
    close(data["bank"]["superelevation_m"],
          bend_superelevation(b["speed_m_s"], b["width_m"], b["radius_m"], b["gravity_m_s2"]))


def test_scratch_must_be_external(tmp_path):
    with pytest.raises(ValueError, match="outside"):
        builder().build(ROOT / "scratch", tmp_path / "output")
