# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Independent catenary hand checks and separate delivery-integrity checks."""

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

from digitalmodel.subsea.mooring_analysis import (
    CatenaryAnalyzer,
    LineType,
    MooringLineProperties,
)

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_mooring_analysis_module_report.py"
REPORT = ROOT / "docs/reports/modules/mooring_analysis"
ARTIFACTS = {"index.html", "results.json", "changes.json", "manifest.json", "README.md"}
REVISION = "fcba79c8563fac883084e2cec94f98845159c08c"

# Synthetic fixture [H]. g = 9.81 m/s2 is the documented implementation
# convention, so w = 100 * 9.81 / 1000 = 0.981 kN/m and a = 981 / w = 1000 m.
G, Z, L, MASS, EA, H = 9.81, 100.0, 600.0, 100.0, 500000.0, 981.0
W = MASS * G / 1000
A = H / W


def builder():
    spec = importlib.util.spec_from_file_location("mooring_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=1e-12):
    assert actual == pytest.approx(expected, rel=rel, abs=0)


def hand():
    """Closed forms from LibreTexts section 19.3 (y = a cosh(x/a) - a, s = a sinh(x/a))."""
    s = math.sqrt(Z * (Z + 2 * A))  # = sqrt(210000)
    x = A * math.log(1 + Z / A + math.sqrt((1 + Z / A) ** 2 - 1))  # acosh(1.1)
    k_g = W / (math.log(1.1 + math.sqrt(0.21)) - 2 * Z / s)
    k_e = EA / L
    a_c = (L**2 - Z**2) / (2 * Z)  # = 1750 m
    t_top = H + W * Z  # = 1079.1 kN
    return {
        "s": s, "x": x, "t_top": t_top, "k_g": k_g, "k_e": k_e,
        "k_h": 1 / (1 / k_g + 1 / k_e), "k_v": W * (Z + A) / s + k_g * (Z / s) ** 2,
        "angle": math.degrees(math.atan(s / A)), "reach": L - s + x,
        "h_lift": a_c * W, "x_max": a_c * math.acosh(1 + Z / a_c),
    }


def assert_hand_balance(data):
    """Independent oracle; expected numbers never come from the builder."""
    e = hand()
    i = data["inputs"]
    assert (i["span_z_m"], i["line_length_m"], i["submerged_mass_kg_m"], i["ea_kn"]) == (Z, L, MASS, EA)
    assert (i["horizontal_tension_kn"], i["n_lines"], i["dynamic_factor"]) == (H, 4, 1.0)
    assert i["mbl_kn"] == [3000.0, 1700.0]
    assert data["implemented_g_m_s2"] == G
    c, k = data["catenary"], data["stiffness"]
    close(c["catenary_parameter"], 1000.0)
    close(c["arc_length"], e["s"])
    close(c["arc_length"], 458.257569495584)
    close(c["horizontal_distance"], e["x"])
    close(c["fairlead_tension"], 1079.1)
    close(c["grounded_length"], L - e["s"])
    close(c["fairlead_angle"], e["angle"])
    close(data["inverse_horizontal_tension_kn"], H)
    close(k["geometric_stiffness"], e["k_g"], rel=1e-9)
    close(k["elastic_stiffness"], e["k_e"])
    close(k["horizontal_stiffness"], e["k_h"], rel=1e-9)
    close(k["vertical_stiffness"], e["k_v"], rel=1e-9)
    close(data["fd_geometric_stiffness_kn_m"], e["k_g"], rel=1e-6)
    td = data["touchdown"]
    close(td["liftoff_horizontal_tension"], 1716.75)
    close(td["max_horizontal_reach"], e["x_max"])
    assert td["has_touchdown"] is True
    close(td["margin"], e["x_max"] - 585.0)
    close(data["anchor_reach_m"], e["reach"], rel=1e-9)
    expected = []
    for mbl in (3000.0, 1700.0):
        expected.append((mbl, "intact", 4, e["t_top"], 2.00))
        expected.append((mbl, "damaged", 3, e["t_top"] * 4 / 3, 1.43))
    assert len(data["screens"]) == 4
    for row, (mbl, case, n, tension, factor) in zip(data["screens"], expected):
        assert (row["mbl_kn"], row["case"], row["n_results"]) == (mbl, case, n)
        close(row["max_tension_kn"], tension, rel=1e-9)
        close(row["safety_factor"], mbl / tension, rel=1e-9)
        close(row["utilization"], tension / mbl, rel=1e-9)
        assert row["required_factor"] == factor
        assert row["analysis_method"] == "quasi_static"
        assert row["passes"] is (mbl / tension >= factor)
    assert [r["passes"] for r in data["screens"]] == [True, True, False, False]
    close(data["drift"]["wave_drift_force_kn"], 1025 * 9.81 * 4.0**2 * 40.0 / 16 / 1000)
    close(data["drift"]["wave_drift_force_kn"], 402.21)
    close(data["finding_f2"]["elastic_full_length_kn_m"], EA / L)


def test_public_catenary_matches_closed_form_and_quadrature():
    """Arc length by Simpson quadrature of sqrt(1 + sinh^2) is independent of s^2 = z^2 + 2az."""
    line = MooringLineProperties(LineType.CHAIN, L, 100.0, 3000.0, MASS, EA)
    result = CatenaryAnalyzer(Z).solve_catenary(line, H, Z)
    x = result.horizontal_distance
    n = 2000
    f = [math.cosh(x * j / n / A) for j in range(n + 1)]  # sqrt(1 + sinh^2) = cosh
    simpson = x / n / 3 * (f[0] + f[-1] + 4 * sum(f[1:-1:2]) + 2 * sum(f[2:-1:2]))
    close(result.arc_length, simpson, rel=1e-10)
    close(A * (math.cosh(x / A) - 1), Z, rel=1e-12)
    close(result.fairlead_tension, H * math.cosh(x / A), rel=1e-12)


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
    assert {p.name for p in first.iterdir()} == ARTIFACTS
    for name in ARTIFACTS:
        assert (first / name).read_bytes() == (second / name).read_bytes()
        assert (first / name).read_bytes() == (REPORT / name).read_bytes()


def test_report_values_have_independent_oracles(tmp_path):
    assert_hand_balance(json.loads((REPORT / "results.json").read_text()))
    assert_hand_balance(builder().calculate(tmp_path / "calculation"))


def assert_manifest(directory):
    manifest = json.loads((directory / "manifest.json").read_text())
    assert set(manifest["artifacts"]) == ARTIFACTS - {"manifest.json"}
    assert manifest["reviewed_source_revision"] == REVISION
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((directory / name).read_bytes()).hexdigest() == digest
    for name, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / name).read_bytes()).hexdigest() == digest
    assert SCRIPT.relative_to(ROOT).as_posix() in manifest["sources"]
    assert "src/digitalmodel/subsea/mooring_analysis/cli.py" in manifest["sources"]


def test_manifest_binds_delivered_bytes(tmp_path):
    assert_manifest(REPORT)
    assert_manifest(build_delivery(tmp_path / "manifest"))


def test_reviewed_revision_is_reachable_and_holds_package_sources():
    """A squash can leave a commit in the local object store but off the delivered history."""
    git = ["git", "-C", str(ROOT)]
    if subprocess.check_output([*git, "rev-parse", "--is-shallow-repository"]).strip() == b"true":
        pytest.skip("shallow checkout cannot prove ancestry")
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    revision = manifest["reviewed_source_revision"]
    ancestor = subprocess.run([*git, "merge-base", "--is-ancestor", revision, "HEAD"])
    assert ancestor.returncode == 0, f"{revision} is not an ancestor of HEAD"
    check_reviewed_baseline(git, manifest)


def check_reviewed_baseline(git, manifest):
    """The pin holds every reviewed digest; each later change or new file is declared."""
    revision = manifest["reviewed_source_revision"]
    reviewed = manifest["reviewed_sources"]
    package = {path for path in manifest["sources"] if path.startswith("src/")}
    assert set(reviewed) | set(manifest["added_since_review"]) == package
    assert not set(reviewed) & set(manifest["added_since_review"])
    for path, digest in reviewed.items():
        content = subprocess.check_output([*git, "show", f"{revision}:{path}"])
        assert hashlib.sha256(content).hexdigest() == digest, path
    for path in manifest["added_since_review"]:
        absent = subprocess.run([*git, "cat-file", "-e", f"{revision}:{path}"], capture_output=True)
        assert absent.returncode != 0, f"{path} exists at {revision}; bind its reviewed digest"
    changed = sorted(path for path in reviewed if manifest["sources"][path] != reviewed[path])
    assert changed == manifest["changed_since_review"], "changed_since_review is incomplete"


def test_reviewed_baseline_refuses_an_undeclared_change():
    git = ["git", "-C", str(ROOT)]
    if subprocess.check_output([*git, "rev-parse", "--is-shallow-repository"]).strip() == b"true":
        pytest.skip("shallow checkout cannot prove the reviewed bytes")
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    models = "src/digitalmodel/subsea/mooring_analysis/models.py"
    cautions = "src/digitalmodel/common/safety_cautions.py"
    assert manifest["changed_since_review"] == [models]
    assert manifest["added_since_review"] == [cautions]
    check_reviewed_baseline(git, manifest)
    with pytest.raises(AssertionError, match="changed_since_review"):
        check_reviewed_baseline(git, {**manifest, "changed_since_review": []})
    forged = {**manifest, "reviewed_sources": {**manifest["reviewed_sources"], models: manifest["sources"][models]}}
    with pytest.raises(AssertionError):
        check_reviewed_baseline(git, forged)
    with pytest.raises(AssertionError):
        check_reviewed_baseline(git, {**manifest, "added_since_review": []})


@pytest.mark.parametrize("factor", [2, -1])
def test_tampered_result_is_detected(tmp_path, monkeypatch, factor):
    """Coherently regenerated wrong values still fail the hand oracle."""
    build = builder()
    original = build.calculate

    def changed(scratch):
        data = copy.deepcopy(original(scratch))
        data["catenary"]["fairlead_tension"] *= factor
        return data

    monkeypatch.setattr(build, "calculate", changed)
    destination = tmp_path / "coherent"
    build.build(tmp_path / "scratch", destination)
    assert_manifest(destination)
    damaged = json.loads((destination / "results.json").read_text())
    with pytest.raises(AssertionError):
        assert_hand_balance(damaged)
    damaged["catenary"]["fairlead_tension"] = 1079.1
    (destination / "results.json").write_text(json.dumps(damaged))
    with pytest.raises(AssertionError):
        assert_manifest(destination)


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


def test_report_links_sections_and_worked_text():
    page = (REPORT / "index.html").read_text()
    parsed = Links()
    parsed.feed(page)
    assert not parsed.scripts
    assert len(re.findall(r'<h2 id="s\d+">', page)) == 10
    assert page.index("Revision history") < page.index('<h2 id="s2">')
    for target in parsed.targets:
        if target.startswith("https://"):
            continue
        filename, _, anchor = target.partition("#")
        if filename:
            assert (REPORT / filename).is_file(), target
        elif anchor:
            assert anchor in parsed.ids, target
    for term in ("NOT_EVALUATED", "synthetic", "as implemented", "DYNMOOR", REVISION,
                 "changes-panel", 'class="hs-doc"', "Numbers and sources"):
        assert term in page
    # Hand-written worked text agrees with the hand oracle at display precision.
    e = hand()
    for value in (e["s"], e["x"], e["t_top"], L - e["s"], e["reach"], e["x_max"]):
        assert f"{value:.3f}" in page
    assert f"{e['k_g']:.2f}" in page and f"{e['k_h']:.2f}" in page
    embedded = re.search(r'<script id="calculation" type="application/json">(.*?)</script>', page, re.S)
    assert json.loads(embedded[1]) == json.loads((REPORT / "results.json").read_text())
    for change in json.loads((REPORT / "changes.json").read_text()):
        assert all(value in page for value in change.values())
    assert "/home/" not in page and "C:\\" not in page


def test_scratch_must_be_external(tmp_path):
    with pytest.raises(ValueError, match="outside"):
        builder().build(ROOT / "scratch", tmp_path / "output")


def test_inventory_distinguishes_projection_from_anchor_reach():
    page = (REPORT / "index.html").read_text()
    inventory = page.split("CatenaryResult:", 1)[1].split("</td>", 1)[0]
    assert "suspended projection" in inventory
    assert "horizontal_distance + grounded_length" in inventory


def test_wind_caution_follows_full_length_stiffness_correction():
    history = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    entries = [row for row in history if row["revision"] in {"F", "G"}]
    assert [row["revision"] for row in entries] == ["F", "G"]
    assert "full frictionless line" in entries[0]["change"]
    assert "wind loading" in entries[1]["change"]
