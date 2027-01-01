# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the parametric_hull_analysis module report (#3327).

Expected values are the hand calculations H1 to H4 of the report, section 5,
never builder output.
"""
import copy
from dataclasses import replace
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_parametric_hull_analysis_module_report.py"
REPORT = ROOT / "docs/reports/modules/parametric_hull_analysis"
EXACT = {"rel": 1e-12, "abs": 0}


def builder():
    spec = importlib.util.spec_from_file_location("parametric_hull_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    # H1: k = omega^2 / g; omega^2 = g k tanh(kh) at k = 0.1, h = 10 m.
    k = 0.36 / 9.81
    assert data["deep_k_per_m"] == pytest.approx(k, **EXACT)
    assert data["finite_depth_omega_rad_s"] == pytest.approx(math.sqrt(0.981 * math.tanh(1.0)), **EXACT)
    assert data["finite_depth_k_per_m"] == pytest.approx(0.1, rel=1e-9, abs=0)
    # H2: omega_e = omega - k U cos(beta), U = 5 m/s.
    e = data["encounter_rad_s"]
    assert e["180"] == pytest.approx(0.6 + 5 * k, **EXACT)
    assert e["90"] == pytest.approx(0.6, rel=1e-12, abs=1e-15)
    assert e["0"] == pytest.approx(0.6 - 5 * k, **EXACT)
    # H3: h/T 3.5, 3.0, 2.0, 1.5, 1.2; equalities go to the shallower class.
    assert data["depth_classes"] == {"35": "DEEP", "30": "MEDIUM", "20": "MEDIUM",
                                     "15": "SHALLOW", "12": "VERY_SHALLOW"}
    # H4: 1 + a / (h/T - 1)^b; 1 above h/T = 5.
    sf = data["shallow_factor"]
    assert sf["heave 2"] == pytest.approx(1.4, **EXACT)
    assert sf["sway 3"] == pytest.approx(1 + 0.3 / 2**0.75, **EXACT)
    assert sf["heave 5"] == pytest.approx(1 + 0.4 / 4**0.8, **EXACT)
    assert sf["heave 5.0001"] == 1.0
    # F1: g = 0 is refused.
    assert data["f1_refused"] == ["g = 0"]


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["encounter_rad_s"]["180"] = 0.7
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_scratch_inside_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)


def test_reviewed_revision_holds_bound_sources():
    module = builder()
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    sources = manifest["sources"]
    reviewed = manifest["reviewed_sources"]
    paths = module.kit.all_sources(module.SPEC)
    assert reviewed.keys() == sources.keys() == set(paths)
    assert manifest["changed_since_review"] == sorted(p for p in paths if reviewed[p] != sources[p])
    # Include the report test and styles in the comparison with the main commit.
    try:
        module.kit.check_reviewed_revision(
            replace(module.SPEC, sources=paths), dict(manifest, sources=reviewed)
        )
    except LookupError as exc:
        pytest.skip(str(exc))


def test_rendered_depth_bands_follow_the_published_strict_bounds():
    # ITTC (2002) p. 201 gives strict inequalities; 30, 15 and 12 m over a 10 m
    # draft sit on the boundaries, which only the package convention assigns.
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    method = page.split('<h2 id="s4">', 1)[1].split('<h2 id="s5">', 1)[0]
    steps = page.split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    assert [d / 10.0 for d in (30.0, 15.0, 12.0)] == [3.0, 1.5, 1.2]
    assert "medium 1.5 &lt; h/T &lt; 3, shallow 1.2 &lt; h/T &lt; 1.5, very shallow h/T &lt; 1.2" in method
    assert "test the package's local convention, not the source" in steps
    findings = page.split('<h2 id="s8">', 1)[1].split('<h2 id="s9">', 1)[0]
    assert 1e-12 * 10 * abs(math.cos(0.0)) == pytest.approx(1e-11, rel=1e-12)
    assert "at most 10⁻¹² × 10 = 10⁻¹¹ rad/s" in findings


def test_open_findings_link_their_issues():
    # Rev C: F5 corrected here, F6 corrected on main by #6775; F2 open in #6743.
    # Rev D: rebuilt on #6392 (wave_number float-range check); findings unchanged.
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    findings = page.split('<h2 id="s8">', 1)[1].split('<h2 id="s9">', 1)[0]
    assert "F5 (corrected)" in findings
    assert "F6 (corrected, #6775)" in findings and "F6 (open)" not in findings
    assert "issues/6743" in findings and "issues/6744" in findings
    # hull_profile_to_vessel_config supplies length_bp to generate_time_history.
    assert "−2 to +2" in findings and "length_bp" in findings
    assert "LOA" not in findings
    readme = (REPORT / "README.md").read_text(encoding="utf-8")
    assert "fixes F1, F5 and F6 and open findings F2 to F4" in readme
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    assert [c["revision"] for c in changes] == ["A", "B", "C", "D", "E", "F", "G", "H"]


@pytest.mark.parametrize("limit", ["1.05 ≤ h/T ≤ 5", "zero forward speed only"])
def test_printed_fit_and_sweep_limits(limit):
    assert limit in (REPORT / "index.html").read_text(encoding="utf-8")
