# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the marine_analysis module report (#7846).

Expected values are the hand calculations H1 to H3 of the report, section 5,
never builder output.
"""
import copy
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_marine_analysis_module_report.py"
REPORT = ROOT / "docs/reports/modules/marine_analysis"
EXACT = {"rel": 1e-12, "abs": 0}
D, W = 100.0, 500.0
SPAN = 100.0 * math.log(2.0 + math.sqrt(3.0))
LENGTH = 100.0 * math.sqrt(3.0)


def builder():
    spec = importlib.util.spec_from_file_location("marine_analysis_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    # H1: theta = 60 deg from horizontal, cos = 0.5, a = d.
    assert data["angle_bend_radius_m"] == pytest.approx(100.0, **EXACT)
    assert data["angle_arc_length_m"] == pytest.approx(LENGTH, **EXACT)
    assert data["angle_horizontal_distance_m"] == pytest.approx(SPAN, **EXACT)
    assert data["angle_horizontal_distance_m"] == pytest.approx(131.696, abs=5e-4)
    # H2: F_v = w S, F = F_v / sin 60, F_h = F cos 60 = w a.
    assert data["fairlead_vertical_N"] == pytest.approx(W * LENGTH, **EXACT)
    assert data["fairlead_total_N"] == pytest.approx(100000.0, **EXACT)
    assert data["fairlead_horizontal_N"] == pytest.approx(W * 100.0, **EXACT)
    # H3: force route with F = H + w d closes on the same catenary.
    assert data["force_horizontal_tension_N"] == pytest.approx(50000.0, **EXACT)
    assert data["force_catenary_parameter_m"] == pytest.approx(100.0, **EXACT)
    assert data["force_horizontal_distance_m"] == pytest.approx(SPAN, **EXACT)
    assert data["force_arc_length_m"] == pytest.approx(LENGTH, **EXACT)
    assert data["force_weight_suspended_N"] == pytest.approx(W * LENGTH, **EXACT)
    assert data["force_shape_parameter_per_m"] == pytest.approx(0.01, **EXACT)
    # F1 (closed, revision C): a missing key is refused with ValueError.
    assert data["f1_missing_w"] == "ValueError: 'w' is required for this calculation"


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["force_horizontal_distance_m"] = 120.0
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


def test_rendered_hand_steps_match_independent_values():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    section = page.split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    for text in (
        f"S = 100 × 1.732051 = {LENGTH:.3f} m",
        f"ln(2 + √3) = {SPAN:.3f} m",
        f"F_v = 500 × {LENGTH:.6f} = {W * LENGTH:.3f} N",
        "/sin 60° = 100000.000 N",
        f"H = 100 000 − 500 × 100 = {50000.0:.3f} N",
    ):
        assert text in section, text


def test_f1_text_matches_what_the_docstrings_document():
    # F1 (closed, revision C): both wrappers document the missing-key refusal
    # and the page says so.
    from digitalmodel.marine_ops.marine_analysis.catenary import simplified

    for function in (simplified.solve_catenary_dict, simplified.calculate_forces_dict):
        doc = " ".join(function.__doc__.split())
        assert "missing" in doc and "ValueError" in doc, function.__name__
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    finding = page.split("<p>F1 (closed in revision C).", 1)[1].split("</p>", 1)[0]
    assert "refuse a missing w, d, q, S or weightPerUnitLength with ValueError" in finding
