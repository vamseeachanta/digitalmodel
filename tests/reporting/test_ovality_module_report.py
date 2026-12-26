# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the ovality module report (#8002).

Expected values are the hand calculations H1 to H5 of the report, section 5,
never builder output.
"""
import copy
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_ovality_module_report.py"
REPORT = ROOT / "docs/reports/modules/ovality"
EXACT = {"rel": 1e-12, "abs": 0}


def builder():
    spec = importlib.util.spec_from_file_location("ovality_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    D, q, R, a = 0.32385, 0.0023, 0.161925, 0.000575
    # H1: D = 12.75 in, q/D, D/t.
    p = data["pipe"]
    assert p["diameter_m"] == pytest.approx(12.75 * 0.0254, **EXACT)
    assert p["out_of_roundness_m"] == pytest.approx(q, **EXACT)
    assert p["ovality_fraction"] == pytest.approx(q / D, **EXACT)
    assert data["d_over_t"] == pytest.approx(25.5, **EXACT)
    # H2: r = D/2 + (q/4) cos 2θ.
    pr = data["profile"]
    for angle, r in (("0", R + a), ("180", R + a), ("45", R), ("135", R), ("90", R - a),
                     ("270", R - a), ("-90", R - a)):
        assert pr[angle]["radius_m"] == pytest.approx(r, **EXACT), angle
    assert pr["0"]["x_m"] == pytest.approx(R + a, **EXACT)
    assert pr["0"]["y_m"] == 0.0
    # H3: sampled maxima, area proxy pi (R^2 - a^2), circle, diameter difference q.
    s = data["summary"]
    assert s["max_x_m"] == pytest.approx(R + a, **EXACT)
    assert s["max_y_m"] == pytest.approx(R - a, **EXACT)
    assert s["offset_max_x_m"] == pytest.approx(R + a + 0.001, **EXACT)
    assert s["offset_max_y_m"] == pytest.approx(R - a + 0.001, **EXACT)
    assert s["axis_product_area_m2"] == pytest.approx(math.pi * (R * R - a * a), **EXACT)
    assert s["circle_area_m2"] == pytest.approx(math.pi * R * R, **EXACT)
    assert s["diameter_difference_m"] == pytest.approx(q, **EXACT)
    assert s["max_radial_difference_m"] == pytest.approx(a, **EXACT)
    assert s["min_radial_difference_m"] == pytest.approx(-a, **EXACT)
    # H4: D f and min(D f, cap).
    al = data["allowance_m"]
    assert al["relative"] == pytest.approx(D * 0.015, **EXACT)
    assert al["capped"] == 0.0035
    assert al["capped_cap_above_relative"] == pytest.approx(D * 0.015, **EXACT)
    # H5: router, both routes.
    rd, rf = data["router_diameters"], data["router_fraction"]
    assert rd["out_of_roundness"] == pytest.approx((325.0 - 322.7) / 323.85, **EXACT)
    assert rd["ovality_percent"] == pytest.approx(100 * (325.0 - 322.7) / 323.85, **EXACT)
    assert rd["passes"] is True
    assert rf["max_OD"] == pytest.approx(323.85 * 1.005, **EXACT)
    assert rf["min_OD"] == pytest.approx(323.85 * 0.995, **EXACT)
    assert rf["allowable"] == 0.03 and rf["passes"] is True
    # F1: each non-number input is refused.
    assert data["f1_refused"] == ["nominal_OD = nan", "allowable = inf", "nominal_OD = True",
                                  "ovality_fraction = 2.0"]


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["pipe"]["ovality_fraction"] = 0.0071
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


def test_rendered_area_statement_matches_the_closed_forms():
    # The proxy pi (R^2 - a^2) is below the enclosed area pi R^2 (1 + S^2/2).
    R, a, S = 0.161925, 0.000575, (0.0023 / 0.32385) / 2
    enclosed = math.pi * R * R * (1 + S * S / 2)
    relative = (enclosed - math.pi * (R * R - a * a)) / enclosed
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    steps = page.split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    assert f"{enclosed:.9f} m²" in steps
    assert f"{relative:.3e}".replace("e-05", "e-5") + " relative below" in steps


def test_sources_match_the_reviewed_revision_except_the_f1_correction():
    # Provenance: the manifest binds the corrected bytes. Every bound source is
    # byte-identical at the reviewed revision except the two files of fix F1.
    import hashlib
    import subprocess

    module = builder()
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    revision = manifest["reviewed_source_revision"]
    assert revision == module.SPEC.reviewed_revision
    if subprocess.run(["git", "-C", str(ROOT), "cat-file", "-e", f"{revision}^{{commit}}"],
                      capture_output=True).returncode:
        pytest.skip(f"{revision} is not in this checkout")
    corrected = {"src/digitalmodel/structural/ovality/workflow.py",
                 "tests/structural/ovality/test_workflow_input_checks_8002.py"}
    changed = set()
    for path in module.SPEC.sources:
        shown = subprocess.run(["git", "-C", str(ROOT), "show", f"{revision}:{path}"], capture_output=True)
        if shown.returncode or hashlib.sha256(shown.stdout).hexdigest() != manifest["sources"][path]:
            changed.add(path)
    assert changed == corrected
