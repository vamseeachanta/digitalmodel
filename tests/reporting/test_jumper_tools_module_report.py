# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7865)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_jumper_tools_module_report.py"
REPORT = ROOT / "docs/reports/modules/jumper_tools"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("jumper_tools_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-12)


def assert_oracle(data):
    D, t, c, d, dc = 0.25, 0.02, 0.005, 0.21, 0.26
    s = data["section"]
    a_pipe = math.pi * (D**2 - d**2) / 4
    a_bore = math.pi * d**2 / 4
    a_coat = math.pi * (dc**2 - D**2) / 4
    a_disp = math.pi * dc**2 / 4
    inertia = math.pi * (D**4 - d**4) / 64
    dry = 7800 * a_pipe + 900 * a_coat
    filled = dry + 800 * a_bore
    w = 9.80665 * (filled - 1025 * a_disp)
    for key, value in {"inner_diameter_m": d, "coated_diameter_m": dc, "pipe_area_m2": a_pipe,
                       "bore_area_m2": a_bore, "coating_area_m2": a_coat,
                       "displaced_area_m2": a_disp, "second_moment_m4": inertia,
                       "section_modulus_m3": inertia / (D / 2), "dry_mass_kg_m": dry,
                       "filled_mass_kg_m": filled, "submerged_weight_n_m": w,
                       "axial_stiffness_n": 2.0e11 * a_pipe,
                       "bending_stiffness_n_m2": 2.0e11 * inertia}.items():
        close(s[key], value)
    assert w == pytest.approx(878.812, abs=5e-4)

    cat = data["catenary"]
    H, h, L = 50000.0, 20.0, 150.0
    a = H / w
    arc = math.sqrt(h * (h + 2 * a))
    span = a * math.asinh(arc / a)
    # Vertex form, which the module does not use: z(span) = a (cosh(span/a) - 1) = h.
    assert a * (math.cosh(span / a) - 1) == pytest.approx(h, rel=1e-12)
    for key, value in {"parameter_m": a, "suspended_length_m": arc, "suspended_span_m": span,
                       "grounded_length_m": L - arc, "top_vertical_force_n": w * arc,
                       "top_tension_n": H + w * h,
                       "hangoff_angle_from_vertical_rad": math.atan2(H, w * arc),
                       "hangoff_angle_from_horizontal_rad": math.atan2(w * arc, H)}.items():
        close(cat[key], value)
    # Tension identity T^2 = H^2 + V^2 at the top.
    assert cat["top_tension_n"] ** 2 == pytest.approx(H**2 + (w * arc) ** 2, rel=1e-12)

    nodes = data["catenary_mesh"]["nodes_m"]
    assert len(nodes) == 5
    for k, node in enumerate(nodes):
        sk = arc * k / 4
        close(node[0], L - arc + a * math.asinh(sk / a))
        close(node[2], math.hypot(a, sk) - a)
        assert node[1] == 0.0
    assert all(ch < arc / 4 for ch in data["catenary_mesh"]["chord_lengths_m"])

    pm = data["polyline_mesh"]
    assert len(pm["nodes_m"]) == 9 and len(pm["elements"]) == 8
    close(sum(pm["chord_lengths_m"]), 30.0)

    b = data["bends"]
    assert [x["vertex_index"] for x in b["bends"]] == [1, 2]
    for bend in b["bends"]:
        close(bend["deflection_deg"], 90.0)
        close(bend["tangent_length_m"], 1.0)
        close(bend["arc_length_m"], math.pi / 2)
    for got, want in zip(b["straight_lengths_m"], [4.0, 18.0, 4.0], strict=True):
        close(got, want)
    close(b["length_m"], 26 + math.pi)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(json.loads(json.dumps(builder().calculate())))


def test_wrong_value_fails_oracle():
    data = json.loads(json.dumps(builder().calculate()))
    data["catenary"]["suspended_span_m"] *= 1.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text
