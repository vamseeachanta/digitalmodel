# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#3325)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_offshore_container_module_report.py"
REPORT = ROOT / "docs/reports/modules/offshore_container"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
G0 = 9.80665  # NIST standard gravity, exact


def builder():
    spec = importlib.util.spec_from_file_location("offshore_container_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    if expected == 0:
        assert actual == 0
    else:
        assert actual == pytest.approx(expected, rel=1e-12, abs=0)


def hand(rating, n, angle_deg):
    """Closed form for the synthetic container: L 6.0 m, SHS 200 x 10, Re 355 MPa.

    Factors written out: 3 (pad eyes), 5 (single pad eye), 2.5 and tare 0.25
    (floor), 0.85 (usage). Pad-eye net area 0.002 m^2.
    """
    allow = 0.85 * 355e6
    area = 0.2 ** 2 - 0.18 ** 2
    modulus = (0.2 ** 4 - 0.18 ** 4) / 12 / 0.1
    if n == 1:
        v, fp = 0.0, 5 * rating * G0
    else:
        v, fp = math.radians(angle_deg), 3 * rating * G0 / (min(n, 4) - 1)
    rsl = fp / math.cos(v)
    moment = ((2.5 - 0.25) * rating * G0 / 2 / 6.0) * 6.0 ** 2 / 8
    top, pad, floor = fp * math.tan(v) / area / allow, rsl / 0.002 / allow, moment / modulus / allow
    return {"top_rail": top, "pad_eye": pad, "floor": floor,
            "governing": max(top, pad, floor), "rsl_kN": rsl / 1e3}


def assert_row(row, expected):
    for key, value in expected.items():
        close(row[key], value)


def assert_oracle(data):
    i = data["inputs"]
    assert (i["length_m"], i["width_m"], i["lift_height_m"]) == (6.0, 2.5, 3.25)
    assert (i["shs_b_m"], i["shs_t_m"], i["fy_pa"], i["padeye_area_m2"]) == (0.2, 0.01, 355e6, 0.002)
    close(data["worked"]["sling_angle_to_vertical_deg"], 45.0)
    assert_row(data["worked"], hand(10000.0, 4, 45.0))
    for r, row in zip(i["sweep_ratings_kg"], data["rating_sweep"], strict=True):
        assert_row(row, hand(r, 4, 45.0))
    for n, row in zip(i["sweep_padeyes"], data["padeye_sweep"], strict=True):
        assert_row(row, hand(10000.0, n, 45.0))
    for a, row in zip(i["sweep_angles_deg"], data["angle_sweep"], strict=True):
        assert_row(row, hand(10000.0, 4, a))


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["floor"] *= 1.01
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
