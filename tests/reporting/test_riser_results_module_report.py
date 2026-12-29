# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7991)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path
from unittest.mock import Mock

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_riser_results_module_report.py"
REPORT = ROOT / "docs/reports/modules/riser_results"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")

# FAT80 single slope: a = 2e6 * 80**3; annual multiplier 8760 h * 3600 / 3600 s * 0.015.
INTERCEPT = 2_000_000 * 80.0**3
MULTIPLIER = 8760 * 3600 / 3600 * 0.015
TOUCHDOWN_DAMAGE = ((1.2 * 30) ** 3 + (1.2 * 50) ** 3) / INTERCEPT * MULTIPLIER
HANG_OFF_DAMAGE = ((1.2 * 15) ** 3 + (1.2 * 25) ** 3) / INTERCEPT * MULTIPLIER


def builder():
    spec = importlib.util.spec_from_file_location("riser_results_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-15)


def assert_oracle(data):
    s, st, f = data["dynamic_strength"], data["static_strength"], data["dynamic_fatigue"]
    close(s["utilisation_method"]["allowable_MPa"], 450 * 2 / 3 * 1.2)
    close(st["utilisation_method"]["allowable_MPa"], 450 * 2 / 3 * 1.0)
    for actual, expected in zip(s["von_mises_utilisation"], [120 / 360, 150 / 360, 180 / 360, 0], strict=True):
        close(actual, expected)
    for actual, expected in zip(st["von_mises_utilisation"], [90 / 300, 100 / 300, 120 / 300, 0], strict=True):
        close(actual, expected)
    assert s["max_utilisation"]["arc_length_m"] == 20 and s["max_utilisation"]["location"] == "touchdown"
    for actual, expected in zip(s["effective_tension_kN"], [3000, 2500, 2000, 500], strict=True):
        close(actual, expected)
    close(s["top_angle_deg"]["dynamic_max"], 12)
    close(s["hang_off_tension_kN"]["dynamic_max"], 3000)
    close(s["touchdown"]["stress_range_MPa"], 50)
    assert data["rainflow_touchdown_MPa"] == [[30.0, 1.0], [50.0, 0.5], [50.0, 0.5]]
    assert TOUCHDOWN_DAMAGE == pytest.approx(3.370410e-5, rel=1e-6)
    for hot in f["hot_spots"]:
        expected = TOUCHDOWN_DAMAGE if hot["name"] == "touchdown" else HANG_OFF_DAMAGE
        close(hot["damage_per_year"], expected)
        close(hot["cycles_per_year"], 2 * MULTIPLIER)
    close(f["damage_per_year"], TOUCHDOWN_DAMAGE)
    close(f["life_years"], 1 / TOUCHDOWN_DAMAGE)
    assert all(row["refused"] for row in data["refusals"])


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["dynamic_fatigue"]["damage_per_year"] *= 1.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


@pytest.mark.parametrize("source", [
    "IIW FAT80, 80 MPa at 2 million cycles, m=3",
    "https://doi.org/10.1016/j.matdes.2015.04.046",
    "10.1016/j.matdes.2015.04.046 section 3.2.1 / Figure 16, IIW FAT80",
])
@pytest.mark.parametrize("retry", [False, True])
def test_fat80_source_rejects_doubled_life(tmp_path, source, retry):
    from digitalmodel.riser_results import validate_document
    from digitalmodel.riser_results.exporter import export_results

    module = builder()
    sim, inp = tmp_path / "synthetic.sim", tmp_path / "synthetic.dat"
    sim.write_bytes(b"simulation")
    inp.write_bytes(b"input")
    adapter = Mock()
    adapter.read.return_value = module.dynamic_snapshot()
    args = sim, inp, module.CASE, module.DYNAMIC_OPTIONS, tmp_path / "out", adapter
    _, path = export_results(*args)
    doc = json.loads(path.read_text(encoding="utf-8"))
    close(doc["life_years"], 1 / TOUCHDOWN_DAMAGE)
    doc["sn_curve"].update(name="Screening curve", source=source,
                           log_a=math.log10(2 * INTERCEPT))
    for hot in doc["hot_spots"]:
        hot["damage_per_year"] /= 2
    doc["damage_per_year"] /= 2
    doc["life_years"] *= 2
    path.write_text(json.dumps(doc), encoding="utf-8")
    with pytest.raises(ValueError, match="FAT80"):
        if retry:
            export_results(*args)
        else:
            validate_document(doc, "fatigue")
    adapter.read.assert_called_once()

    doc["sn_curve"]["source"] = "Synthetic FAT800, record 528620, 10.1016/j.matdes.2015.04.0460"
    validate_document(doc, "fatigue")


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


def test_touchdown_scope_matches_station_check():
    from digitalmodel.riser_results import validate_document

    module = builder()
    data = module.calculate()
    page = module.render(data)
    doc = data["dynamic_strength"]
    td = doc["touchdown"]
    assert td["dynamic_arc_min_m"] == td["dynamic_arc_max_m"] == 20
    td.update(arc_length_m=10, utilisation=150 / 360)
    with pytest.raises(ValueError, match="touchdown"):
        validate_document(doc, "strength")
    td["utilisation"] = 180 / 360
    with pytest.raises(ValueError, match="touchdown"):
        validate_document(doc, "strength")
    assert "any structural or arithmetic inconsistency" not in page
    assert "checks the recorded touchdown bounds" in page
    assert "stress_range_arc_m" in page
