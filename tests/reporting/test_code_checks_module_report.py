# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7110)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_code_checks_module_report.py"
REPORT = ROOT / "docs/reports/modules/code_checks"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("code_checks_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert type(actual) in (int, float) and math.isfinite(actual)
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-12)


def check_course(row, diameter, gravity, k, floor):
    """API 650 11th, 5.6.3.2 with the synthetic case and Table 5-2a inputs."""
    assert type(k) is int and 0 <= k < 8
    assert floor == (6 if diameter < 36 else 8)  # Floors in these reference rows.
    head = 18 - 2.4 * k
    load = 4.9 * diameter * (head - 0.3)
    design, test = load * gravity / 173 + 1.5, load / 195
    required = max(design, test, floor)
    selected = max(6, 2 * math.ceil(required / 2))
    assert selected <= 40
    close(row["course"], k + 1)
    close(row["bottom_m"], 2.4 * k)
    close(row["top_m"], 2.4 * (k + 1))
    close(row["design_head_m"], head)
    close(row["design_mm"], design)
    close(row["test_mm"], test)
    close(row["required_mm"], required)
    close(row["selected_mm"], selected)
    close(row["utilisation"], required / selected)
    case = "design" if design >= test else "hydrostatic test"
    assert row["governing_case"] == ("minimum nominal" if floor > max(design, test) else case)


def assert_oracle(data):
    i = data["inputs"]
    assert (i["diameter_m"], i["design_level_m"], i["specific_gravity"]) == (30.0, 18.0, 0.9)
    assert (i["corrosion_allowance_mm"], i["grade"], i["course_height_m"]) == (1.5, "A516M 485", 2.4)
    assert (i["design_mpa"], i["test_mpa"]) == (173, 195)
    assert (i["n_courses"], i["plate_density_kg_m3"], i["design_temperature_c"]) == (8, 7850, 40)
    assert i["plates_mm"] == list(range(6, 42, 2))
    worked = data["worked"]
    assert len(worked["courses"]) == 8 and worked["floor_mm"] == 6
    for k, row in enumerate(worked["courses"]):
        check_course(row, 30, 0.9, k, 6)
    bottom = worked["courses"][0]
    # Numbers written out: 4.9 * 30 * 17.7 * 0.9 / 173 + 1.5 = 15.035896 mm.
    assert bottom["design_mm"] == pytest.approx(15.035896, abs=5e-7)
    assert bottom["test_mm"] == pytest.approx(13.343077, abs=5e-7)
    assert bottom["governing_case"] == "design" and bottom["selected_mm"] == 16
    assert worked["status"] == "NOT_EVALUATED"
    plates = sum(row["selected_mm"] for row in worked["courses"])
    assert plates == 16 + 14 + 12 + 10 + 8 + 6 + 6 + 6
    close(worked["shell_mass_kg"], math.pi * 30.0 * 2.4 * plates / 1000 * 7850.0)
    gravities = [0.6, 0.7, 0.8, 0.9, 1.0, 1.1, 1.2]
    assert i["sweep_specific_gravity"] == gravities
    assert len(data["gravity_sweep"]) == len(gravities)
    for row, g in zip(data["gravity_sweep"], gravities, strict=True):
        close(row["specific_gravity"], g)
        check_course(row, 30, g, 0, 6)
    # Lowest-course floors from 5.6.1.1 including Note 4. Plate sums in mm
    # from rounding each of the eight requirements up to even stock >= 6 mm.
    diameters = [10, 20, 30, 40, 50, 60]
    assert i["sweep_diameter_m"] == diameters
    assert len(data["diameter_sweep"]) == len(diameters)
    for row, d, floor, total in zip(
        data["diameter_sweep"], diameters, [6, 6, 6, 8, 8, 8], [50, 64, 78, 102, 120, 138],
        strict=True,
    ):
        close(row["diameter_m"], d)
        close(row["floor_mm"], floor)
        check_course(row, d, 0.9, 0, floor)
        close(row["shell_mass_kg"], math.pi * d * 2.4 * total * 7.85)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["courses"][0]["design_mm"] *= 1.001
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
    assert "margin of 0.964 mm" in text
    assert "G ≈ 0.787445" in text
    assert "<td>10</td><td>6.000</td><td>6.012</td>" in text


def test_diameter_sweep_uses_lowest_course_floor():
    # API 650 (11th), 5.6.1.1 Note 4 as recorded in test_api650_defaults.py.
    row = builder().calculate()["diameter_sweep"][0]
    assert (row["diameter_m"], row["floor_mm"], row["selected_mm"]) == (10, 6, 8)
    close(row["required_mm"], 4.9 * 10 * 17.7 * 0.9 / 173 + 1.5)


@pytest.mark.parametrize("field", ["diameter_m", "specific_gravity"])
@pytest.mark.parametrize("value", [None, True, False, "1", "", [], 0, -1, math.nan, math.inf, 1e308])
def test_shell_refuses_invalid_overrides(field, value):
    with pytest.raises(ValueError):
        builder().shell(**{field: value})


def test_empty_output_directory_cannot_overwrite_working_directory(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    monkeypatch.setattr("sys.argv", [str(SCRIPT), "--output-dir", ""])
    with pytest.raises(ValueError, match="output_dir"):
        builder().main()
    assert not list(tmp_path.iterdir())


def test_render_refuses_inconsistent_example():
    report = builder()
    data = report.calculate()
    data["inputs"]["specific_gravity"] = False
    with pytest.raises(ValueError):
        report.render(data)


@pytest.mark.parametrize("sweep", ["gravity_sweep", "diameter_sweep"])
def test_missing_sweep_fails_oracle(sweep):
    data = builder().calculate()
    data[sweep] = []
    with pytest.raises(AssertionError):
        assert_oracle(data)


@pytest.mark.parametrize("field", ["floor_mm", "selected_mm", "utilisation", "shell_mass_kg"])
def test_wrong_diameter_result_fails_oracle(field):
    data = builder().calculate()
    data["diameter_sweep"][-1][field] = True
    with pytest.raises(AssertionError):
        assert_oracle(data)


@pytest.mark.parametrize("index, floor", [(False, 6), (0, math.nan), (0, -1)])
def test_course_check_rejects_invalid_reference(index, floor):
    row = builder().calculate()["worked"]["courses"][0]
    with pytest.raises(AssertionError):
        check_course(row, 30, 0.9, index, floor)
