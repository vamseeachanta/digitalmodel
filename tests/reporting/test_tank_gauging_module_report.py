# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7998)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_tank_gauging_module_report.py"
REPORT = ROOT / "docs/reports/modules/tank_gauging"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("tank_gauging_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-12)


def hand():
    """Synthetic prismatic box tank: L 10 m, B 8 m, H 5 m; V = L B h."""
    length, breadth, height = 10.0, 8.0, 5.0
    sounding = 2.35
    volume = length * breadth * sounding
    centre = sounding - 4.0 * math.tan(math.radians(0.5)) - 3.0 * math.tan(math.radians(1.0))
    density = 850.0 / (1 + 9.0e-4 * (35.0 - 15.0))
    fsm = density * length * breadth**3 / 12
    return {
        "ullage_m": height - sounding,
        "volume_m3": volume,
        "ullage_table_volume_m3": volume,
        "inverse_sounding_m": sounding,
        "centre_sounding_m": centre,
        "centre_volume_m3": length * breadth * centre,
        "corrected_depth_m": sounding - 0.0875,
        "corrected_volume_m3": length * breadth * (sounding - 0.0875),
        "density_kg_m3": density,
        "mass_kg": volume * density,
        "attitude_mass_kg": length * breadth * centre * density,
        "free_surface_moment_kg_m": fsm,
        "gm_loss_m": fsm / 20.0e6,
    }


def assert_oracle(data):
    i = data["inputs"]
    assert (i["length_m"], i["breadth_m"], i["height_m"]) == (10.0, 8.0, 5.0)
    assert i["sounding_m"] == 2.35 and i["displacement_kg"] == 20.0e6
    for key, value in hand().items():
        close(data["worked"][key], value)
    assert data["worked"]["volume_m3"] == pytest.approx(188.0, abs=1e-9)
    assert data["worked"]["centre_sounding_m"] == pytest.approx(2.262727, abs=5e-7)
    assert data["worked"]["empty_fsm_kg_m"] == 0.0
    assert data["worked"]["pressed_full_fsm_kg_m"] == 0.0
    density = hand()["density_kg_m3"]
    for b, row in zip(i["sweep_breadth_m"], data["breadth_sweep"], strict=True):
        close(row["free_surface_moment_kg_m"], density * 10.0 * b**3 / 12)
        close(row["gm_loss_m"], density * 10.0 * b**3 / 12 / 20.0e6)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["free_surface_moment_kg_m"] *= 1.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_refusals_are_recorded():
    refusals = builder().calculate()["refusals"]
    assert refusals and all(r["raised"] == "ValueError" for r in refusals)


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


def test_index_points_to_report():
    assert (ROOT / "docs/reports/modules/tank_gauging/index.html").is_file()


def test_level_and_offset_gauge_masses_are_distinct():
    module = builder()
    data = module.calculate()
    w = data["worked"]
    assert w["mass_kg"] == pytest.approx(156974.46, abs=0.005)
    assert w["attitude_mass_kg"] == pytest.approx(151144.85, abs=0.005)
    page = module.render(data)
    assert "Level reference mass" in page and "Offset gauge mass" in page


def test_empty_cli_destination_writes_nothing(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    monkeypatch.setattr("sys.argv", [str(SCRIPT), "--output-dir", ""])
    with pytest.raises(SystemExit) as exc:
        builder().main()
    assert exc.value.code == 2
    assert not list(tmp_path.iterdir())


@pytest.mark.parametrize("name", ARTIFACTS)
def test_unrelated_artifact_blocks_all_writes(tmp_path, name):
    path = tmp_path / name
    path.write_bytes(b"unrelated")
    with pytest.raises(FileExistsError):
        builder().build(tmp_path)
    assert list(tmp_path.iterdir()) == [path]
    assert path.read_bytes() == b"unrelated"


def test_rebuild_preserves_local_edits(tmp_path):
    module = builder()
    module.build(tmp_path)
    module.build(tmp_path)
    readme = tmp_path / "README.md"
    readme.write_bytes(b"local notes")
    with pytest.raises(FileExistsError):
        module.build(tmp_path)
    assert readme.read_bytes() == b"local notes"
