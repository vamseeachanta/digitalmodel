"""Issue #1786 build123d plate screen: closed-form checks and run outcomes.

Hand values for the default plate (100 x 60 x 10 mm, 20 mm hole at x=30, y=30):
volume = 60000 - 1000*pi = 56858.407 mm3;
x centroid = (60000*50 - 1000*pi*30) / 56858.407 = 51.105 mm; y = 30 mm; z = 5 mm.
"""

import importlib.util
import json
import sys
from pathlib import Path

import pytest

SCRIPT = Path(__file__).resolve().parents[2] / "scripts/cad/build123d_plate_screen.py"
SPEC = importlib.util.spec_from_file_location("build123d_plate_screen", SCRIPT)
screen = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = screen
SPEC.loader.exec_module(screen)


def measured_like(expected, **overrides):
    row = {
        "brep_valid": True,
        "solid_count": 1,
        "volume_mm3": expected["volume_mm3"],
        "centroid_mm": list(expected["centroid_mm"]),
    }
    row.update(overrides)
    return row


def test_closed_form_matches_hand_values():
    expected = screen.expected_properties(screen.Plate())
    assert expected["volume_mm3"] == pytest.approx(56858.407, abs=1e-3)
    cx, cy, cz = expected["centroid_mm"]
    assert cx == pytest.approx(51.105, abs=1e-3)
    assert (cy, cz) == pytest.approx((30.000, 5.000), abs=1e-12)
    assert expected["solid_count"] == 1


def test_centred_hole_leaves_centroid_at_block_centre():
    plate = screen.Plate(hole_x_mm=50.000, hole_y_mm=30.000)
    assert screen.expected_properties(plate)["centroid_mm"] == pytest.approx(
        [50.000, 30.000, 5.000], abs=1e-9
    )


@pytest.mark.parametrize(
    "kwargs",
    [
        {"hole_x_mm": 5.000},
        {"hole_y_mm": 55.000},
        {"hole_diameter_mm": 0.0},
        {"thickness_mm": -1.0},
        {"length_mm": float("nan")},
    ],
)
def test_invalid_plate_rejected(kwargs):
    with pytest.raises(ValueError):
        screen.Plate(**kwargs)


def test_compare_passes_within_tolerance():
    expected = screen.expected_properties(screen.Plate())
    near = measured_like(expected, volume_mm3=expected["volume_mm3"] * (1 + 5e-7))
    result = screen.compare(expected, near)
    assert result["status"] == "pass"
    assert set(result["checks"].values()) == {"pass"}


@pytest.mark.parametrize(
    "override, failed",
    [
        ({"brep_valid": False}, "brep_valid"),
        ({"solid_count": 2}, "solid_count"),
        ({"volume_mm3": 60000.0}, "volume"),
        ({"centroid_mm": [50.000, 30.000, 5.000]}, "centroid"),
    ],
)
def test_compare_fails_each_check(override, failed):
    expected = screen.expected_properties(screen.Plate())
    result = screen.compare(expected, measured_like(expected, **override))
    assert result["status"] == "fail"
    assert [k for k, v in result["checks"].items() if v == "fail"] == [failed]


def test_missing_packages_give_not_run_without_capability_claim(tmp_path, monkeypatch):
    monkeypatch.setattr(screen.importlib.util, "find_spec", lambda name: None)
    manifest = screen.run_screen(tmp_path)
    assert manifest["status"] == "not_run"
    assert manifest["missing"] == ["build123d", "cadquery-ocp"]
    assert manifest["comparative_ranking"] is None
    assert "measured" not in manifest
    assert not (tmp_path / "plate.step").exists()
    written = json.loads((tmp_path / "manifest.json").read_text(encoding="utf-8"))
    assert written["status"] == "not_run"
    env = written["environment"]
    assert set(env) == {
        "python",
        "implementation",
        "os",
        "os_release",
        "machine",
        "packages",
    }
    assert set(env["packages"]) == {"build123d", "cadquery-ocp"}


def test_cli_exit_code_reports_not_run(tmp_path, monkeypatch, capsys):
    monkeypatch.setattr(screen.importlib.util, "find_spec", lambda name: None)
    assert screen.main(["--output-dir", str(tmp_path)]) == 2
    assert json.loads(capsys.readouterr().out)["status"] == "not_run"


def test_kernel_screen_matches_closed_form(tmp_path):
    pytest.importorskip("build123d")
    pytest.importorskip("OCP")
    manifest = screen.run_screen(tmp_path)
    assert manifest["checks"] == {
        "brep_valid": "pass",
        "solid_count": "pass",
        "volume": "pass",
        "centroid": "pass",
    }
    assert manifest["status"] == "pass"
    assert (tmp_path / "plate.step").stat().st_size > 0
