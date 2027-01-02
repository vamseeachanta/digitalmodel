"""One YAML input for the box barge slice 1 calculation and slice 2 shell model (#9477).

The golden case is the contract row of ``barge_longitudinal_strength``
(tests/contracts/mcp_ported_functions.yaml, website parity case 10): a
100 m x 20 m x 8 m box at 82 t/m, rho 1.025 t/m3, hogging on a 5 m wave of
hull length. By hand, M_mid = rho B H L^2 / (4 pi^2) = 25963.553 t m.
"""

from __future__ import annotations

import subprocess
import sys
from math import pi
from pathlib import Path

import pytest
import yaml

from digitalmodel.naval_architecture.box_barge_case import (
    CASES,
    box_barge_case_from_mapping,
    load_box_barge_case,
)
from digitalmodel.naval_architecture.box_barge_shell_model import (
    FlatBarLongitudinal,
    FlatBarTransverseFrame,
    build_box_barge_shell_model,
)
from digitalmodel.naval_architecture.box_barge_wave_bending import (
    WeightStrip,
    box_barge_wave_bending,
)

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "reusable" / "write_box_barge_decks.py"

M_CLOSED = 1.025 * 20.0 * 5.0 * 100.0**2 / (4 * pi**2)  # 25963.553 t m

CASE = {
    "length_m": 100.0,
    "breadth_m": 20.0,
    "depth_m": 8.0,
    "deck_thickness_m": 0.012,
    "bottom_thickness_m": 0.012,
    "side_thickness_m": 0.010,
    "end_bulkhead_thickness_m": 0.010,
    "youngs_modulus_gpa": 200.0,
    "poissons_ratio": 0.3,
    "water_density_t_m3": 1.025,
    "wave_height_m": 5.0,
    "wave_length_m": 100.0,
    "weight_strips": [{"x_end_m": 100.0, "weight_t_per_m": 82.0}],
    "longitudinals": [{"plate": "DECK", "y_m": 0.0, "height_m": 0.2, "thickness_m": 0.012}],
    "frames": [{"x_m": 50.0, "height_m": 0.3, "thickness_m": 0.010}],
}


def test_slice1_hogging_from_the_yaml_matches_the_closed_form():
    case = box_barge_case_from_mapping(CASE)
    result = case.wave_bending("hogging")
    assert result.max_hogging_t_m == pytest.approx(M_CLOSED, rel=1e-4)
    direct = box_barge_wave_bending(
        (WeightStrip(100.0, 82.0),), breadth_m=20.0, depth_m=8.0,
        water_density_t_m3=1.025, wave_height_m=5.0, wave_length_m=100.0,
        case="hogging",
    )
    assert result.max_hogging_t_m == direct.max_hogging_t_m


@pytest.mark.parametrize("name", CASES)
def test_shell_model_from_the_same_yaml_carries_the_slice1_moment(name):
    case = box_barge_case_from_mapping(CASE)
    shell = case.shell_input(name)
    assert (shell.length_m, shell.breadth_m, shell.depth_m) == (100.0, 20.0, 8.0)
    assert shell.youngs_modulus_pa == 200e9
    assert shell.longitudinals == (FlatBarLongitudinal("DECK", 0.0, 0.2, 0.012),)
    assert shell.frames == (FlatBarTransverseFrame(50.0, 0.3, 0.010),)
    model = build_box_barge_shell_model(shell, 20, 4, 2)
    reference = case.wave_bending(name)
    peak = max(abs(v) for v in model.station_moment_t_m)
    if name == "still":
        assert peak == pytest.approx(0.0, abs=1e-6 * M_CLOSED)
    else:
        assert peak == pytest.approx(max(reference.max_hogging_t_m,
                                         -reference.max_sagging_t_m), rel=0.01)


def test_yaml_file_round_trip(tmp_path):
    path = tmp_path / "barge.yaml"
    path.write_text(yaml.safe_dump(CASE), encoding="utf-8")
    assert load_box_barge_case(path) == box_barge_case_from_mapping(CASE)


@pytest.mark.parametrize("key", ["youngs_modulus_gpa", "wave_height_m", "weight_strips"])
def test_missing_value_is_refused_not_defaulted(key):
    data = {k: v for k, v in CASE.items() if k != key}
    with pytest.raises(ValueError, match=key):
        box_barge_case_from_mapping(data)


def test_unknown_key_is_refused():
    with pytest.raises(ValueError, match="wave_hieght_m"):
        box_barge_case_from_mapping({**CASE, "wave_hieght_m": 5.0})


def test_side_longitudinal_is_read_by_its_side_key():
    data = {**CASE, "longitudinals": [
        {"side": "PORT", "z_m": 4.0, "height_m": 0.2, "thickness_m": 0.01}]}
    shell = box_barge_case_from_mapping(data).shell_input("still")
    assert shell.longitudinals[0].side == "PORT"


def test_script_writes_both_decks_per_case_and_mesh(tmp_path):
    path = tmp_path / "barge.yaml"
    path.write_text(yaml.safe_dump(CASE), encoding="utf-8")
    out = tmp_path / "decks"
    subprocess.run(
        [sys.executable, str(SCRIPT), str(path), "--out", str(out),
         "--mesh", "10,4,2", "--mesh", "20,4,2"],
        check=True, capture_output=True, text=True,
    )
    names = sorted(p.name for p in out.iterdir())
    for case in CASES:
        for mesh in ("10x4x2", "20x4x2"):
            assert f"{case}_{mesh}.inp" in names
            assert f"{case}_{mesh}.bdf" in names
        assert f"{case}_slice1.json" in names


def test_reused_output_directory_drops_a_stale_mystran_deck(tmp_path):
    """An offset model writes no .bdf, so an older concentric .bdf must go.

    Otherwise a reused directory pairs a concentric MYSTRAN deck with an
    offset CalculiX deck of the same name (review thread on #9833).
    """
    out = tmp_path / "decks"
    concentric = tmp_path / "concentric.yaml"
    concentric.write_text(yaml.safe_dump(CASE), encoding="utf-8")
    offset = tmp_path / "offset.yaml"
    offset.write_text(yaml.safe_dump(
        {**CASE, "offset_longitudinals": True, "offset_frames": True}),
        encoding="utf-8")
    for path in (concentric, offset):
        subprocess.run(
            [sys.executable, str(SCRIPT), str(path), "--out", str(out),
             "--mesh", "10,4,2"],
            check=True, capture_output=True, text=True,
        )
    names = sorted(p.name for p in out.iterdir())
    for case in CASES:
        assert f"{case}_10x4x2.inp" in names
        assert f"{case}_10x4x2.bdf" not in names
