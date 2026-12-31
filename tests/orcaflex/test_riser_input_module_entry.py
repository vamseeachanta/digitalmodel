"""``python -m digitalmodel <riser input.yml>`` runs the unified riser schema (#809).

A YAML mapping with a top-level ``riser_type`` and no ``basename`` is a
unified riser input. The module entry validates it, runs the existing
``riser_config`` calculator for its type and prints one JSON document.
"""

from __future__ import annotations

import json
import subprocess
import sys
from pathlib import Path
from unittest.mock import patch

import numpy as np
import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.orcaflex.riser_input_schema import validate_riser_input

REPO_ROOT = Path(__file__).resolve().parents[2]
EXAMPLES = REPO_ROOT / "examples" / "riser_input"


def _main(path: Path, capsys) -> dict:
    import digitalmodel.__main__ as entry

    with patch.object(sys, "argv", ["digitalmodel", str(path)]):
        assert entry.main() == 0
    return json.loads(capsys.readouterr().out)


@pytest.mark.parametrize(
    "stem, method, key",
    [
        ("scr", "calculate_geometry", "top_tension_kN"),
        ("slwr", "size_buoyancy_section", "total_riser_length_m"),
        ("flexible", "size_buoyancy_section", "total_riser_length_m"),
        ("ttr", "calculate_top_tension", "required_top_tension_kN"),
        ("drilling", "calculate_stroke", "design_stroke_m"),
    ],
)
def test_each_example_runs_through_module_entry(stem, method, key, capsys):
    path = EXAMPLES / f"riser_{stem}.yml"
    out = _main(path, capsys)
    data = yaml.safe_load(path.read_text())
    expected = getattr(validate_riser_input(data).to_legacy(), method)()[key]
    assert out["riser_type"] == data["riser_type"]
    assert out["name"] == data["name"]
    assert out["results"][key] == expected


def test_drilling_lists_inputs_not_passed_to_calculator(capsys):
    out = _main(EXAMPLES / "riser_drilling.yml", capsys)
    assert {"mud_density", "dynamic_factor", "environment"} <= set(
        out["inputs_not_passed"]
    )
    assert "water_depth" not in out["inputs_not_passed"]


def test_invalid_riser_type_fails_loudly(tmp_path, capsys):
    path = tmp_path / "bad.yml"
    path.write_text("riser_type: SPAR\n")
    with pytest.raises(ValidationError):
        _main(path, capsys)


def test_file_with_basename_is_not_taken_as_riser_input(tmp_path):
    import digitalmodel.__main__ as entry

    path = tmp_path / "other.yml"
    path.write_text("basename: viv_screening\nriser_type: SCR\n")
    with patch.object(sys, "argv", ["digitalmodel", str(path)]):
        assert entry._run_riser_input() is False


def test_module_entry_subprocess_scr():
    proc = subprocess.run(
        [sys.executable, "-m", "digitalmodel", str(EXAMPLES / "riser_scr.yml")],
        capture_output=True,
        text=True,
        cwd=REPO_ROOT,
        timeout=300,
    )
    assert proc.returncode == 0, proc.stderr
    assert json.loads(proc.stdout)["riser_type"] == "SCR"


@pytest.mark.parametrize(
    "value",
    [True, np.bool_(True), float("inf"), float("-inf"), float("nan"), "1500",
     None, 1500 + 0j, [1500.0]],
)
@pytest.mark.parametrize(
    "block, field",
    [("geometry", "water_depth"), ("geometry", "hang_off_elevation"),
     ("material", "outer_diameter"), ("environment", "wave_height"),
     ("analysis", "safety_factor"), (None, "hang_off_angle_from_vertical")],
)
def test_schema_refuses_non_real_or_non_finite(block, field, value):
    data = {"riser_type": "SCR"}
    if block is None:
        data[field] = value
    else:
        data[block] = {field: value}
    with pytest.raises(ValidationError):
        validate_riser_input(data)


@pytest.mark.parametrize("value", [np.int32(1500), np.int64(1500), np.float64(1500.0), 1500])
def test_schema_accepts_numpy_and_python_reals(value):
    model = validate_riser_input({"riser_type": "TTR", "geometry": {"water_depth": value}})
    assert model.geometry.water_depth == 1500.0
    assert type(model.geometry.water_depth) is float


@pytest.mark.parametrize("value", ["yes", 1, None])
def test_boolean_flags_refuse_text_and_numbers(value):
    with pytest.raises(ValidationError):
        validate_riser_input({"riser_type": "flexible", "bend_stiffener": value})
    with pytest.raises(ValidationError):
        validate_riser_input({"riser_type": "SCR", "analysis": {"run_dynamics": value}})
