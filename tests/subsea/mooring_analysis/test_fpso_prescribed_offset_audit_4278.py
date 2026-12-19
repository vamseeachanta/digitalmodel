"""The zero-offset screening result retains the unbalanced environmental load."""

import json
from dataclasses import replace
from pathlib import Path

import pytest
import yaml
from click.testing import CliRunner

from digitalmodel.subsea.mooring_analysis import MOORING_MATERIALS
from digitalmodel.subsea.mooring_analysis.cli import cli
from digitalmodel.subsea.mooring_analysis.fpso_workflow import FPSOMooringWorkflow


@pytest.mark.parametrize("wind_speed,residual_kn", [(0, 0), (20, 1470)])
def test_item12_workflow_reports_prescribed_offset_residual(tmp_path, wind_speed, residual_kn):
    repo_root = Path(__file__).resolve().parents[3]
    example = repo_root / "examples/workflows/fpso-spread-mooring/input.yml"
    cfg = yaml.safe_load(example.read_text())
    cfg["vessel"]["windage_area"] = 6000
    cfg["environment"].update(wave_hs=0, current_speed=0, wind_speed=wind_speed)
    summary = tmp_path / "result.json"
    cfg["output"]["summary_json"] = str(summary)

    result = FPSOMooringWorkflow().router(cfg)["fpso_mooring"]

    assert result["analysis_type"] == "prescribed_offset"
    assert result["environmental_load_basis"] == "vector resultant of wave, current and wind loads"
    assert result["summary"]["status_basis"] == "prescribed-offset line check"
    assert result["environmental_residual_kN"] == pytest.approx(residual_kn)
    assert json.loads(summary.read_text()) == result


def test_opposing_loads_leave_the_vector_residual(tmp_path):
    repo_root = Path(__file__).resolve().parents[3]
    cfg = yaml.safe_load((repo_root / "examples/workflows/fpso-spread-mooring/input.yml").read_text())
    cfg["vessel"]["windage_area"] = 6000
    cfg["environment"].update(wave_hs=0, current_speed=1.0, current_direction=180.0,
                              wind_speed=20, wind_direction=0.0)
    cfg["output"]["summary_json"] = str(tmp_path / "result.json")
    result = FPSOMooringWorkflow().router(cfg)["fpso_mooring"]
    loads = result["environmental_loads"]
    assert loads["wind_force"] == pytest.approx(1470)
    assert result["environmental_residual_kN"] == pytest.approx(
        abs(loads["current_force"] - loads["wind_force"]))


@pytest.mark.parametrize("wind_speed,residual_kn", [(0, 0), (20, 1470)])
def test_item12_cli_reports_prescribed_offset_residual(
    tmp_path, monkeypatch, wind_speed, residual_kn
):
    # The CLI sets length on the selected material. Keep the catalog entry isolated.
    material = "chain_r3_84"
    monkeypatch.setitem(MOORING_MATERIALS, material, replace(MOORING_MATERIALS[material]))
    output = tmp_path / "design.json"
    run = CliRunner().invoke(cli, [
        "design", "--system-type", "spread", "--water-depth", "100",
        "--wave-hs", "0", "--current-speed", "0", "--wind-speed", str(wind_speed),
        "--output", str(output),
    ])

    assert run.exit_code == 0, run.output
    assert "prescribed-offset check" in run.output.lower()
    assert "overall status (prescribed-offset line check)" in run.output.lower()
    assert f"unbalanced environmental resultant: {residual_kn:.2f} kn" in run.output.lower()
    result = json.loads(output.read_text())
    assert result["analysis_type"] == "prescribed_offset"
    assert result["environmental_load_basis"] == "vector resultant of wave, current and wind loads"
    assert result["summary"]["status_basis"] == "prescribed-offset line check"
    assert result["environmental_residual_kN"] == pytest.approx(residual_kn)
