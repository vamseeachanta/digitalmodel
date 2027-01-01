"""Check the public failure-mode registers against the cases they describe."""

from pathlib import Path
from unittest.mock import Mock

import pytest

ROOT = Path(__file__).resolve().parents[2]


def _row(module, key):
    pack = ROOT / "src/digitalmodel" / module / "docs/agent-pack.md"
    return next(line for line in pack.read_text(encoding="utf-8").splitlines()
                if line.startswith(f"| {key} |"))


def test_auto_hst_loader(tmp_path):
    from digitalmodel.hydrodynamics.capytaine import mesh_adapter as adapter

    path = tmp_path / "hull.hst"
    path.touch()
    solver = Mock()
    assert adapter._detect_format(path) == adapter.MeshFormat.MESHIO
    adapter._load_mesh_file(solver, path, adapter.MeshFormat.AUTO)
    solver.load_mesh.assert_called_once_with(str(path), file_format=".hst")
    row = _row("hydrodynamics/capytaine", "S13")
    assert "AUTO" in row and "cpt.load_mesh" in row and "explicit" in row


def test_capytaine_detection_sources():
    pack = "hydrodynamics/capytaine"
    assert "| C07 |" in _row(pack, "S08")
    assert "no detection check" in _row(pack, "S28")
    assert "test_excitation_table_follows_labels_and_display_units" in _row(pack, "S44")


def test_short_failed_fat_row(tmp_path):
    from digitalmodel.power.commissioning import (
        CommissioningPhase, CommissioningSequenceGenerator, TestResultsValidator,
    )

    steps = CommissioningSequenceGenerator({}).generate_sequence(CommissioningPhase.FAT)
    validator = TestResultsValidator(steps)
    csv = tmp_path / "results.csv"
    csv.write_text("step_id,status,actual_value,notes,timestamp\nFAT-001,fail\nFAT-002,not_run\n")
    item, = validator.generate_punch_list(validator.load_results_csv(str(csv)))
    assert (item.step_id, item.severity) == ("FAT-001", "critical")
    for key in ("Punch selection", "2026-11-07"):
        row = _row("power/commissioning", key)
        assert "missing" in row and "`not_run`" in row and "critical" in row


def test_registered_raw_record_pga(tmp_path):
    import yaml
    from digitalmodel.seismic.response_spectrum.workflow import router

    path = ROOT / "examples/workflows/response-spectrum/input.yml"
    cfg = yaml.safe_load(path.read_text(encoding="utf-8"))
    cfg["_config_file_path"] = str(path)
    cfg["response_spectrum"]["output_dir"] = str(tmp_path)
    summary = router(cfg)["response_spectrum"]["summary"]
    assert summary["pga_g"] == pytest.approx(0.31882)
    assert summary["pga_m_s2"] == pytest.approx(0.31882 * 9.80665)
    row = _row("seismic/response_spectrum", "O2")
    assert "raw-record PGA" in row and "additional intensity measures" in row


def test_antiparallel_guard_at_pin_and_after_9336():
    import math
    from digitalmodel.well.completion.pump_down.force_balance import tension_profile

    # At the pin the rounded cosine one ulp above -1 escaped the turn guard.
    assert math.pi - math.acos(math.nextafter(-1.0, 0.0)) > 1e-8
    stations = [
        dict(measured_depth_m=0, inclination_deg=80, azimuth_deg=0),
        dict(measured_depth_m=1000, inclination_deg=100, azimuth_deg=180),
    ]
    with pytest.raises(ValueError, match="antiparallel"):
        tension_profile(stations, 1000, 2)
    row = _row("well/wellpath", "S27")
    assert "rounding" in row and "#9336" in row
