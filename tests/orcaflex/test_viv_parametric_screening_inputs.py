"""Input contracts for the parametric VIV workflow and its response output."""

import json

import pytest

from digitalmodel.orcaflex.viv_screening import BeamProperties
from digitalmodel.orcaflex.viv_screening_workflow import VIVParametricScreeningWorkflow


def run_screen(result_dir, **params):
    basename = "viv_parametric_screening"
    cfg = {
        "basename": basename,
        "Analysis": {"result_folder": result_dir},
        basename: params,
    }
    return VIVParametricScreeningWorkflow().router(cfg)[basename]


@pytest.mark.parametrize("n_modes", [1.9, True, "1"])
def test_workflow_rejects_coerced_mode_counts(tmp_path, n_modes):
    with pytest.raises(ValueError, match="n_modes must be a positive integer"):
        run_screen(tmp_path, n_modes=n_modes)
    assert not list(tmp_path.iterdir())


def test_workflow_rejects_band_unsupported_by_response_model(tmp_path):
    beam = BeamProperties()
    speed = 6 * beam.natural_frequency(1) * beam.outer_diameter
    with pytest.raises(ValueError, match="lock_in_vr_range"):
        run_screen(tmp_path, input={"current_speed": speed, "lock_in_vr_range": [8, 10]}, n_modes=1)
    assert not list(tmp_path.iterdir())


def test_workflow_accepts_explicit_response_band_and_integer_mode_count(tmp_path):
    beam = BeamProperties()
    speed = 6 * beam.natural_frequency(1) * beam.outer_diameter
    result = run_screen(tmp_path, input={"current_speed": speed, "lock_in_vr_range": [4, 8]}, n_modes=1)
    payload = json.loads((tmp_path / "results.json").read_text(encoding="utf-8"))
    assert payload["meta"]["n_modes"] == 1
    assert result["critical_vr"] == 6
    assert result["lock_in"] is True
    assert result["a_d_ratio"] > 0
