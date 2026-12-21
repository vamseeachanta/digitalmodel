"""A pressure reported as safe holds the design factor (#5434, PRO-118)."""

import math

import pytest

from digitalmodel.asset_integrity.pipeline_skill import PipelineInput, pipeline_integrity


def test_corroded_safe_pressure_holds_the_design_factor():
    # 323.9 x 12.7 mm X65 (SMYS 450 MPa), 5 mm corrosion: remaining wall 7.7 mm.
    # Barlow 2 x 450 x 7.7 / 323.9 = 21.395 MPa (reported on main); x 0.72 = 15.405.
    r = pipeline_integrity(PipelineInput(323.9, 12.7, 10.0, "X65", 5.0, 100.0))
    assert r.ffs_verdict == "repair"
    expected = 2 * 450.0 * 7.7 / 323.9 * 0.72
    assert r.ffs_safe_pressure_mpa == pytest.approx(round(expected, 3), abs=1e-3)
    assert r.summary["design_factor"] == 0.72


def test_design_factor_from_the_input_is_used_in_both_steps():
    base = pipeline_integrity(PipelineInput(323.9, 12.7, 10.0, "X65", 5.0, 100.0))
    r = pipeline_integrity(
        PipelineInput(323.9, 12.7, 10.0, "X65", 5.0, 100.0, design_factor=0.6)
    )
    assert r.ffs_safe_pressure_mpa == pytest.approx(2 * 450.0 * 7.7 / 323.9 * 0.6, abs=1e-3)
    assert r.utilisation_ratio == pytest.approx(base.utilisation_ratio * 0.72 / 0.6, rel=1e-5)


@pytest.mark.parametrize("factor", [0.0, -0.5, 1.2, math.nan])
def test_design_factor_outside_its_range_is_refused(factor):
    with pytest.raises(ValueError, match="design_factor"):
        PipelineInput(323.9, 12.7, 10.0, "X65", 5.0, 100.0, design_factor=factor)
