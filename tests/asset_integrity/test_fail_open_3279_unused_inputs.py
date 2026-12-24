"""Issue #3279, A31 and A57: inputs accepted but not used.

A57: ``pipeline_integrity`` validated ``corrosion_length_mm`` but never used
it, and returned the same verdict for a 0 mm and a 10 m defect with nothing
saying that only the wall was screened. The result now names the method
(uniform wall loss) and carries a limitation that the length was not used.

A31: ``assess_dent`` echoed any ``smys_psi`` (0 or NaN included) into its
thresholds. A supplied strength is now required to be finite and positive,
and a validity note states that the screens do not use it.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.asset_integrity.dent_assessment import assess_dent
from digitalmodel.asset_integrity.pipeline_skill import (
    FFS_METHOD_UNIFORM_WALL,
    LIMITATION_LENGTH_NOT_USED,
    PipelineInput,
    pipeline_integrity,
)


# --------------------------------------------------------------------------
# A57 — corrosion length is labelled as unused
# --------------------------------------------------------------------------
@pytest.mark.parametrize("length_mm", [0.0, 10_000.0])
def test_a57_length_is_reported_as_not_used(length_mm):
    # Audit probe: 300 mm OD, 10 mm wall, 5 MPa, 2 mm corrosion, X52.
    r = pipeline_integrity(
        PipelineInput(300, 10, 5, material_grade="X52",
                      corrosion_depth_mm=2, corrosion_length_mm=length_mm)
    )
    assert r.summary["ffs_method"] == FFS_METHOD_UNIFORM_WALL
    assert r.summary["corrosion_length_used"] is False
    assert r.summary["corrosion_length_mm"] == length_mm
    assert r.summary["limitations"] == [LIMITATION_LENGTH_NOT_USED]


def test_a57_safe_pressure_is_the_uniform_wall_value():
    # Hand calculation for the probe: remaining wall 10 - 2 = 8 mm; X52 SMYS
    # 360 MPa in this table (the result echoes it); F = 0.72.
    # Barlow on the remaining wall: 2 * 360 * 8 / 300 = 19.2 MPa; x 0.72 =
    # 13.824 MPa. Required wall 5 * 300 / (2 * 360 * 0.72) = 2.894 mm < 8 mm,
    # RSF = 8 / 10 = 0.8 < 0.9, so the verdict is repair at 13.824 MPa,
    # independent of the defect length.
    short = pipeline_integrity(
        PipelineInput(300, 10, 5, material_grade="X52",
                      corrosion_depth_mm=2, corrosion_length_mm=0.0)
    )
    long = pipeline_integrity(
        PipelineInput(300, 10, 5, material_grade="X52",
                      corrosion_depth_mm=2, corrosion_length_mm=10_000.0)
    )
    assert short.summary["smys_mpa"] == pytest.approx(360.0)
    for r in (short, long):
        assert r.ffs_verdict == "repair"
        assert r.ffs_safe_pressure_mpa == pytest.approx(13.824, abs=1e-3)


@pytest.mark.parametrize("depth, verdict", [(None, "not_evaluated"),
                                            (0.0, "not_applicable")])
def test_a57_no_method_or_limitation_without_a_corrosion_assessment(depth, verdict):
    r = pipeline_integrity(
        PipelineInput(300, 10, 5, material_grade="X52", corrosion_depth_mm=depth)
    )
    assert r.ffs_verdict == verdict
    assert r.summary["ffs_method"] is None
    assert r.summary["limitations"] == []


# --------------------------------------------------------------------------
# A31 — supplied strength is validated and labelled as unused
# --------------------------------------------------------------------------
@pytest.mark.parametrize("smys", [0.0, -52000.0, math.nan, math.inf])
def test_a31_invalid_smys_is_refused(smys):
    with pytest.raises(ValueError, match="smys_psi"):
        assess_dent(12, .5, .2, 5, 5, smys_psi=smys)


def test_a31_valid_smys_is_recorded_with_a_note():
    r = assess_dent(12, .5, .2, 5, 5, smys_psi=52000)
    assert r.thresholds["smys_psi"] == 52000
    assert any("smys_psi is recorded only" in n for n in r.validity_notes)


def test_a31_verdict_does_not_depend_on_smys():
    # d/OD = 0.2 / 12 = 0.0167 passes the 0.07 depth screen; the strain
    # estimate (0.078) exceeds 0.06, so NEEDS_ASSESSMENT with or without SMYS.
    with_s = assess_dent(12, .5, .2, 5, 5, smys_psi=52000)
    without = assess_dent(12, .5, .2, 5, 5)
    assert with_s.verdict == without.verdict == "NEEDS_ASSESSMENT"
    assert not any("smys_psi" in n for n in without.validity_notes)
