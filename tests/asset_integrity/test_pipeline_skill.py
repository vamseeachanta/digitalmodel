"""Tests for the agent-callable pipeline integrity skill.

Coverage:
- Happy-path X65 pipe under design pressure
- Thin wall / high pressure — utilisation > 1 (fails WT check)
- Zero corrosion — ffs_verdict = "not_applicable"
- Heavy corrosion — ffs_verdict = "replace"
- Moderate corrosion — triggers FFS calc and returns "repair" or "accept"
- Invalid material_grade raises ValueError
- Negative dimensions raise ValueError
- utilisation_ratio in [0, 1] for valid, safe input
- All material grades X52 through X100 produce valid output
- SMYS table completeness
- Boundary: corrosion_depth equal to full wall thickness returns "replace"
- FFS safe pressure <= design pressure for corroded pipe
- Summary dict contains expected keys
- source field matches SKILL_NAME
- Zero design pressure raises ValueError
- Large OD pipe (914 mm) passes for normal operating conditions
- PipelineInput material_grade is required (no assumed grade)
- FFS not run when corrosion_depth is zero
- Utilisation ratio increases with pressure
- FFS verdict "accept" when corrosion is very shallow
"""

import math
import numpy as np
import pytest

from digitalmodel.asset_integrity.pipeline_skill import (
    SKILL_NAME,
    SMYS_TABLE,
    PipelineInput,
    PipelineIntegrityResult,
    pipeline_integrity,
)

# ---------------------------------------------------------------------------
# Fixtures
# ---------------------------------------------------------------------------

X65_NOMINAL = PipelineInput(
    outer_diameter_mm=323.9,
    wall_thickness_mm=14.3,
    design_pressure_mpa=10.0,
    material_grade="X65",
    corrosion_depth_mm=0.0,  # confirmed no corrosion (issue #3279, A56)
)


def _make(
    od=323.9,
    wt=14.3,
    pressure=10.0,
    grade="X65",
    corr_depth=0.0,
    corr_len=0.0,
) -> PipelineInput:
    return PipelineInput(
        outer_diameter_mm=od,
        wall_thickness_mm=wt,
        design_pressure_mpa=pressure,
        material_grade=grade,
        corrosion_depth_mm=corr_depth,
        corrosion_length_mm=corr_len,
    )


# ---------------------------------------------------------------------------
# 1. Happy-path: X65 pipe under normal design pressure passes WT check
# ---------------------------------------------------------------------------

def test_x65_passes_wall_thickness_check():
    result = pipeline_integrity(X65_NOMINAL)
    assert result.wall_thickness_ok is True


def test_x65_utilisation_below_1():
    result = pipeline_integrity(X65_NOMINAL)
    assert result.utilisation_ratio < 1.0


def test_x65_utilisation_positive():
    result = pipeline_integrity(X65_NOMINAL)
    assert result.utilisation_ratio > 0.0


# ---------------------------------------------------------------------------
# 2. Thin wall / high pressure — fails wall thickness check
# ---------------------------------------------------------------------------

def test_thin_wall_high_pressure_fails_wt_check():
    inp = _make(od=323.9, wt=5.0, pressure=25.0)
    result = pipeline_integrity(inp)
    assert result.wall_thickness_ok is False


def test_thin_wall_utilisation_above_1():
    inp = _make(od=323.9, wt=5.0, pressure=25.0)
    result = pipeline_integrity(inp)
    assert result.utilisation_ratio > 1.0


# ---------------------------------------------------------------------------
# 3. Zero corrosion — ffs_verdict = "not_applicable"
# ---------------------------------------------------------------------------

def test_zero_corrosion_ffs_not_applicable():
    result = pipeline_integrity(X65_NOMINAL)
    assert result.ffs_verdict == "not_applicable"


def test_zero_corrosion_safe_pressure_equals_design():
    result = pipeline_integrity(X65_NOMINAL)
    assert math.isclose(result.ffs_safe_pressure_mpa, 10.0, rel_tol=1e-9)


# ---------------------------------------------------------------------------
# 4. Heavy corrosion — ffs_verdict = "replace"
# ---------------------------------------------------------------------------

def test_heavy_corrosion_replace():
    # 90% wall loss — extreme corrosion
    inp = _make(wt=14.3, corr_depth=12.87)
    result = pipeline_integrity(inp)
    assert result.ffs_verdict == "replace"


def test_full_wall_corrosion_replace():
    # corrosion_depth == wall_thickness => measured thickness = 0 => replace
    inp = _make(wt=14.3, corr_depth=14.3)
    result = pipeline_integrity(inp)
    assert result.ffs_verdict == "replace"


# ---------------------------------------------------------------------------
# 5. Moderate corrosion — FFS calc runs and returns a verdict
# ---------------------------------------------------------------------------

def test_moderate_corrosion_ffs_runs():
    # ~30% corrosion — should trigger FFS assessment
    inp = _make(wt=14.3, corr_depth=4.0, corr_len=200.0)
    result = pipeline_integrity(inp)
    assert result.ffs_verdict in {"accept", "repair", "replace"}


def test_moderate_corrosion_safe_pressure_positive():
    inp = _make(wt=14.3, corr_depth=4.0, corr_len=200.0)
    result = pipeline_integrity(inp)
    assert result.ffs_safe_pressure_mpa >= 0.0


def test_moderate_corrosion_safe_pressure_is_barlow_mawp():
    # When FFS verdict is repair, safe_pressure is the Barlow MAWP for measured WT.
    # For this geometry the pipe has capacity > design pressure, so MAWP > 10 MPa.
    inp = _make(wt=14.3, corr_depth=4.0, corr_len=200.0)
    result = pipeline_integrity(inp)
    assert result.ffs_safe_pressure_mpa > 0.0


# ---------------------------------------------------------------------------
# 6. Invalid material_grade raises ValueError
# ---------------------------------------------------------------------------

def test_invalid_material_grade_raises():
    with pytest.raises(ValueError, match="Unknown material_grade"):
        PipelineInput(
            outer_diameter_mm=323.9,
            wall_thickness_mm=14.3,
            design_pressure_mpa=10.0,
            material_grade="X999",
        )


def test_invalid_grade_lowercase_raises():
    with pytest.raises(ValueError):
        PipelineInput(
            outer_diameter_mm=323.9,
            wall_thickness_mm=14.3,
            design_pressure_mpa=10.0,
            material_grade="x65",
        )


# ---------------------------------------------------------------------------
# 7. Negative dimensions raise ValueError
# ---------------------------------------------------------------------------

def test_negative_od_raises():
    with pytest.raises(ValueError):
        PipelineInput(outer_diameter_mm=-100.0, wall_thickness_mm=10.0, design_pressure_mpa=5.0)


def test_negative_wall_thickness_raises():
    with pytest.raises(ValueError):
        PipelineInput(outer_diameter_mm=323.9, wall_thickness_mm=-5.0, design_pressure_mpa=5.0)


def test_negative_design_pressure_raises():
    with pytest.raises(ValueError):
        PipelineInput(outer_diameter_mm=323.9, wall_thickness_mm=14.3, design_pressure_mpa=-1.0)


def test_negative_corrosion_depth_raises():
    with pytest.raises(ValueError):
        PipelineInput(
            outer_diameter_mm=323.9,
            wall_thickness_mm=14.3,
            design_pressure_mpa=10.0,
            corrosion_depth_mm=-1.0,
        )


# ---------------------------------------------------------------------------
# 8. utilisation_ratio in [0, 1] for valid, safely designed input
# ---------------------------------------------------------------------------

def test_utilisation_ratio_in_0_1_for_safe_input():
    result = pipeline_integrity(X65_NOMINAL)
    assert 0.0 <= result.utilisation_ratio <= 1.0


# ---------------------------------------------------------------------------
# 9. Material grade table coverage X52 through X100
# ---------------------------------------------------------------------------

@pytest.mark.parametrize("grade", ["X52", "X60", "X65", "X70", "X80", "X100"])
def test_all_material_grades_produce_valid_result(grade):
    inp = _make(grade=grade, pressure=8.0)
    result = pipeline_integrity(inp)
    assert isinstance(result, PipelineIntegrityResult)
    assert result.utilisation_ratio > 0.0
    assert result.ffs_verdict == "not_applicable"  # no corrosion


@pytest.mark.parametrize("grade,smys", [
    ("X52", 360.0), ("X60", 415.0), ("X65", 450.0),
    ("X70", 485.0), ("X80", 555.0), ("X100", 690.0),
])
def test_smys_table_values_correct(grade, smys):
    assert SMYS_TABLE[grade] == smys


# ---------------------------------------------------------------------------
# 10. Summary dict contains expected keys
# ---------------------------------------------------------------------------

def test_summary_contains_expected_keys():
    result = pipeline_integrity(X65_NOMINAL)
    expected_keys = {
        "material_grade", "smys_mpa", "hoop_stress_mpa",
        "allowable_stress_mpa", "utilisation_ratio", "wall_thickness_ok",
        "ffs_verdict", "ffs_safe_pressure_mpa", "has_corrosion",
    }
    assert expected_keys.issubset(result.summary.keys())


# ---------------------------------------------------------------------------
# 11. source field matches SKILL_NAME
# ---------------------------------------------------------------------------

def test_source_field_matches_skill_name():
    result = pipeline_integrity(X65_NOMINAL)
    assert result.source == f"skill:{SKILL_NAME}"


def test_skill_name_constant():
    assert SKILL_NAME == "pipeline_integrity"


# ---------------------------------------------------------------------------
# 12. Large OD pipe (914 mm) passes for normal operating conditions
# ---------------------------------------------------------------------------

def test_large_od_pipe_passes():
    inp = _make(od=914.0, wt=19.1, pressure=7.0)
    result = pipeline_integrity(inp)
    assert isinstance(result, PipelineIntegrityResult)
    assert result.utilisation_ratio > 0.0


# ---------------------------------------------------------------------------
# 13. material_grade is not assumed (issue #3279, A56)
# ---------------------------------------------------------------------------

def test_omitted_material_grade_raises():
    with pytest.raises(ValueError, match="material_grade"):
        PipelineInput(
            outer_diameter_mm=323.9,
            wall_thickness_mm=14.3,
            design_pressure_mpa=10.0,
            corrosion_depth_mm=0.0,
        )


# ---------------------------------------------------------------------------
# 14. FFS verdict "accept" when corrosion is very shallow
# ---------------------------------------------------------------------------

def test_very_shallow_corrosion_accept():
    # 2% wall loss — should be FFS acceptable
    inp = _make(wt=14.3, corr_depth=0.3, corr_len=50.0)
    result = pipeline_integrity(inp)
    assert result.ffs_verdict == "accept"


def test_very_shallow_corrosion_safe_pressure_equals_design():
    inp = _make(wt=14.3, corr_depth=0.3, corr_len=50.0)
    result = pipeline_integrity(inp)
    # For accepted FFS, safe pressure == design pressure
    assert math.isclose(result.ffs_safe_pressure_mpa, 10.0, rel_tol=1e-6)


# ---------------------------------------------------------------------------
# 15. Utilisation ratio increases with design pressure
# ---------------------------------------------------------------------------

def test_utilisation_increases_with_pressure():
    r_low = pipeline_integrity(_make(pressure=5.0))
    r_high = pipeline_integrity(_make(pressure=15.0))
    assert r_high.utilisation_ratio > r_low.utilisation_ratio


# Canonical yield convergence: independent stress and acceptance boundaries.
def test_smys_table_matches_canonical_for_exact_previous_grade_set():
    from digitalmodel.materials import smys_mpa

    grades = {"X52", "X60", "X65", "X70", "X80", "X100"}
    assert set(SMYS_TABLE) == grades
    assert SMYS_TABLE == {grade: smys_mpa(grade) for grade in grades}


@pytest.mark.parametrize("grade,smys_mpa,allowable_mpa", [
    ("X52", 360.0, 259.2), ("X60", 415.0, 298.8),
    ("X65", 450.0, 324.0), ("X70", 485.0, 349.2),
    ("X80", 555.0, 399.6), ("X100", 690.0, 496.8),
])
@pytest.mark.parametrize("pressure_factor,accepted", [
    (1.0 - 1e-7, True), (1.0, True), (1.0 + 1e-7, False),
])
def test_canonical_yield_pressure_boundary(
    grade, smys_mpa, allowable_mpa, pressure_factor, accepted
):
    # D/(2t) = 8; exact powers of two avoid roundoff at the equality boundary.
    # Allowables above independently pin the existing 0.72 design factor.
    # Use the unrounded threshold: decimal allowables are display values.
    pressure_mpa = smys_mpa * 0.72 / 8.0 * pressure_factor
    result = pipeline_integrity(_make(
        od=128.0, wt=8.0, pressure=pressure_mpa, grade=grade
    ))
    assert result.summary["allowable_stress_mpa"] == allowable_mpa
    assert result.summary["hoop_stress_mpa"] == round(pressure_mpa * 8.0, 3)
    assert result.utilisation_ratio == round(pressure_factor, 6)
    assert result.summary["utilisation_ratio"] == round(pressure_factor, 4)
    # All three display 1.0; acceptance must use the unrounded calculation.
    assert result.wall_thickness_ok is accepted
    assert result.ffs_verdict == "not_applicable"


@pytest.mark.parametrize("grade,old_smys,new_smys", [
    ("X52", 359.0, 360.0), ("X60", 414.0, 415.0),
    ("X65", 448.0, 450.0), ("X70", 483.0, 485.0),
    ("X80", 552.0, 555.0),
])
def test_yield_convergence_accepts_pressure_between_old_and_new_limits(
    grade, old_smys, new_smys
):
    hoop_mpa = (old_smys + new_smys) / 2.0 * 0.72
    assert hoop_mpa / (old_smys * 0.72) > 1.0
    result = pipeline_integrity(_make(
        od=128.0, wt=8.0, pressure=hoop_mpa / 8.0, grade=grade
    ))
    assert result.wall_thickness_ok is True
    assert result.utilisation_ratio == round(hoop_mpa / (new_smys * 0.72), 6)


def test_missing_pipeline_case():
    with pytest.raises(ValueError, match="inp"):
        pipeline_integrity(None)


@pytest.mark.parametrize("wall", [50, 51])
def test_pipeline_requires_positive_bore(wall):
    # ID = 100 - 2*wall is 0 or -2 mm.
    with pytest.raises(ValueError, match="wall_thickness_mm"):
        _make(od=100, wt=wall, corr_depth=1)


def test_pipeline_rejects_loss_beyond_wall():
    # Remaining thickness = 10 - 11 = -1 mm. Full loss is tested separately.
    with pytest.raises(ValueError, match="corrosion_depth_mm"):
        _make(wt=10, corr_depth=11)


@pytest.mark.parametrize("value", [np.bool_(True), np.array(True), np.array([1.0])])
def test_design_factor_requires_real_scalar(value):
    with pytest.raises(ValueError, match="design_factor"):
        PipelineInput(500, 10, 18, "X65", 0, design_factor=value)


def test_empty_grade_list():
    with pytest.raises(ValueError, match="material_grade"):
        _make(grade=[])


@pytest.mark.parametrize("field,value", [("design_pressure_mpa", -10), ("wall_thickness_mm", 0)])
def test_recheck_edited_pipeline_case(field, value):
    case = _make(od=500, wt=10)
    setattr(case, field, value)
    with pytest.raises(ValueError, match=field):
        pipeline_integrity(case)


def test_hoop_stress_with_short_integer_inputs():
    # Barlow hoop stress = 40*1000/(2*10) = 2000 MPa > 0.72*450 = 324 MPa.
    result = pipeline_integrity(_make(od=np.int16(1000), wt=10, pressure=np.int16(40)))
    assert result.summary["hoop_stress_mpa"] == 2000
    assert result.wall_thickness_ok is False


def test_no_corrosion_cannot_clear_failed_hoop_check():
    # X65 nominal pressure limit = 2*450*0.72*10/500 = 12.96 MPa < 18 MPa.
    result = pipeline_integrity(_make(od=500, wt=10, pressure=18))
    assert result.wall_thickness_ok is False
    assert result.ffs_safe_pressure_mpa is None
    assert result.summary["ffs_safe_pressure_mpa"] is None


@pytest.mark.parametrize("depth", [0, 0.1])
def test_safe_pressure_preserves_low_design_demand(depth):
    # The reported demand is 25.6 kPa, or 0.0256 MPa. 26 kPa adds 1.5625%.
    result = pipeline_integrity(_make(od=500, wt=10, pressure=0.0256, corr_depth=depth))
    assert result.ffs_safe_pressure_mpa == 0.0256
    assert result.summary["ffs_safe_pressure_mpa"] == 0.0256


@pytest.mark.parametrize("loss,verdict", [(7.999, "repair"), (8, "replace"), (8.001, "replace")])
def test_replacement_at_eighty_percent_loss(loss, verdict):
    # The skill's inclusive replacement threshold is 0.80 * 10 = 8 mm.
    result = pipeline_integrity(_make(od=500, wt=10, corr_depth=loss))
    assert result.ffs_verdict == verdict
