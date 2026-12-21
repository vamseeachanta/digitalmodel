# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Multi-row local metal loss without a physical axial pitch (#3851, later slice).

A grid from a NumPy array, a YAML list or a CSV without an index column has
row labels the parser generated.  Those labels are counts, not axial
coordinates, so the Part 5 flaw length ``L_a`` built from them is not
established.  Before this slice, a multi-row grid of that kind received a
1 in pitch with no flag and an ACCEPT verdict could rest on it; only the
single-row case was flagged.
"""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.assessment.ffs_coordinator import (
    FFSComponent,
    assess_component,
)
from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine

# 16 in OD, 0.500 in nominal, B31.8 at 1000 psi and SMYS 52 ksi:
# t_min = 1000*16/(2*52000*0.72) = 0.213675214 in (ASME B31.8 §841.1.1).
# One column of 0.44 in local loss (below 0.9*0.5 = 0.45 in, so flawed) on a
# 0.50 in remote wall: the governing basis is t_rd, Rt = 0.88.  On three
# rows, a 1 in pitch gives L_a = 3 in and RSF above RSFa = 0.9 (ACCEPT); a
# 10 in pitch gives L_a = 30 in and RSF below 0.9 (FAIL_LEVEL_2).  The
# assumed pitch therefore decides the verdict, which is why it is flagged.
_COMPONENT = FFSComponent("PIPE", "B31.8", 16.0, 0.5, 1000.0, smys_psi=52000)


def _grid(rows: int = 3) -> np.ndarray:
    grid = np.full((rows, 3), 0.5)
    grid[:, 1] = 0.44
    return grid


@pytest.mark.parametrize("rows", [2, 3, 6])
def test_multi_row_numpy_lml_without_pitch_is_flagged(rows):
    result = assess_component(_COMPONENT, _grid(rows), force_type="LML")
    assert "ffs.row_spacing_assumed" in result.applicability.flags
    assert result.level2["verdict"] == "NOT_EVALUATED"
    assert result.level2["numeric_verdict"] == "ACCEPT"
    assert result.verdict == "ESCALATE"
    assert result.decision["rerated_mawp_psi"] is None


def test_multi_row_csv_without_index_column_is_flagged(tmp_path):
    path = tmp_path / "grid.csv"
    pd.DataFrame(_grid(3)).to_csv(path, index=False, header=False)
    result = assess_component(_COMPONENT, str(path), force_type="LML")
    assert "ffs.row_spacing_assumed" in result.applicability.flags
    assert result.verdict == "ESCALATE"


def test_yaml_list_lml_without_pitch_is_flagged_by_the_workflow():
    from digitalmodel.asset_integrity.assessment.ffs_workflow import FFSWorkflow

    result = FFSWorkflow().router({
        "basename": "ffs", "ffs_assessment": {
            "component": {
                "component_id": "PIPE", "design_code": "B31.8",
                "nominal_od_in": 16.0, "nominal_wt_in": 0.5,
                "design_pressure_psi": 1000.0, "smys_psi": 52000,
            },
            "grid": _grid(3).tolist(), "force_type": "LML",
        },
    })["ffs"]
    assert result["verdict"] == "ESCALATE"
    assert "ffs.row_spacing_assumed" in result["applicability"]["flags"]


@pytest.mark.parametrize("rows", [2, 3])
def test_explicit_pitch_clears_the_flag_and_keeps_the_numbers(rows):
    result = assess_component(
        _COMPONENT, _grid(rows), force_type="LML", row_spacing_in=10.0)
    assert "ffs.row_spacing_assumed" not in result.applicability.flags
    assert result.level2["flaw_length_in"] == pytest.approx(rows * 10.0)


def test_assumed_pitch_would_have_accepted_a_grid_that_fails_at_real_pitch():
    assumed = assess_component(_COMPONENT, _grid(3), force_type="LML")
    real = assess_component(_COMPONENT, _grid(3), force_type="LML", row_spacing_in=10.0)
    unit = assess_component(_COMPONENT, _grid(3), force_type="LML", row_spacing_in=1.0)
    assert assumed.level2["numeric_verdict"] == "ACCEPT"
    assert assumed.verdict == "ESCALATE"
    assert unit.level2["verdict"] == "ACCEPT"
    assert unit.rsf == pytest.approx(assumed.rsf)
    assert real.level2["verdict"] == "FAIL_LEVEL_2"


def test_supplied_coordinate_column_establishes_pitch(tmp_path):
    path = tmp_path / "grid.csv"
    frame = pd.DataFrame(_grid(3), index=[0.0, 12.0, 24.0])
    frame.to_csv(path, header=False)
    df = GridParser.from_csv(str(path), index_col=0)
    result = assess_component(_COMPONENT, df, force_type="LML")
    assert "ffs.row_spacing_assumed" not in result.applicability.flags
    assert result.level2["flaw_length_in"] == pytest.approx(36.0)
    assert result.level2["verdict"] == "FAIL_LEVEL_2"


def test_caller_dataframe_with_physical_index_establishes_pitch():
    frame = pd.DataFrame(_grid(3), index=[100.0, 105.0, 110.0])
    result = assess_component(_COMPONENT, frame, force_type="LML")
    assert "ffs.row_spacing_assumed" not in result.applicability.flags
    assert result.level2["flaw_length_in"] == pytest.approx(15.0)


def test_engine_flags_generated_labels_directly():
    df = GridParser.from_numpy(_grid(3))
    result = Level2Engine("LML", 16.0, 0.5, 0.213675214).evaluate(df)
    assert "ffs.row_spacing_assumed" in result["applicability"].flags
    assert result["verdict"] == "NOT_EVALUATED"
    # The 1 in reference pitch is kept for reference, never as a measurement.
    assert result["flaw_length_in"] == pytest.approx(3.0)


def test_tied_basis_does_not_hide_a_length_dependent_rsf():
    # Codex review on #5564: 48 in OD, 1.000 in nominal, t_min 0.500 in, one
    # 0.800 in centre cell.  With the assumed 1 in pitch M_t = 1, so both t_c
    # bases give RSF = 1 and the tie selects t_min (Rt = 1), while the
    # t_rd basis has Rt = 0.8.  A 10 in pitch gives FAIL_LEVEL_2.
    grid = np.full((3, 3), 1.0)
    grid[1, 1] = 0.8
    assumed = Level2Engine("LML", 48.0, 1.0, 0.5).evaluate(GridParser.from_numpy(grid))
    real = Level2Engine("LML", 48.0, 1.0, 0.5, row_spacing_in=10.0).evaluate(
        GridParser.from_numpy(grid))
    assert real["verdict"] == "FAIL_LEVEL_2"
    assert "ffs.row_spacing_assumed" in assumed["applicability"].flags
    assert assumed["verdict"] == "NOT_EVALUATED"


def test_length_independent_rsf_on_every_basis_reports_without_flag():
    # Sound 0.50 in wall above t_min on both bases: Rt = 1 on each, so the
    # RSF is 1.0 for any length; the source is reported, not flagged.
    result = Level2Engine("LML", 16.0, 0.5, 0.213675214).evaluate(
        GridParser.from_numpy(np.full((3, 3), 0.5)))
    assert "ffs.row_spacing_assumed" not in result["applicability"].flags
    assert result["row_spacing_source"] == "assumed_unit_spacing"
