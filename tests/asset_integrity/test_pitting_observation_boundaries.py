# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Synthetic data-boundary regressions; no physical-method qualification."""

import io
import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.assessment.ffs_workflow import _to_grid as _yaml_to_grid
from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine
from digitalmodel.asset_integrity.assessment.pitting import (
    assess_pitting,
    assess_pitting_level2_equivalent_lta,
    characterize_pit_field,
    screen_pitting_level1,
)


def _level2(characterization):
    return assess_pitting_level2_equivalent_lta(
        characterization, nominal_od_in=24.0, nominal_wt_in=0.5,
        t_min_in=0.35,
    )


def test_pit_free_summary_retains_observed_wall_instead_of_nominal():
    char = characterize_pit_field(pd.DataFrame([[0.45, 0.46], [0.48, 0.49]]), 0.5)
    assert char.pit_count == 0
    assert char.t_min_pit_in == pytest.approx(0.45)
    assert char.t_avg_pit_in == pytest.approx(0.47)
    assert char.background_median_in == pytest.approx(0.47)
    assert char.max_pit_depth_in == 0.0
    assert char.pitted_region_length_in == 0.0


@pytest.mark.parametrize("grid", [
    pd.DataFrame(), pd.DataFrame([[np.nan]]), pd.DataFrame([[np.inf, -np.inf]]),
])
def test_missing_observations_never_become_nominal_wall(grid):
    char = characterize_pit_field(grid, 0.5)
    assert char.total_valid_cells == 0
    assert char.pit_count == 0
    assert math.isnan(char.t_min_pit_in)
    assert math.isnan(char.t_avg_pit_in)
    assert math.isnan(char.background_median_in)


def test_missing_background_population_has_no_background_median():
    char = characterize_pit_field(pd.DataFrame([[0.3] * 2] * 2), 0.5)
    assert char.pitted_cell_count == char.total_valid_cells == 4
    assert math.isnan(char.background_median_in)


@pytest.mark.parametrize("wall,minimum,fca", [
    (0.5, 0.35, 0.0), (0.46, 0.47, 0.0), (0.46, 0.38, 0.1),
])
def test_no_pit_population_cannot_pass_a_pitting_screen(wall, minimum, fca):
    char = characterize_pit_field(pd.DataFrame([[wall] * 2] * 2), 0.5)
    result = screen_pitting_level1(char, t_min_in=minimum, fca_in=fca)
    assert result["verdict"] == "NOT_EVALUATED"
    assert result["average_criterion_pass"] is None
    assert result["deep_pit_criterion_pass"] is None
    assert math.isnan(result["rt_deepest_pit"])
    assert result["t_avg_pit_in"] == pytest.approx(wall)
    assert "no pit population" in result["basis"].lower()


@pytest.mark.parametrize("wall", [0.46, np.nan])
def test_absent_pits_have_no_strength_ratio_or_folias_factor(wall):
    char = characterize_pit_field(pd.DataFrame([[wall] * 2] * 2), 0.5)
    result = _level2(char)
    assert result["verdict"] == "NOT_EVALUATED"
    assert math.isnan(result["rsf"])
    assert math.isnan(result["rt"])
    assert math.isnan(result["folias_factor"])
    assert result["equivalent_lta"] is None
    assert "no pit population" in result["assessment_basis"].lower()
    if math.isfinite(wall):
        assert result["t_mm_in"] == pytest.approx(wall)
        assert result["t_am_in"] == pytest.approx(wall)
    else:
        assert math.isnan(result["t_mm_in"])
        assert math.isnan(result["t_am_in"])


@pytest.mark.parametrize("fca", [0.0, 0.1])
def test_convenience_api_never_assigns_strength_to_pit_free_wall(fca):
    result = assess_pitting(
        pd.DataFrame([[0.46] * 2] * 2), nominal_od_in=24.0,
        nominal_wt_in=0.5, t_min_in=0.47, fca_in=fca,
    )
    assert result["characterization"].t_min_pit_in == pytest.approx(0.46)
    assert result["level1"]["verdict"] == "NOT_EVALUATED"
    assert result["level2"]["verdict"] == "NOT_EVALUATED"
    assert math.isnan(result["level2"]["rsf"])


@pytest.mark.parametrize("pitch", [1.0, 10.0])
@pytest.mark.parametrize("pitted_rows", [1, 2, 4])
def test_equivalent_lta_preserves_physical_length_for_any_row_count(pitch, pitted_rows):
    rows = [[0.5] * 3] + [[0.3, 0.5, 0.3]] * pitted_rows + [[0.5] * 3]
    grid = pd.DataFrame(rows, index=np.arange(len(rows)) * pitch)
    char = characterize_pit_field(grid, 0.5)
    result = _level2(char)
    assert char.pitted_region_row_count == pitted_rows
    assert result["flaw_length_in"] == pytest.approx(pitted_rows * pitch)
    assert result["equivalent_lta"]["axial_extent_in"] == pytest.approx(pitted_rows * pitch)


def test_explicit_singleton_pitch_controls_extent_and_pit_spacing():
    char = characterize_pit_field(pd.DataFrame([[0.3, 0.5, 0.3]]), 0.5,
                                  row_spacing_in=10.0)
    assert char.row_spacing_in == 10.0
    assert char.pitted_region_length_in == 10.0
    assert char.pit_spacing_min_in == 20.0
    assert char.to_dict()["row_spacing_source"] == "explicit"
    result = _level2(char)
    assert result["flaw_length_in"] == 10.0
    assert result["equivalent_lta"]["row_spacing_source"] == "explicit"


def test_explicit_pitch_takes_precedence_over_grid_labels():
    char = characterize_pit_field(pd.DataFrame([[0.3], [0.3]], index=[0, 1]),
                                  0.5, row_spacing_in=4.0)
    assert char.row_spacing_in == 4.0
    assert char.pitted_region_length_in == 8.0
    assert _level2(char)["flaw_length_in"] == 8.0


def test_convenience_api_preserves_explicit_singleton_pitch():
    result = assess_pitting(
        pd.DataFrame([[0.3, 0.5, 0.3]]), nominal_od_in=24.0,
        nominal_wt_in=0.5, t_min_in=0.35, row_spacing_in=10.0,
    )
    assert result["level2"]["flaw_length_in"] == 10.0
    assert result["characterization"].row_spacing_source == "explicit"


def test_multirow_index_spacing_records_its_source():
    char = characterize_pit_field(pd.DataFrame([[0.3], [0.3]], index=[0, 4]), 0.5)
    assert char.row_spacing_in == 4.0
    assert char.row_spacing_source == "index"


def test_nonuniform_index_cannot_be_presented_as_one_measured_pitch():
    char = characterize_pit_field(
        pd.DataFrame([[0.3, 0.5], [0.5, 0.5], [0.3, 0.5]], index=[0, 1, 100]),
        0.5,
    )
    assert char.row_spacing_source == "assumed_unit_spacing"
    assert "pitting.row_spacing_assumed" in _level2(char)["applicability"].flags


def test_singleton_unit_spacing_is_visible_and_blocks_a_passing_disposition():
    char = characterize_pit_field(pd.DataFrame([[0.3, 0.5, 0.3]]), 0.5)
    assert char.row_spacing_in == 1.0
    assert char.row_spacing_source == "assumed_unit_spacing"
    result = _level2(char)
    assert not result["applicability"].ok
    assert "pitting.row_spacing_assumed" in result["applicability"].flags
    assert result["equivalent_lta"]["row_spacing_source"] == "assumed_unit_spacing"


@pytest.mark.parametrize("index", [["a", "b"], [0, 0], [2, 1], [0, np.inf]])
def test_unusable_index_spacing_remains_an_assumption(index):
    char = characterize_pit_field(pd.DataFrame([[0.3], [0.3]], index=index), 0.5)
    assert char.row_spacing_in == 1.0
    assert char.row_spacing_source == "assumed_unit_spacing"
    assert "pitting.row_spacing_assumed" in _level2(char)["applicability"].flags


@pytest.mark.parametrize("pitch", [0.0, -1.0, np.nan, np.inf, True, "10"])
def test_explicit_pitch_requires_a_positive_finite_number(pitch):
    with pytest.raises(ValueError, match="row_spacing_in"):
        characterize_pit_field(pd.DataFrame([[0.3, 0.5]]), 0.5,
                               row_spacing_in=pitch)


# --- #3851: custom-threshold extent and axial-coordinate provenance ---------
#
# Synthetic grid from the issue: four axial rows whose first column reads
# 0.460 in against a 0.500 in background, nominal wall 0.500 in, OD 24 in.
# A population threshold of 0.95 x nominal (0.475 in) makes the 0.460 in
# column one pit spanning all four rows; the engine's own 0.9 x nominal flaw
# mask (0.450 in) finds no flawed row.  At an explicit 10 in pitch the
# characterized extent is 40 in.

_ISSUE_ROWS = [[0.46, 0.50]] * 4
_OD, _WT, _PITCH = 24.0, 0.50, 10.0


def _issue_level2(t_min_in, *, threshold=0.95, rows=_ISSUE_ROWS):
    char = characterize_pit_field(pd.DataFrame(rows), _WT,
                                  pit_threshold_fraction=threshold,
                                  row_spacing_in=_PITCH)
    return char, assess_pitting_level2_equivalent_lta(
        char, nominal_od_in=_OD, nominal_wt_in=_WT, t_min_in=t_min_in)


def _closed_form_lml(length_in, t_mm_in, t_c_in):
    """The engine's documented equations, evaluated independently here.

    lambda = 1.285 L / sqrt(D t_c), D = OD - 2 t_c; M_t = sqrt(1 + 0.48 lambda^2)
    for 0.354 < lambda <= 20; R_t = t_mm / t_c; RSF = R_t / (1 - (1 - R_t) / M_t).
    """
    lam = 1.285 * length_in / math.sqrt((_OD - 2.0 * t_c_in) * t_c_in)
    assert 0.354 < lam <= 20.0
    mt = math.sqrt(1.0 + 0.48 * lam ** 2)
    rt = t_mm_in / t_c_in
    return lam, mt, rt / (1.0 - (1.0 - rt) / mt)


def test_custom_threshold_extent_reaches_the_engine_unchanged():
    char, result = _issue_level2(0.47)
    assert char.pit_count == 1
    assert char.pitted_region_length_in == pytest.approx(40.0)
    assert result["equivalent_lta"]["axial_extent_in"] == pytest.approx(40.0)
    assert result["flaw_length_in"] == pytest.approx(40.0)
    # Required wall above the observed pit wall: Rt < 1, so the extent
    # changes the RSF and the test cannot pass through the Rt = 1 cap.
    assert result["rt"] < 1.0
    lam, mt, rsf = _closed_form_lml(40.0, 0.46, 0.47)
    assert result["lambda"] == pytest.approx(lam, rel=1e-12)
    assert result["folias_factor"] == pytest.approx(mt, rel=1e-12)
    assert result["rsf"] == pytest.approx(rsf, rel=1e-12)
    # Main before #3851 used one 10 in pitch here; that RSF is larger.
    assert result["rsf"] < _closed_form_lml(10.0, 0.46, 0.47)[2] - 1e-3


def test_custom_threshold_extent_matches_an_engine_that_detects_the_rows():
    """Second route: a nominal wall whose 0.9 mask detects all four rows.

    The nominal wall enters the LML RSF only through the flaw mask, so the
    engine's own extent detection gives an independent 40 in comparator.
    """
    _, result = _issue_level2(0.47)
    direct = Level2Engine("LML", _OD, 0.52, 0.47).evaluate(
        pd.DataFrame([[0.46]] * 4, index=np.arange(4) * _PITCH))
    assert direct["flaw_length_in"] == pytest.approx(40.0)
    assert result["rsf"] == pytest.approx(direct["rsf"], rel=1e-12)
    assert result["folias_factor"] == pytest.approx(direct["folias_factor"], rel=1e-12)


def test_capped_ratio_control_keeps_the_extent_without_changing_rsf():
    char, result = _issue_level2(0.40)
    assert result["flaw_length_in"] == pytest.approx(40.0)
    assert result["rt"] == 1.0
    assert result["rsf"] == 1.0


def test_default_threshold_control_is_unchanged_by_the_extent_override():
    rows = [[0.44, 0.50]] * 4  # below 0.9 x nominal: both masks agree
    char, result = _issue_level2(0.47, threshold=0.90, rows=rows)
    engine = Level2Engine("LML", _OD, _WT, 0.47, row_spacing_in=_PITCH).evaluate(
        pd.DataFrame([[char.t_avg_pit_in]] * 4))
    assert char.pitted_region_length_in == pytest.approx(40.0)
    assert engine["flaw_length_in"] == pytest.approx(40.0)
    assert result["rsf"] == pytest.approx(engine["rsf"], rel=1e-12)


@pytest.mark.parametrize("length", [0.0, -1.0, np.nan, np.inf, True, "40"])
def test_engine_flaw_length_override_requires_a_positive_finite_number(length):
    with pytest.raises(ValueError, match="flaw_length_in"):
        Level2Engine("LML", _OD, _WT, 0.47, flaw_length_in=length)


def test_engine_flaw_length_override_suppresses_singleton_spacing_flag():
    result = Level2Engine("LML", _OD, _WT, 0.47, flaw_length_in=12.0).evaluate(
        pd.DataFrame([[0.40]]))
    assert result["flaw_length_in"] == 12.0
    assert "ffs.row_spacing_assumed" not in result["applicability"].flags


def _csv(text, **kwargs):
    return GridParser.from_csv(io.StringIO(text), **kwargs)


_PIT_ROWS = [[0.30, 0.50]] * 4
_PIT_CSV = "".join("0.30,0.50\n" for _ in range(4))


@pytest.mark.parametrize("grid,expected_pitch,expected_source", [
    pytest.param(pd.DataFrame(_PIT_ROWS), 1.0, "assumed_unit_spacing",
                 id="dataframe-default-range-index"),
    pytest.param(pd.DataFrame(_PIT_ROWS, index=pd.RangeIndex(0, 4, 1)), 1.0,
                 "assumed_unit_spacing", id="dataframe-explicit-unit-range-index"),
    pytest.param(pd.DataFrame(_PIT_ROWS, index=pd.RangeIndex(0, 40, 10)), 10.0,
                 "index", id="dataframe-range-index-step-10"),
    pytest.param(pd.DataFrame(_PIT_ROWS, index=np.arange(4) * 2.5), 2.5,
                 "index", id="dataframe-numeric-index"),
    pytest.param(GridParser.from_numpy(np.array(_PIT_ROWS)), 1.0,
                 "assumed_unit_spacing", id="from-numpy"),
    pytest.param(_csv(_PIT_CSV), 1.0, "assumed_unit_spacing",
                 id="from-csv-without-index-column"),
    pytest.param(_csv("".join(f"{i},0.30,0.50\n" for i in range(4)), index_col=0),
                 1.0, "index", id="from-csv-index-column-0-1-2-3"),
    pytest.param(_csv("".join(f"{5 * i},0.30,0.50\n" for i in range(4)), index_col=0),
                 5.0, "index", id="from-csv-index-column-step-5"),
    pytest.param(GridParser.from_numpy(_yaml_to_grid(_PIT_ROWS)), 1.0,
                 "assumed_unit_spacing", id="yaml-list"),
])
def test_axial_spacing_source_for_each_input_route(grid, expected_pitch, expected_source):
    char = characterize_pit_field(grid, 0.5)
    assert char.row_spacing_in == expected_pitch
    assert char.row_spacing_source == expected_source
    flagged = "pitting.row_spacing_assumed" in _level2(char)["applicability"].flags
    assert flagged is (expected_source == "assumed_unit_spacing")


@pytest.mark.parametrize("grid", [
    pd.DataFrame(_PIT_ROWS), GridParser.from_numpy(np.array(_PIT_ROWS)), _csv(_PIT_CSV),
])
def test_explicit_pitch_overrides_generated_labels(grid):
    char = characterize_pit_field(grid, 0.5, row_spacing_in=3.0)
    assert (char.row_spacing_in, char.row_spacing_source) == (3.0, "explicit")
    assert char.pitted_region_length_in == pytest.approx(12.0)


def test_generated_label_marker_survives_copy_and_renormalisation():
    generated = GridParser.from_numpy(np.array(_PIT_ROWS))
    for grid in (generated.copy(), GridParser.from_dataframe(generated),
                 GridParser.from_dataframe(generated, input_units="mm") * 25.4):
        assert GridParser.axial_coordinate_origin(grid) == "generated"
        assert characterize_pit_field(grid, 0.5).row_spacing_source == (
            "assumed_unit_spacing")


def test_coordinator_escalates_pitting_grid_without_physical_pitch():
    from digitalmodel.asset_integrity.assessment.ffs_coordinator import (
        FFSComponent, assess_component,
    )
    component = FFSComponent(
        component_id="synthetic-3851", design_code="B31.8", nominal_od_in=_OD,
        nominal_wt_in=_WT, design_pressure_psi=500.0, smys_psi=52_000.0,
    )
    grid = np.array(_PIT_ROWS)
    unpitched = assess_component(component, grid, force_type="PITTING")
    assert "pitting.row_spacing_assumed" in unpitched.applicability.flags
    assert unpitched.verdict == "ESCALATE"
    pitched = assess_component(component, grid, force_type="PITTING",
                               row_spacing_in=_PITCH)
    assert "pitting.row_spacing_assumed" not in pitched.applicability.flags
    assert pitched.level2["flaw_length_in"] == pytest.approx(4 * _PITCH)
