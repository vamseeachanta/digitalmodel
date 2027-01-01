"""Synthetic hand checks for field actions and pit population boundaries."""

from collections import deque
from dataclasses import replace

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.assessment import (
    Level1Screener, Level2Engine, MeasurementSufficiency, pitting,
)
from digitalmodel.asset_integrity.assessment.screening_report import numeric_grid

GEOMETRY = dict(nominal_od_in=12.0, nominal_wt_in=0.5, t_min_in=0.3)


def field(grid, route="GML", *, rsf=1.0, rsfa=0.9, level2=None, required=0.3):
    wall = float(np.nanmin(numeric_grid(grid)))
    return MeasurementSufficiency().evaluate(
        grid, nominal_wt_in=0.5, assessment_type=route,
        level1_result=dict(verdict="ACCEPT", t_min_in=required, t_mm_in=wall,
                           margin_in=wall - required),
        level2_result=level2 or dict(rsf=rsf, rsf_a=rsfa),
    )


def test_tied_minimum_requires_coverage_at_the_boundary():
    grid = pd.DataFrame(np.full((5, 5), 0.5))
    grid.iat[1, 1] = grid.iat[4, 3] = 0.4
    result = field(grid)
    # Two minima below 0.9 * 0.500 = 0.450 in, one on the last row.
    assert result.status == "TAKE_MORE"
    assert result.metrics["min_location"] == (4, 3)
    assert [a.action for a in result.actions] == ["extend_coverage"]


def test_roundoff_at_required_wall_still_requires_three_readings():
    grid = pd.DataFrame(np.full((5, 5), 0.47))
    result = field(grid, required=np.nextafter(0.47, 1.0))
    # The accepted equality has zero practical margin against 0.020 in UT error.
    assert result.status == "TAKE_MORE"
    assert [(a.action, a.count) for a in result.actions] == [("remeasure_min_cell", 3)]


@pytest.mark.parametrize("route", ["LMM", "", None])
def test_unknown_route_cannot_skip_profile_check(route):
    grid = pd.DataFrame(np.full((5, 5), 0.5))
    grid.iat[1, 1] = 0.4
    assert field(grid, "LML").actions[0].count == 5 - 1
    with pytest.raises(ValueError, match="assessment_type"):
        field(grid, route)


@pytest.mark.parametrize("rsf,rsfa", [(1.2, 0.9), (-0.2, 0.9), (1.0, 1.1)])
def test_strength_factors_outside_engine_domain(rsf, rsfa):
    with pytest.raises(ValueError, match="rsf"):
        field(pd.DataFrame(np.full((5, 5), 0.5)), rsf=rsf, rsfa=rsfa)


def test_reference_only_rsf_cannot_establish_sufficiency():
    grid = pd.DataFrame(np.full((5, 5), 0.5))
    grid.iat[1, 1], grid.iat[1, 3] = 0.4, 0.41
    levels = pitting.assess_pitting(grid, **GEOMETRY, row_spacing_in=1.0)
    # Mean 0.405 > 0.300 in gives capped Rt = RSF = 1, but depths differ.
    assert levels["level2"]["rsf"] == 1.0
    assert levels["level2"]["verdict"] == "NOT_EVALUATED"
    assert field(grid, "PITTING", level2=levels["level2"]).status == "ESCALATE"


@pytest.mark.parametrize("bad", [True, "0.47"])
def test_flags_and_text_do_not_count_as_twenty_measurements(bad):
    with pytest.raises(ValueError, match="grid"):
        field(pd.DataFrame([[bad] * 5] * 4))


@pytest.mark.parametrize("bad", [True, "0.50", np.inf, -np.inf])
def test_invalid_background_cannot_support_pit_assessment(bad):
    with pytest.raises(ValueError, match="grid"):
        pitting.assess_pitting(pd.DataFrame([[0.4, bad]]), **GEOMETRY, row_spacing_in=1.0)


def test_mixed_workflow_grid_cannot_use_true_as_one_inch_of_background():
    block = dict(GEOMETRY, nominal_wt_in=1.0, row_spacing_in=1.0, grid=[[0.4, True]])
    with pytest.raises(ValueError, match="grid"):
        pitting.router(dict(basename="test", pitting_assessment=block))


@pytest.mark.parametrize("key,bad", [
    ("nominal_wt_in", 0), ("nominal_wt_in", np.nan), ("nominal_wt_in", True),
    ("pit_threshold_fraction", 0), ("pit_threshold_fraction", np.nan),
    ("pit_threshold_fraction", 1.2), ("pit_threshold_fraction", True),
    ("pit_threshold_fraction", None), ("pit_threshold_fraction", "0.9"),
])
def test_invalid_population_inputs_cannot_set_the_pit_count(key, bad):
    inputs = {"nominal_wt_in": 0.5, key: bad}
    with pytest.raises((TypeError, ValueError), match=key):
        pitting.characterize_pit_field(pd.DataFrame([[0.4, 0.5]]), **inputs)


@pytest.mark.parametrize("bad", [0, False, -0.1, np.nan, 1.1, None, "0.2"])
def test_direct_level2_requires_a_valid_ligament_floor(bad):
    char = pitting.characterize_pit_field(pd.DataFrame([[0.09, 0.5]]), 0.5, row_spacing_in=0.1)
    # 0.090 / 0.500 = 0.18, below the default floor of 0.20.
    assert pitting.assess_pitting_level2_equivalent_lta(char, **GEOMETRY)["verdict"] == "NOT_EVALUATED"
    with pytest.raises((TypeError, ValueError), match="rt_min"):
        pitting.assess_pitting_level2_equivalent_lta(char, **GEOMETRY, rt_min=bad)


def test_level2_requires_the_characterized_nominal_wall():
    char = pitting.characterize_pit_field(pd.DataFrame([[0.15, 0.5]]), 0.5, row_spacing_in=0.1)
    # 0.150 / 0.500 = 0.30 passes the floor, 0.150 / 1.000 = 0.15 fails.
    with pytest.raises(ValueError, match="nominal_wt_in"):
        pitting.assess_pitting_level2_equivalent_lta(
            char, nominal_od_in=12.0, nominal_wt_in=1.0, t_min_in=0.3,
        )


def test_exactly_ten_percent_loss_is_not_a_pit():
    # 0.90 * 0.270 = 0.243 in exactly. Only 0.242 in is below the threshold.
    grid = pd.DataFrame([[0.243, 0.27, 0.242]])
    char = pitting.characterize_pit_field(grid, 0.27)
    assert char.pit_count == 1
    assert char.t_avg_pit_in == pytest.approx(0.242)
    block = dict(GEOMETRY, nominal_wt_in=0.27, t_min_in=0.2, row_spacing_in=1.0,
                 grid=[[0.243, 0.27]])
    result = pitting.router(dict(basename="test", pitting_assessment=block))["test"]
    assert result["decision"]["verdict"] == "ESCALATE"


def test_ten_percent_boundary_is_consistent_in_grid_and_background():
    grid = pd.DataFrame(np.full((5, 5), 0.27))
    grid.iat[0, 0] = 0.243
    result = MeasurementSufficiency().evaluate(
        grid, nominal_wt_in=0.27, assessment_type="LML",
        level1_result=dict(verdict="ACCEPT", t_min_in=0.2, margin_in=0.043),
        level2_result=dict(rsf=1.0, rsf_a=0.9),
    )
    assert result.metrics["profile_cells"] == 0
    block = dict(GEOMETRY, nominal_wt_in=0.27, t_min_in=0.2, row_spacing_in=1.0,
                 grid=[[0.243, 0.242]])
    screen = pitting.router(dict(basename="test", pitting_assessment=block))["test"]
    assert screen["decision"]["verdict"] == "ACCEPT"


def test_negative_wall_cannot_be_reported_as_a_120_percent_pit():
    # (0.500 - (-0.100)) / 0.500 = 1.2 exceeds a through-wall pit.
    with pytest.raises(ValueError, match="grid"):
        pitting.characterize_pit_field(pd.DataFrame([[-0.1, 0.5]]), 0.5)


def test_negative_infinity_is_not_measured_severe_loss():
    result = field(pd.DataFrame(np.full((5, 5), 0.5)), rsf=-np.inf)
    assert result.status == "ESCALATE"
    assert result.confidence == "low"


def test_masked_cells_cannot_supply_background():
    # The only background reading is hidden. There is one measured pit wall.
    block = dict(GEOMETRY, row_spacing_in=1.0,
                 grid=np.ma.array([[0.4, 0.5]], mask=[[False, True]]))
    with pytest.raises(ValueError, match="grid"):
        pitting.router(dict(basename="test", pitting_assessment=block))


@pytest.mark.parametrize("extra", [{}, {"grid": [[0.4, pd.NA]]}])
def test_workflow_requires_a_complete_grid(extra):
    block = dict(GEOMETRY, row_spacing_in=1.0, **extra)
    with pytest.raises(ValueError, match="grid"):
        pitting.router(dict(basename="test", pitting_assessment=block))


@pytest.mark.parametrize("grid", [None, [], np.array([[0.4, 0.5]])])
def test_pit_characterization_requires_a_dataframe(grid):
    with pytest.raises(ValueError, match="grid"):
        pitting.characterize_pit_field(grid, 0.5)


@pytest.mark.parametrize("index", [[False, True], [False, 1]])
def test_boolean_labels_cannot_establish_axial_inches(index):
    grid = pd.DataFrame([[0.4, 0.5]] * 2, index=index)
    result = pitting.assess_pitting(grid, **GEOMETRY)
    assert result["characterization"].row_spacing_source == "assumed_unit_spacing"
    assert result["level2"]["verdict"] == "NOT_EVALUATED"


@pytest.mark.parametrize("change", [
    dict(t_min_pit_in=True), dict(t_avg_pit_in=True), dict(t_min_pit_in=None),
    dict(t_avg_pit_in=0.2),  # a mean below the 0.400 in minimum is impossible
    dict(t_min_pit_in=0.46, t_avg_pit_in=0.46),  # above the 0.450 in pit cutoff
])
@pytest.mark.parametrize("level", [1, 2])
def test_pit_strength_requires_ordered_numeric_walls(change, level):
    char = pitting.characterize_pit_field(pd.DataFrame([[0.4, 0.5]]), 0.5, row_spacing_in=1.0)
    with pytest.raises((TypeError, ValueError), match="pit_in"):
        if level == 1:
            pitting.screen_pitting_level1(replace(char, **change), t_min_in=0.3)
        else:
            pitting.assess_pitting_level2_equivalent_lta(replace(char, **change), **GEOMETRY)


@pytest.mark.parametrize("change", [
    dict(pitted_region_length_in=0.1), dict(pitted_region_row_count=0),
    dict(pitted_region_row_count=True), dict(pitted_region_row_count=1.5),
    dict(pitted_region_row_count=None),
])
def test_pit_extent_must_match_rows_times_pitch(change):
    char = pitting.characterize_pit_field(pd.DataFrame([[0.2, 0.5]] * 2), 0.5, row_spacing_in=5.0)
    # L = 2 x 5 = 10 in. M = sqrt(1 + 0.48 (1.285 L)^2 / (11.4 x 0.300)).
    # Rt = 2/3. RSF = Rt / (1 - (1 - Rt) / M).
    control = pitting.assess_pitting_level2_equivalent_lta(char, **GEOMETRY)
    assert control["rsf"] == pytest.approx(0.715149927)
    with pytest.raises(ValueError, match="pitted_region"):
        pitting.assess_pitting_level2_equivalent_lta(replace(char, **change), **GEOMETRY)


def _evaluate_field(grid, first, second):
    return MeasurementSufficiency().evaluate(
        grid, nominal_wt_in=0.5, assessment_type="GML",
        level1_result=first, level2_result=second,
    )


def test_masked_reading_cannot_complete_the_sample():
    grid = np.ma.array(np.full((3, 5), 0.5))
    grid[0, 0] = np.ma.masked  # 15 - 1 = 14, below the minimum of 15
    with pytest.raises(ValueError, match="grid"):
        _evaluate_field(grid, dict(verdict="ACCEPT", margin_in=0.2), dict(rsf=1.0, rsf_a=0.9))


@pytest.mark.parametrize("first,second", [(None, dict(rsf=1.0, rsf_a=0.9)), ({}, None)])
def test_missing_assessment_records_are_rejected(first, second):
    with pytest.raises(ValueError, match="level[12]_result"):
        _evaluate_field(pd.DataFrame(np.full((5, 5), 0.5)), first, second)


@pytest.mark.parametrize("change", [
    dict(t_min_in=True), dict(t_min_in=np.nan), dict(t_min_in="0.3"),
    dict(t_min_in=-0.1), dict(t_mm_in=None), dict(t_mm_in=0),
    dict(t_mm_in=0.29),  # 0.290 - 0.300 = -0.010 in, contradicts ACCEPT
    dict(t_measured_min_in=0.4),  # gross minimum is 0.500 in
    dict(t_min_in=0.49),  # 0.500 - 0.490 = 0.010 in, below UT tolerance
])
def test_accepted_wall_must_support_reported_margin(change):
    first = dict(verdict="ACCEPT", t_mm_in=0.5, t_min_in=0.3, margin_in=0.2)
    with pytest.raises(ValueError, match="t_min_in|t_mm_in|t_measured_min_in|margin_in"):
        _evaluate_field(pd.DataFrame(np.full((5, 5), 0.5)), first | change, dict(rsf=1.0, rsf_a=0.9))


@pytest.mark.parametrize("verdict", [
    "FAIL_LEVEL_2", "not evaluated", None, True, np.ma.masked, pd.NA,
])
def test_explicit_nonpass_cannot_authorize_demobilisation(verdict):
    grid = pd.DataFrame(np.full((5, 5), 0.5))
    result = field(grid, level2=dict(rsf=1.0, rsf_a=0.9, verdict=verdict))
    assert result.status == "ESCALATE"


@pytest.mark.parametrize("container", [list, tuple, deque])
def test_masked_row_cannot_supply_the_only_background_reading(container):
    grid = container(np.ma.array([[0.4, 0.5]], mask=[[False, True]]))
    block = dict(GEOMETRY, row_spacing_in=1.0, grid=grid)
    with pytest.raises(ValueError, match="grid"):
        pitting.router(dict(basename="test", pitting_assessment=block))


@pytest.mark.parametrize("position", [(0, 0), (1, 2), (2, 4)])
def test_masked_row_cannot_complete_fifteen_readings(position):
    grid = np.ma.array(np.full((3, 5), 0.5))
    grid[position] = np.ma.masked
    with pytest.raises(ValueError, match="grid"):
        _evaluate_field(list(grid), dict(verdict="ACCEPT", t_min_in=0.3, margin_in=0.2),
                        dict(rsf=1.0, rsf_a=0.9, t_mm_in=0.5))


@pytest.mark.parametrize("wall,required,reported", [
    (0.5, 0.49, {}),  # 0.500 - 0.490 = 0.010 in
    (0.305, 0.3, {"t_mm_in": 0.5}),  # 0.305 - 0.300 = 0.005 in
])
def test_stale_level1_margin_cannot_clear_the_measured_grid(wall, required, reported):
    grid = np.full((5, 5), 0.5)
    grid[2, 2] = wall
    first = dict(verdict="ACCEPT", t_min_in=required, margin_in=0.2, **reported)
    second = dict(verdict="ACCEPT", rsf=1.0, rsf_a=0.9, t_mm_in=wall)
    with pytest.raises(ValueError, match="margin_in|t_mm_in"):
        _evaluate_field(grid, first, second)

    corrected = dict(first, t_mm_in=wall, margin_in=wall - required)
    result = _evaluate_field(grid, corrected, second)
    assert result.status == "TAKE_MORE"
    assert [(a.action, a.count) for a in result.actions] == [("remeasure_min_cell", 3)]


@pytest.mark.parametrize("missing", [np.nan, pd.NA])
def test_level1_margin_uses_net_wall_and_ignores_unmeasured_column(missing):
    grid = pd.DataFrame(np.full((5, 5), 0.5))
    grid[0] = missing
    grid.iat[2, 2] = 0.48
    first = dict(verdict="ACCEPT", fca_in=0.02, t_min_in=0.45, margin_in=0.03)
    second = dict(rsf=np.int32(1), rsf_a=0.9, t_mm_in=0.46)
    # Gross margin 0.030 in misses the allowance. Net 0.480 - 0.020 - 0.450 = 0.010 in.
    with pytest.raises(ValueError, match="margin_in"):
        _evaluate_field(grid, first, second)
    result = _evaluate_field(grid, dict(first, t_mm_in=0.46, margin_in=0.01), second)
    assert result.metrics["n_readings"] == 5 * 4
    assert result.metrics["min_location"] == (2, 2)
    assert [(a.action, a.count) for a in result.actions] == [("remeasure_min_cell", 3)]


@pytest.mark.parametrize("bad", [
    True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(0, "ns"),
    np.datetime64("2026-01-01"), 0j, "0.02 in", -0.01,
])
def test_invalid_level1_allowance_cannot_support_clearance(bad):
    first = dict(verdict="ACCEPT", t_min_in=0.3, margin_in=0.2, fca_in=bad)
    with pytest.raises(ValueError, match="fca_in"):
        _evaluate_field(np.full((5, 5), 0.5), first, dict(rsf=1.0, rsf_a=0.9))


def test_accepted_margin_requires_the_wall_requirement():
    with pytest.raises(ValueError, match="t_min_in"):
        _evaluate_field(np.full((5, 5), 0.5), dict(verdict="ACCEPT", margin_in=0.2),
                        dict(rsf=1.0, rsf_a=0.9))


@pytest.mark.parametrize("key", ["nominal_wt_in", "rsf", "rsf_a", "t_mm_in"])
def test_duration_is_not_a_wall_or_strength_factor(key):
    inputs = dict(nominal_wt_in=1, assessment_type="GML",
                  level1_result=dict(verdict="ACCEPT", t_min_in=0.8, margin_in=0.2),
                  level2_result=dict(rsf=1, rsf_a=1, t_mm_in=1))
    target = inputs if key == "nominal_wt_in" else inputs["level2_result"]
    target[key] = np.timedelta64(1, "ns")  # casts to 1.0
    with pytest.raises(ValueError, match=key):
        MeasurementSufficiency().evaluate(np.ones((3, 5), dtype=np.int32), **inputs)


@pytest.mark.parametrize("dtype", ["datetime64[ns]", "timedelta64[ns]"])
def test_time_rows_do_not_become_tick_counts(dtype):
    grid = list(np.ones((3, 5), dtype=dtype))
    with pytest.raises(ValueError, match="grid"):
        _evaluate_field(grid, dict(verdict="ACCEPT", t_min_in=0.8, margin_in=0.2),
                        dict(rsf=1, rsf_a=1))


# --- Round 3: pit means the population cannot produce ----------------------

def _one_pit():
    return pitting.characterize_pit_field(
        pd.DataFrame([[0.2, 0.5]]), 0.5, row_spacing_in=5.0
    )


@pytest.mark.parametrize("screen", ["level1", "level2"])
def test_single_pitted_cell_mean_must_equal_its_reading(screen):
    stale = replace(_one_pit(), t_avg_pit_in=0.4)
    # One pitted cell reads 0.200 in, so its mean is 0.200 in, not 0.400 in.
    with pytest.raises(ValueError, match="cannot be the mean"):
        if screen == "level1":
            pitting.screen_pitting_level1(stale, t_min_in=0.3)
        else:
            pitting.assess_pitting_level2_equivalent_lta(stale, **GEOMETRY)


def test_two_cell_mean_is_bounded_by_the_pit_threshold():
    # Without per-pit records: readings lie in [0.200, 0.450) in, so the mean
    # of two lies below (0.200 + 0.450) / 2 = 0.325 in.
    bare = replace(_one_pit(), pitted_cell_count=2, pits=[])
    with pytest.raises(ValueError, match="cannot be the mean"):
        pitting.screen_pitting_level1(replace(bare, t_avg_pit_in=0.4), t_min_in=0.3)
    with pytest.raises(ValueError, match="cannot be the mean"):
        pitting.screen_pitting_level1(replace(bare, t_avg_pit_in=0.325), t_min_in=0.3)
    # 0.320 in is the real mean of 0.200 and 0.440 in; it meets 0.300 in.
    real = pitting.characterize_pit_field(
        pd.DataFrame([[0.2, 0.44, 0.5]]), 0.5, row_spacing_in=5.0
    )
    assert real.pitted_cell_count == 2
    assert real.t_avg_pit_in == pytest.approx(0.32)
    assert pitting.screen_pitting_level1(real, t_min_in=0.3)["verdict"] == "ACCEPT"
    with pytest.raises(ValueError, match="cannot be the mean"):
        pitting.screen_pitting_level1(replace(real, t_avg_pit_in=0.4), t_min_in=0.3)


def test_pit_records_fix_the_mean_when_every_cell_is_a_pit_minimum():
    c = pitting.characterize_pit_field(
        pd.DataFrame([[0.2, 0.5, 0.4]]), 0.5, row_spacing_in=5.0
    )
    # Two single-cell pits: the mean is (0.200 + 0.400) / 2 = 0.300 in exactly.
    assert (c.pit_count, c.pitted_cell_count) == (2, 2)
    assert pitting.screen_pitting_level1(c, t_min_in=0.3)["verdict"] == "ACCEPT"
    with pytest.raises(ValueError, match="cannot be the mean"):
        pitting.screen_pitting_level1(replace(c, t_avg_pit_in=0.31), t_min_in=0.3)
    with pytest.raises(ValueError, match="deepest pit record"):
        pitting.screen_pitting_level1(replace(c, t_min_pit_in=0.25), t_min_in=0.2)


@pytest.mark.parametrize("bad", [
    1.5, 0, np.nan, None, True, np.timedelta64(1, "ns"), 1j, "1",
])
def test_pitted_cell_count_must_be_a_whole_count(bad):
    with pytest.raises(ValueError):
        pitting.screen_pitting_level1(
            replace(_one_pit(), pitted_cell_count=bad), t_min_in=0.1
        )


def test_numpy_integer_counts_are_accepted():
    c = replace(_one_pit(), pitted_cell_count=np.int32(1), pit_count=np.int64(1))
    assert pitting.screen_pitting_level1(c, t_min_in=0.1)["verdict"] == "ACCEPT"


@pytest.mark.parametrize("bad", [
    np.timedelta64(0, "ns"), np.datetime64("2026-01-01"), True, np.nan, 0j, "0",
])
def test_pit_allowance_refuses_non_real_values(bad):
    with pytest.raises(ValueError, match="fca_in"):
        pitting.screen_pitting_level1(_one_pit(), t_min_in=0.1, fca_in=bad)


# --- Round 3: a Level 2 record from another grid cannot clear --------------

def _stale_level2_case():
    engine = Level2Engine(assessment_type="GML", **GEOMETRY, rsf_a=0.9)
    grid = pd.DataFrame(np.full((5, 5), 0.46))
    grid[0] = np.nan
    first = dict(verdict="ACCEPT", t_min_in=0.3, t_mm_in=0.46, margin_in=0.16)
    return engine, grid, first


def test_stale_level2_minimum_cannot_authorize_demobilisation():
    engine, grid, first = _stale_level2_case()
    old = engine.evaluate(pd.DataFrame(np.full((5, 5), 0.5)))
    assert old["t_mm_in"] == 0.5  # the current minimum is 0.460 in
    with pytest.raises(ValueError, match="level2_result t_mm_in"):
        MeasurementSufficiency().evaluate(
            grid, nominal_wt_in=0.5, assessment_type="GML",
            level1_result=first, level2_result=old,
        )
    current = engine.evaluate(grid)
    assert current["verdict"] == "NOT_EVALUATED"
    assert MeasurementSufficiency().evaluate(
        grid, nominal_wt_in=0.5, assessment_type="GML",
        level1_result=first, level2_result=current,
    ).status == "ESCALATE"


def test_level2_minimum_is_checked_after_fca_and_ratio_records_pass():
    full = pd.DataFrame(np.full((5, 5), 0.46))
    # Net wall 0.460 - 0.020 = 0.440 in; margin 0.440 - 0.300 = 0.140 in.
    first = dict(verdict="ACCEPT", t_min_in=0.3, fca_in=0.02, margin_in=0.14)
    for level2 in (dict(rsf=1.0, rsf_a=0.9, verdict="ACCEPT"),
                   dict(rsf=1.0, rsf_a=0.9, verdict="ACCEPT", t_mm_in=0.44),
                   dict(rsf=1.0, rsf_a=0.9, verdict="ACCEPT", t_mm_in=np.float64(0.44))):
        assert MeasurementSufficiency().evaluate(
            full, nominal_wt_in=0.5, assessment_type="GML",
            level1_result=first, level2_result=level2,
        ).status == "SUFFICIENT"
    with pytest.raises(ValueError, match="level2_result t_mm_in"):
        MeasurementSufficiency().evaluate(
            full, nominal_wt_in=0.5, assessment_type="GML", level1_result=first,
            level2_result=dict(rsf=1.0, rsf_a=0.9, verdict="ACCEPT", t_mm_in=0.46),
        )


def test_coordinator_pitting_clearance_with_fca_keeps_its_own_minimum():
    from digitalmodel.asset_integrity.assessment.ffs_coordinator import (
        FFSComponent, assess_component,
    )

    grid = np.full((8, 8), 0.5)
    grid[3:5, 3:5] = 0.44
    component = FFSComponent("PIPE", "B31.8", 16.0, 0.5, 300.0, smys_psi=52000,
                             fca_in=0.02, corrosion_rate_in_per_yr=0.001)
    result = assess_component(component, grid, force_type="PITTING", row_spacing_in=1.0)
    # Equivalent LTA wall 0.440 - 0.020 = 0.420 in; its engine reports FCA 0.
    assert result.level2["t_mm_in"] == pytest.approx(0.42)
    assert result.sufficiency_status == "SUFFICIENT"


# --- Round 4: stale records that match the minimum still cannot clear -------

@pytest.mark.parametrize("source", ["dropna", "complete"])
def test_engine_accept_cannot_clear_a_grid_with_unmeasured_cells(source):
    engine, grid, first = _stale_level2_case()
    # Both stale grids have minimum 0.460 in; the current grid misses 5 cells.
    old_grid = grid.dropna(axis=1) if source == "dropna" else pd.DataFrame(np.full((5, 5), 0.46))
    stale = engine.evaluate(old_grid)
    assert (stale["verdict"], stale["t_mm_in"]) == ("ACCEPT", 0.46)
    result = MeasurementSufficiency().evaluate(
        grid, nominal_wt_in=0.5, assessment_type="GML",
        level1_result=first, level2_result=stale,
    )
    assert result.status == "ESCALATE"
    assert result.actions[-1].action == "escalate_level_3"


def test_ratio_only_record_keeps_its_contract_on_a_grid_with_gaps():
    _, grid, first = _stale_level2_case()
    # 20 readings >= 15; margin 0.160 in >= 2 x 0.020 in; no t_mm_in key.
    assert MeasurementSufficiency().evaluate(
        grid, nominal_wt_in=0.5, assessment_type="GML", level1_result=first,
        level2_result=dict(rsf=1.0, rsf_a=0.9, verdict="ACCEPT"),
    ).status == "SUFFICIENT"


def _two_equal_pits():
    return pitting.characterize_pit_field(
        pd.DataFrame([[0.2, 0.2, 0.5]]), 0.5, row_spacing_in=5.0
    )


def test_pit_mean_must_match_the_recorded_average_depth():
    c = _two_equal_pits()
    # Depth 0.500 - 0.200 = 0.300 in fixes the mean at 0.200 in; 0.200 < 0.300 in.
    assert c.avg_pit_depth_in == pytest.approx(0.3)
    assert pitting.screen_pitting_level1(c, t_min_in=0.3)["verdict"] == "FAIL_LEVEL_1"
    for screen in (lambda s: pitting.screen_pitting_level1(s, t_min_in=0.3),
                   lambda s: pitting.assess_pitting_level2_equivalent_lta(s, **GEOMETRY)):
        with pytest.raises(ValueError, match="avg_pit_depth_in"):
            screen(replace(c, t_avg_pit_in=0.32))


@pytest.mark.parametrize("bad", [np.nan, None, True, np.timedelta64(0, "ns"), "0.3", -0.1])
def test_recorded_average_depth_must_be_a_real_nonnegative_wall(bad):
    with pytest.raises(ValueError):
        pitting.screen_pitting_level1(replace(_two_equal_pits(), avg_pit_depth_in=bad), t_min_in=0.1)


@pytest.mark.parametrize("count", [4, np.int32(6)])
def test_pitted_cells_cannot_exceed_valid_readings(count):
    c = replace(_two_equal_pits(), pitted_cell_count=count, pits=[])
    # Three valid readings cannot hold more than three pitted cells.
    with pytest.raises(ValueError, match="total_valid_cells"):
        pitting.screen_pitting_level1(c, t_min_in=0.1)


def test_lml_engine_accept_cannot_move_from_one_row_to_five():
    old = pd.DataFrame(np.full((7, 7), 0.5), index=np.arange(1, 8, dtype=np.int32))
    current = old.copy()
    old.iloc[3, 1:6] = 0.4
    current.iloc[1:6, 3] = 0.4
    engine = Level2Engine("LML", **GEOMETRY)
    short, long = engine.evaluate(old), engine.evaluate(current)
    # Both means are (44 x 0.500 + 5 x 0.400) / 49. Only the axial span changes.
    # M = sqrt(1 + 0.48 (1.285 L)^2 / (11.4 x 0.300)), RSF = 0.8 / (1 - 0.2/M).
    assert [r["flaw_length_in"] for r in (short, long)] == [1, 5]
    assert [r["rsf"] for r in (short, long)] == pytest.approx([0.975854568, 0.866486971])
    assert field(old, "LML", level2=dict(short, flaw_length_in=np.int32(1))).status == "SUFFICIENT"
    assert field(current, "LML", level2=long).status == "ESCALATE"
    stale = field(current, "LML", level2=short)
    assert stale.status == "ESCALATE"
    assert "axial" in " ".join(stale.reasons).lower()


def test_lml_extent_includes_sound_rows_and_uses_physical_pitch():
    grid = pd.DataFrame(np.full((7, 7), 0.5), index=np.arange(7) * 0.25)
    grid.iloc[[1, 5], 2:5] = 0.4
    record = Level2Engine("LML", **GEOMETRY).evaluate(grid)
    # Rows 1 through 5 span five pitches, including three intervening sound rows.
    assert record["flaw_length_in"] == 5 * 0.25
    assert field(grid, "LML", level2=record).status == "SUFFICIENT"
    short = dict(record, flaw_length_in=2 * 0.25)
    assert field(grid, "LML", level2=short).status == "ESCALATE"
    del record["flaw_length_in"]
    assert field(grid, "LML", level2=record).status == "ESCALATE"


@pytest.mark.parametrize("index", [
    pd.RangeIndex(7), [1, 2, 3, 4, 5, 6, 8], [1, 2, 3, np.nan, 5, 6, 7],
    pd.Index([True, 2, 3, 4, 5, 6, 7], dtype=object), pd.timedelta_range(1, periods=7),
])
def test_lml_engine_length_requires_physical_coordinates(index):
    grid = pd.DataFrame(np.full((7, 7), 0.5), index=np.arange(1, 8))
    grid.iloc[3, 1:6] = 0.4
    record = Level2Engine("LML", **GEOMETRY).evaluate(grid)
    grid.index = index
    assert field(grid, "LML", level2=record).status == "ESCALATE"


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), np.ma.masked, np.nan, np.inf, None, np.timedelta64(1, "ns"),
    np.datetime64("2026-01-01"), 1+0j, "1 in", 0, -1,
])
def test_lml_engine_length_requires_positive_inches(bad):
    grid = pd.DataFrame(np.full((7, 7), 0.5), index=np.arange(1, 8))
    grid.iloc[3, 1:6] = 0.4
    record = Level2Engine("LML", **GEOMETRY).evaluate(grid)
    with pytest.raises(ValueError, match="flaw_length_in"):
        field(grid, "LML", level2=dict(record, flaw_length_in=bad))


@pytest.mark.parametrize("level", [1, 2])
def test_serialized_pit_minimum_must_match_maximum_depth(level):
    summary = pitting.characterize_pit_field(
        pd.DataFrame([[0.08, 0.44, 0.44, 0.5]]), 0.5, row_spacing_in=1.0,
    ).to_dict()
    # Mean (0.080 + 2 x 0.440) / 3 = 0.320 in. The deepest ligament is
    # (0.500 - 0.420) / 0.500 = 0.16, below 0.20 even without the pit list.
    assert summary["max_pit_depth_in"] == pytest.approx(0.42)
    assert summary["t_avg_pit_in"] == pytest.approx(0.32)
    actual = pitting.PitFieldCharacterization(**summary)
    assert not actual.pits
    stale = replace(actual, t_min_pit_in=0.32)
    if level == 1:
        assert pitting.screen_pitting_level1(actual, t_min_in=0.3)["verdict"] == "FAIL_LEVEL_1"
        with pytest.raises(ValueError, match="max_pit_depth_in"):
            pitting.screen_pitting_level1(stale, t_min_in=0.3)
    else:
        result = pitting.assess_pitting_level2_equivalent_lta(actual, **GEOMETRY)
        assert result["verdict"] == "NOT_EVALUATED"
        assert "pitting.nonuniform_depth" in result["applicability"].flags
        with pytest.raises(ValueError, match="max_pit_depth_in"):
            pitting.assess_pitting_level2_equivalent_lta(stale, **GEOMETRY)


@pytest.mark.parametrize("bad", [
    True, np.bool_(False), np.ma.masked, np.nan, np.inf, None, np.timedelta64(0, "ns"),
    np.datetime64("2026-01-01"), 0j, "0.3", -0.1, 0.2,
])
def test_maximum_pit_depth_is_checked_even_with_pit_records(bad):
    with pytest.raises(ValueError, match="max_pit_depth_in"):
        pitting.screen_pitting_level1(replace(_one_pit(), max_pit_depth_in=bad), t_min_in=0.1)


@pytest.mark.parametrize("pitch", [1.0, np.int32(1)])
def test_lml_coordinator_explicit_pitch_establishes_physical_coordinates(pitch):
    from digitalmodel.asset_integrity.assessment import FFSComponent, assess_component

    grid = np.full((7, 7), 0.5)
    grid[3, 1:6] = 0.44
    component = FFSComponent("PIPE", "B31.8", 16.0, 0.5, 300.0, smys_psi=52000,
                             corrosion_rate_in_per_yr=0.001)
    result = assess_component(component, grid, force_type="LML", row_spacing_in=pitch)
    assert result.level2["flaw_length_in"] == pitch  # one degraded row
    assert result.sufficiency_status == "SUFFICIENT"


def test_pit_summary_cannot_claim_a_fractional_reading():
    with pytest.raises(ValueError, match="total_valid_cells"):
        pitting.screen_pitting_level1(replace(_one_pit(), total_valid_cells=1.5), t_min_in=0.1)


def test_lml_same_minimum_mean_and_span_cannot_hide_a_changed_remote_wall():
    old = pd.DataFrame(np.full((7, 7), 0.46), index=np.arange(1, 8, dtype=np.int32))
    old.iloc[1:6, 1:6] = 0.44
    old.iat[3, 3] = 0.40
    current = pd.DataFrame(np.full((7, 7), 0.50), index=old.index)
    current.iloc[1:6, 1:6] = 0.40
    engine = Level2Engine("LML", **GEOMETRY)
    stale, fresh = engine.evaluate(old), engine.evaluate(current)

    # Both sums are 24 x (0.460 + 0.440) + 0.400 = 24 x 0.500 + 25 x 0.400.
    # M = sqrt(1 + 0.48 (1.285 x 5)^2 / (11.4 x 0.300)), Rt = 0.400 / t_rd.
    # RSF = Rt / (1 - (1 - Rt) / M) crosses the 0.900 allowable.
    for record in (stale, fresh):
        assert record["t_am_in"] == pytest.approx(22 / 49)
        assert (record["t_mm_in"], record["flaw_length_in"]) == (0.40, 5)
    assert [r["t_rd_in"] for r in (stale, fresh)] == pytest.approx([0.46, 0.50])
    assert [r["rsf"] for r in (stale, fresh)] == pytest.approx([0.915372641, 0.866486971])
    assert field(old, "LML", level2=stale).status == "SUFFICIENT"
    assert field(current, "LML", level2=fresh).status == "ESCALATE"
    result = field(current, "LML", level2=stale)
    assert result.status == "ESCALATE"
    assert "remote" in " ".join(result.reasons).lower()


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), np.ma.masked, np.nan, np.inf, np.timedelta64(1, "ns"),
    np.datetime64("2026-01-01"), 1+0j, "0.5", 0, -1,
])
def test_lml_reported_remote_wall_requires_positive_inches(bad):
    grid = pd.DataFrame(np.full((5, 5), 0.5))
    record = Level2Engine("LML", **GEOMETRY).evaluate(grid)
    with pytest.raises(ValueError, match="t_rd_in"):
        field(grid, "LML", level2=dict(record, t_rd_in=bad))


def test_lml_remote_wall_uses_gross_readings_and_requires_the_same_population():
    grid = pd.DataFrame(np.full((5, 5), 0.45), index=np.arange(1, 6))
    grid.iloc[1:4, 1:4] = 0.4
    engine = Level2Engine("LML", **GEOMETRY, fca_in=0.02)
    # The outer 16 cells are at the 0.450 in cutoff before FCA. The net
    # minimum is 0.400 - 0.020 = 0.380 in, with a 0.080 in margin.
    first = dict(verdict="ACCEPT", t_min_in=0.3, fca_in=0.02, margin_in=0.08)
    record = engine.evaluate(grid)
    assert record["t_rd_in"] == pytest.approx(0.45)
    assert record["verdict"] == "ACCEPT"
    missing = record.copy()
    del missing["t_rd_in"]
    for second, expected in [(record, "SUFFICIENT"), (missing, "ESCALATE"),
                             (dict(record, t_rd_in=None), "ESCALATE"),
                             (dict(record, t_rd_in=0.43), "ESCALATE")]:
        result = MeasurementSufficiency().evaluate(
            grid, nominal_wt_in=0.5, assessment_type="LML",
            level1_result=first, level2_result=second,
        )
        assert result.status == expected


def test_stale_equivalent_wall_cannot_clear_nonuniform_pits_at_the_same_minimum():
    old = pd.DataFrame(np.full((7, 7), 0.5), index=np.arange(1, 8))
    old.iloc[3, 2:5] = 0.40
    current = old.copy()
    current.iat[3, 3] = 0.44
    stale = pitting.assess_pitting(old, **GEOMETRY, row_spacing_in=1.0)["level2"]
    fresh = pitting.assess_pitting(current, **GEOMETRY, row_spacing_in=1.0)["level2"]

    # Three cells still span one pitch. Their mean has changed from the
    # minimum to (0.400 + 0.440 + 0.400) / 3 in.
    assert stale["flaw_length_in"] == fresh["flaw_length_in"] == 1.0
    assert stale["t_mm_in"] == pytest.approx(0.4)
    assert fresh["t_mm_in"] == pytest.approx(1.24 / 3)
    assert fresh["verdict"] == "NOT_EVALUATED"
    assert "pitting.nonuniform_depth" in fresh["applicability"].flags
    assert field(old, "PITTING", level2=stale).status == "SUFFICIENT"
    assert field(current, "PITTING", level2=fresh).status == "ESCALATE"
    result = field(current, "PITTING", level2=stale)
    assert result.status == "ESCALATE"
    assert "pit" in " ".join(result.reasons).lower()


def test_pit_wall_check_preserves_the_characterized_cutoff_and_deducts_fca_once():
    grid = pd.DataFrame(np.full((5, 5), 0.50))
    grid.iloc[2, 1:4] = 0.40
    first = dict(verdict="ACCEPT", t_min_in=0.3, fca_in=0.02, margin_in=0.08)
    # Gross 0.400 in gives net 0.380 in. A replacement 0.450 in cell is
    # outside the default population but inside the 0.95 x 0.500 in cutoff.
    current = grid.copy()
    current.iat[2, 2] = 0.45
    for fraction, expected in [(0.9, "SUFFICIENT"), (0.95, "ESCALATE")]:
        record = pitting.assess_pitting(
            grid, **GEOMETRY, row_spacing_in=1.0, fca_in=0.02, pit_threshold_fraction=fraction,
        )["level2"]
        assert record["equivalent_lta"]["effective_thickness_in"] == pytest.approx(0.38)
        result = MeasurementSufficiency().evaluate(
            current, nominal_wt_in=0.5, assessment_type="PITTING",
            level1_result=first, level2_result=record,
        )
        assert result.status == expected


@pytest.mark.parametrize("key", ["effective_thickness_in", "pit_threshold_in"])
@pytest.mark.parametrize("bad", [
    True, np.bool_(False), np.ma.masked, np.nan, np.inf, None, np.timedelta64(1, "ns"),
    np.datetime64("2026-01-01"), 1+0j, "0.4", 0, -1,
])
def test_pit_wall_evidence_requires_positive_inches(key, bad):
    grid = pd.DataFrame(np.full((5, 5), 0.5))
    grid.iat[2, 2] = 0.4
    record = pitting.assess_pitting(grid, **GEOMETRY, row_spacing_in=1.0)["level2"]
    record["equivalent_lta"][key] = bad
    with pytest.raises(ValueError, match=key):
        field(grid, "PITTING", level2=record)


def test_pit_minimum_alone_cannot_replace_equivalent_wall_evidence():
    grid = pd.DataFrame(np.full((5, 5), 0.5))
    grid.iat[2, 2] = 0.4
    record = pitting.assess_pitting(grid, **GEOMETRY, row_spacing_in=1.0)["level2"]
    wrong = dict(record["equivalent_lta"], effective_thickness_in=0.44)
    for evidence in (wrong, None, {}):
        stale = dict(record, equivalent_lta=evidence)
        assert field(grid, "PITTING", level2=stale).status == "ESCALATE"


def test_pit_engine_accepts_integer_dimensions_and_rejects_duration_counts():
    char = replace(_one_pit(), pitted_region_row_count=np.int32(1))
    geometry = dict(GEOMETRY, nominal_od_in=np.int32(12), rsf_a=np.int32(1))
    result = pitting.assess_pitting_level2_equivalent_lta(char, **geometry)
    assert result["flaw_length_in"] == 5  # one row at 5 in pitch
    with pytest.raises(ValueError, match="pitted_region_row_count"):
        pitting.assess_pitting_level2_equivalent_lta(
            replace(char, pitted_region_row_count=np.timedelta64(1, "ns")), **geometry,
        )


@pytest.mark.parametrize("key", ["nominal_od_in", "t_min_in", "rsf_a"])
def test_no_pits_do_not_turn_a_duration_into_a_strength_input(key):
    char = pitting.characterize_pit_field(pd.DataFrame([[0.5]]), 0.5)
    geometry = {**GEOMETRY, key: np.timedelta64(1, "ns")}
    with pytest.raises((TypeError, ValueError), match=key):
        pitting.assess_pitting_level2_equivalent_lta(char, **geometry)


def test_lml_remote_wall_requires_the_same_allowance_even_when_net_minima_match():
    old = pd.DataFrame(np.full((7, 7), 0.5), index=np.arange(1, 8))
    current = old.copy()
    old.iloc[1:5, 2:5] = 0.42
    current.iloc[1:5, 2:5] = 0.40
    stale = Level2Engine("LML", **GEOMETRY, fca_in=0.02).evaluate(old)
    fresh = Level2Engine("LML", **GEOMETRY).evaluate(current)
    # Equal 0.400 in net minimum, equal 0.500 in gross remote wall. Four
    # pitches give M = 2.169796. Rt changes from 0.400 / 0.480 to 0.400 / 0.500.
    assert [r["rsf"] for r in (stale, fresh)] == pytest.approx([0.902669295, 0.881226692])
    assert field(current, "LML", level2=stale).status == "ESCALATE"


@pytest.mark.parametrize("key,bad", [
    ("flaw_length_in", np.nan), ("t_rd_in", np.ma.masked),
    ("fca_in", np.timedelta64(0, "ns")), ("fca_in", None),
])
def test_supplied_lml_dimensions_are_checked_before_requests_for_more_readings(key, bad):
    grid = pd.DataFrame(np.full((5, 5), 0.5))
    record = Level2Engine("LML", **GEOMETRY).evaluate(grid)
    grid[0] = np.nan
    grid.iat[2, 2] = 0.4
    # One cell only resolves part of the profile. That field action must
    # not turn malformed dimensions into a usable Level 2 record.
    with pytest.raises(ValueError, match=key):
        MeasurementSufficiency().evaluate(
            grid, nominal_wt_in=0.5, assessment_type="LML",
            level1_result=dict(verdict="ACCEPT", t_min_in=0.3, margin_in=0.1),
            level2_result={**record, key: bad},
        )


@pytest.mark.parametrize("rows,cols", [(1, 1), (np.int32(1), 1), (2, 0), (2, 1.0), (2, True),
                                      (2, np.timedelta64(1, "ns")), (2, np.nan), (2, None)])
def test_pit_region_rectangle_must_hold_every_pitted_cell(rows, cols):
    char = pitting.characterize_pit_field(
        pd.DataFrame([[0.2, 0.5], [0.2, 0.5]]), 0.5, row_spacing_in=1.0,
    )
    # Genuine: two rows x one column at 1.000 in pitch, Rt = 0.200 / 0.300,
    # M = 1.388166 and RSF = 0.877337 fails. One row would give 0.952848.
    genuine = pitting.assess_pitting_level2_equivalent_lta(char, **GEOMETRY)
    assert genuine["verdict"] == "FAIL_LEVEL_2"
    assert genuine["rsf"] == pytest.approx(0.877337, abs=1e-6)
    stale = replace(char, pitted_region_row_count=rows,
                    pitted_region_length_in=float(rows), pitted_region_col_count=cols)
    with pytest.raises(ValueError, match="pitted_region|pitted_cell_count"):
        pitting.assess_pitting_level2_equivalent_lta(stale, **GEOMETRY)


def lml_grid():
    grid = pd.DataFrame(np.full((7, 7), 0.5), index=np.arange(1, 8))
    grid.iloc[2:5, 2:5] = 0.4
    return grid


def test_lml_record_from_another_required_wall_cannot_clear():
    grid = lml_grid()
    stale = Level2Engine("LML", 12.0, 0.5, 0.35).evaluate(grid)
    fresh = Level2Engine("LML", 12.0, 0.5, 0.1).evaluate(grid)
    # Rt = 0.80 on 3.000 in: t_c = 0.350 gives 0.908519, 0.100 gives 0.865192.
    assert [r["rsf"] for r in (stale, fresh)] == pytest.approx([0.908519, 0.865192], abs=1e-6)
    assert stale["t_min_in"] == 0.35
    assert field(grid, "LML", level2=stale, required=0.1).status == "ESCALATE"
    assert field(grid, "LML", level2=stale, required=0.35).status == "SUFFICIENT"
    record = {k: v for k, v in stale.items() if k != "t_min_in"}
    assert field(grid, "LML", level2=record, required=0.35).status == "ESCALATE"
    with pytest.raises(ValueError, match="t_min_in"):
        field(grid, "LML", level2={**stale, "t_min_in": np.nan}, required=0.35)


@pytest.mark.parametrize("gap", [np.nan, pd.NA, None])
@pytest.mark.parametrize("drop", [(), ("t_mm_in",)])
def test_gml_record_without_its_minimum_still_needs_a_complete_grid(gap, drop):
    old = pd.DataFrame(np.full((5, 5), 0.46))
    grid = old.copy()
    grid[0] = gap
    record = {k: v for k, v in Level2Engine("GML", **GEOMETRY).evaluate(old).items()
              if k not in drop}
    assert field(grid, "GML", level2=record).status == "ESCALATE"
    assert field(old, "GML", level2=record).status == "SUFFICIENT"


def pit_grids():
    old = pd.DataFrame(np.full((7, 7), 0.5), index=np.arange(1, 8) * 2.0)
    old.iloc[2, 3] = 0.4
    current = old.reset_index(drop=True)
    current.iloc[2:5, 3] = 0.4
    return old, current


def test_pit_record_from_index_pitch_needs_the_same_coordinates_and_span():
    old, current = pit_grids()
    stale = pitting.assess_pitting(old, **GEOMETRY)["level2"]
    assert stale["equivalent_lta"]["row_spacing_source"] == "index"
    assert stale["equivalent_lta"]["axial_extent_in"] == 2.0
    assert field(old, "PITTING", level2=stale).status == "SUFFICIENT"
    # Lost labels, same pit readings.
    assert field(old.reset_index(drop=True), "PITTING", level2=stale).status == "ESCALATE"
    # Same labels, three pitted rows (6.000 in) against a 2.000 in record.
    moved = old.copy()
    moved.iloc[2:5, 3] = 0.4
    assert field(moved, "PITTING", level2=stale).status == "ESCALATE"
    assert field(current, "PITTING", level2=stale).status == "ESCALATE"
    # A different physical pitch on the same one-row field.
    scaled = old.set_axis(np.arange(1, 8) * 3.0)
    assert field(scaled, "PITTING", level2=stale).status == "ESCALATE"


def test_explicit_pit_pitch_remains_evidence_on_generated_labels():
    _, current = pit_grids()
    record = pitting.assess_pitting(current, row_spacing_in=2.0, **GEOMETRY)["level2"]
    assert record["equivalent_lta"]["axial_extent_in"] == pytest.approx(6.0)
    assert field(current, "PITTING", level2=record).status == "SUFFICIENT"
    for key, bad in (("axial_rows", 2), ("axial_extent_in", 4.0), ("row_spacing_source", None)):
        lta = {**record["equivalent_lta"], key: bad}
        assert field(current, "PITTING", level2={**record, "equivalent_lta": lta}).status == "ESCALATE"
    for key, bad in (("axial_rows", 2.5), ("axial_rows", True), ("row_spacing_in", np.nan),
                     ("axial_extent_in", np.timedelta64(6, "ns"))):
        lta = {**record["equivalent_lta"], key: bad}
        with pytest.raises(ValueError):
            field(current, "PITTING", level2={**record, "equivalent_lta": lta})


def test_serialized_diagonal_pits_cannot_be_shortened_into_one_connected_pit():
    summary = pitting.characterize_pit_field(
        pd.DataFrame([[0.2, 0.5], [0.5, 0.2]]), 0.5, row_spacing_in=1.0,
    ).to_dict()
    assert summary["pit_count"] == summary["pitted_cell_count"] == 2
    assert summary["pit_spacing_min_in"] == pytest.approx(2**0.5)
    actual = pitting.PitFieldCharacterization(**summary)
    result = pitting.assess_pitting_level2_equivalent_lta(actual, **GEOMETRY)
    # Rt = 2/3. M² = 1 + 0.48 (1.285 x 2)² / (11.4 x 0.300).
    assert result["rsf"] == pytest.approx(0.877337355)
    assert result["verdict"] == "FAIL_LEVEL_2"

    # Both cells fit, but they would share an edge at this extent.
    summary.update(pitted_region_row_count=np.int32(1), pitted_region_length_in=1.0)
    with pytest.raises(ValueError, match="pitted_region"):
        pitting.assess_pitting_level2_equivalent_lta(
            pitting.PitFieldCharacterization(**summary), **GEOMETRY,
        )


@pytest.mark.parametrize("mask", [
    None, [[1, 1, 0]], [[0, 1, 1]], [[1, 1, 1]], [[1, 0.5, 1]],
    [[True, 0, 1]], [[1, np.bool_(False), 1]], [[1, np.ma.masked, 1]],
    [[1, np.nan, 1]], [[1, None, 1]], [[1, np.timedelta64(0, "ns"), 1]],
    [[1, np.datetime64("2026-01-01"), 1]], [[1, 0j, 1]], [[1, "0", 1]],
])
def test_separated_pits_need_a_binary_footprint_spanning_the_rectangle(mask):
    summary = pitting.characterize_pit_field(
        pd.DataFrame([[0.2, 0.5, 0.2]]), 0.5, row_spacing_in=np.int32(1),
    ).to_dict()
    char = pitting.PitFieldCharacterization(**summary)
    char.pitted_region_col_count = np.int32(3)
    genuine = pitting.assess_pitting_level2_equivalent_lta(char, **GEOMETRY)
    assert genuine["rsf"] == pytest.approx(0.952847651)
    assert genuine["verdict"] == "ACCEPT"
    char.pitted_region_mask = mask
    with pytest.raises(ValueError, match="pitted_region_mask"):
        pitting.assess_pitting_level2_equivalent_lta(char, **GEOMETRY)


def test_same_rectangle_and_cell_count_do_not_prove_connectivity():
    # Three cells in a 2 x 3 region. Moving the top right pit down joins
    # it to the bottom middle cell without changing the bounding box.
    char = pitting.characterize_pit_field(
        pd.DataFrame([[0.2, 0.5, 0.2], [0.5, 0.2, 0.5]]), 0.5, row_spacing_in=1.0,
    )
    assert char.pit_count == 3
    char.pitted_region_mask = [[1, 0, 0], [0, 1, 1]]
    with pytest.raises(ValueError, match="pit_count"):
        pitting.assess_pitting_level2_equivalent_lta(char, **GEOMETRY)


def test_shorter_footprint_must_preserve_recorded_pit_spacing():
    summary = pitting.characterize_pit_field(
        pd.DataFrame([[0.2, 0.5, 0.5], [0.5, 0.5, 0.2]]), 0.5, row_spacing_in=1.0,
    ).to_dict()
    # Both arrangements hold two pits, but shortening the footprint changes
    # their separation from sqrt(1² + 2²) to 2 inches.
    assert summary["pit_spacing_min_in"] == pytest.approx(5**0.5)
    summary.update(pitted_region_row_count=1, pitted_region_length_in=1.0,
                   pitted_region_mask=[[1, 0, 1]])
    with pytest.raises(ValueError, match="pit_spacing"):
        pitting.assess_pitting_level2_equivalent_lta(
            pitting.PitFieldCharacterization(**summary), **GEOMETRY,
        )


def test_one_connected_pit_must_reach_both_dimensions():
    char = pitting.characterize_pit_field(
        pd.DataFrame([[0.2, 0.2]]), 0.5, row_spacing_in=1.0,
    )
    # Spanning two rows and two columns needs at least three connected cells.
    stale = replace(char, pitted_region_row_count=2, pitted_region_length_in=2.0)
    with pytest.raises(ValueError, match="pitted_region"):
        pitting.assess_pitting_level2_equivalent_lta(stale, **GEOMETRY)


def test_duration_cannot_set_the_physical_pit_pitch():
    with pytest.raises(ValueError, match="row_spacing_in"):
        pitting.characterize_pit_field(
            pd.DataFrame([[0.2, 0.5]]), 0.5, row_spacing_in=np.timedelta64(1, "ns"),
        )


@pytest.mark.parametrize("index", [
    pd.to_timedelta([1, 2], unit="ns"), pd.to_datetime([1, 2], unit="ns"), ["1", "2"],
])
def test_time_and_text_labels_cannot_establish_pit_geometry(index):
    char = pitting.characterize_pit_field(pd.DataFrame([[0.2], [0.2]], index=index), 0.5)
    assert char.row_spacing_source == "assumed_unit_spacing"


@pytest.mark.parametrize("gap", [pd.NA, np.nan, None])
def test_pitting_engine_cannot_clear_an_unmeasured_column_through_a_pit(gap):
    old = pd.DataFrame(np.full((5, 5), 0.5), index=np.arange(1, 6))
    old.iloc[2, 1:4] = 0.4
    stale = pitting.assess_pitting(old, **GEOMETRY, row_spacing_in=1.0)["level2"]
    # 1872 x 12 / (2 x 52000 x 0.72) = 0.300 in, leaving 0.100 in.
    first = Level1Screener("B31.8", 12.0, 1872.0, smys_psi=52000).evaluate(0.4)
    assert first["margin_in"] == pytest.approx(0.1)
    current = old.copy()
    current[2] = gap
    assert stale["equivalent_lta"]["source_pit_count"] == 1
    assert pitting.characterize_pit_field(current, 0.5).pit_count == 2
    assert field(old, "PITTING", level2=stale).status == "SUFFICIENT"
    ratios = {k: stale[k] for k in ("rsf", "rsf_a", "verdict")}
    assert field(current, "PITTING", level2=ratios).status == "SUFFICIENT"

    result = MeasurementSufficiency().evaluate(
        current, nominal_wt_in=0.5, assessment_type="PITTING",
        level1_result=first, level2_result=stale,
    )
    assert result.metrics["n_readings"] == 5 * 4
    assert result.status == "ESCALATE"
    assert "unmeasured" in " ".join(result.reasons)
