"""Synthetic hand checks for field actions and pit population boundaries."""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.assessment import MeasurementSufficiency, pitting

GEOMETRY = dict(nominal_od_in=12.0, nominal_wt_in=0.5, t_min_in=0.3)


def field(grid, route="GML", *, rsf=1.0, rsfa=0.9, level2=None, required=0.3):
    wall = float(grid.to_numpy(dtype=float).min())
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
        level1_result=dict(verdict="ACCEPT", margin_in=0.043),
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
