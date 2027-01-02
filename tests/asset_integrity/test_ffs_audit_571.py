"""Synthetic FFS readings in inches and inspection intervals in years."""

import math
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.assessment import FFSReport, FFSRouter, Level2Engine
from digitalmodel.asset_integrity.assessment.ffs_router import below_threshold
from digitalmodel.asset_integrity.assessment.ffs_workflow import FFSWorkflow


def _workflow(grid, nominal=0.5):
    component = dict(component_id="X", design_code="B31.8", nominal_od_in=12.75,
                     nominal_wt_in=nominal, design_pressure_psi=1000, smys_psi=52000,
                     corrosion_rate_in_per_yr=0.005)
    block = dict(component=component, grid=grid, row_spacing_in=1.0)
    return FFSWorkflow().router({"basename": "ffs", "ffs_assessment": block})["ffs"]


def _report(grid, decision, **kwargs):
    return FFSReport.generate_html(grid, decision, "X", 12.75, 0.5, 0.3, "B31.8",
                                   1000, assessment_date="2026-01-01", **kwargs)


def test_pitting_at_exact_background_limit_requires_examination():
    # 0.55 x 0.95 = 0.5225. Five separate pits occupy 5/144, largest 1/144.
    grid = np.full((12, 12), 0.5225)
    grid[4, 1:11:2] = [0.48, 0.49, 0.49, 0.49, 0.49]
    route = FFSRouter.classify(pd.DataFrame(grid), 12.75, 0.55)
    assert route["pitting"]["background_median_ratio"] == 0.95
    result = _workflow(grid, 0.55)
    assert result["assessment_type"] == "PITTING"
    assert result["verdict"] == "ESCALATE"
    assert "pitting.nonuniform_depth" in result["applicability"]["flags"]
    assert result["required_actions"][0]["action"] == "CRACK_SURFACE_EXAMINATION"
    grid[grid == 0.5225] = np.nextafter(0.5225, 0)
    assert _workflow(grid, 0.55)["assessment_type"] == "LML"


@pytest.mark.parametrize("nominal,low,high", [(0.48, 0.4521, 0.4599),
                                                (0.36, 0.338, 0.346)])
def test_pitting_even_median_at_background_limit_requires_examination(nominal, low, high):
    # Decimal medians (0.4521 + 0.4599) / 2 = 0.456 = 0.48 x 0.95 and
    # (0.338 + 0.346) / 2 = 0.342 = 0.36 x 0.95; the float means are one float lower.
    # The other 138 cells alternate low, high in row-major order: 69 of each.
    pits = dict(zip([(4, 1), (4, 3), (4, 5), (4, 7), (4, 9), (8, 5)],
                    [0.86, 0.89, 0.89, 0.89, 0.89, 0.89]))
    background = iter([low, high] * 69)
    grid = np.array([[round(pits[r, c] * nominal, 3) if (r, c) in pits else next(background)
                      for c in range(12)] for r in range(12)])
    result = _workflow(grid, nominal)
    assert result["assessment_type"] == "PITTING"
    assert result["verdict"] == "ESCALATE"
    assert result["required_actions"][0]["action"] == "CRACK_SURFACE_EXAMINATION"


def test_masked_rows_cannot_clear_an_incomplete_grid():
    # Only 56 of 64 readings exist. The 8 hidden values cannot count as wall.
    rows = list(np.ma.array(np.full((8, 8), 0.5), mask=np.eye(8)))
    with pytest.raises(ValueError, match="grid readings"):
        _workflow(rows)
    with pytest.raises(ValueError, match="grid readings"):
        below_threshold(rows, 0.6)


def test_nullable_readings_are_unmeasured_in_cutoff_and_workflow():
    assert below_threshold([0.35, pd.NA, 0.5], 0.45).tolist() == [True, False, False]
    result = _workflow([[0.35, pd.NA], [0.5, 0.5]])
    assert result["t_measured_min_in"] == 0.35
    assert result["passes"] is False


@pytest.mark.parametrize("missing", [None, pd.NA])
def test_missing_cell_does_not_break_routing_or_report(missing):
    grid = pd.DataFrame([[0.35, missing], [0.5, 0.5]], dtype=object)
    for readings in (grid, grid.to_numpy()):
        assert _workflow(readings)["verdict"] == "ESCALATE"
    assert FFSRouter.classify(grid, 12.75, 0.5)["degraded_fraction"] == 1 / 3
    page = _report(grid, {})
    # (0.35 + 2 x 0.5) / 3 = 0.45
    assert "Area-Averaged Thickness (t_am)</td><td>0.4500 inch" in page
    assert "<td>Not measured</td>" in page


@pytest.mark.parametrize("wall, expected", [(0.30016, "0.00016"), (0.29984, "-0.00016"),
                                            (0.30004, "0.00004")])
def test_margin_preserves_small_wall_difference(wall, expected):
    # Margin = measured wall - 0.300 in.
    page = _report(pd.DataFrame([[wall]]), {"level1_verdict": "ACCEPT"})
    assert f"Margin (t_mm &#8722; t_min)</td><td>{expected}</td>" in page


@pytest.mark.parametrize("pressure, wall", [(403.2, 0.102), (1276.8, 0.323)])
def test_level1_zero_margin_at_design_pressure(tmp_path, pressure, wall):
    # PD / (2SF) gives 5140.8 / 50400 = 0.102 or 16279.2 / 50400 = 0.323 in.
    component = dict(component_id="X", design_code="B31.8", nominal_od_in=12.75,
                     nominal_wt_in=1.05 * wall, design_pressure_psi=pressure,
                     smys_psi=np.int32(35000), corrosion_rate_in_per_yr=0.005)
    block = dict(component=component, grid=np.full((4, 4), wall), row_spacing_in=1.0,
                 output_dir=str(tmp_path), report_date="2026-01-01")
    result = FFSWorkflow().router({"basename": "ffs", "ffs_assessment": block})
    page = Path(result["ffs_report_path"]).read_text(encoding="utf-8")
    row = page.split("Margin (t_mm &#8722; t_min)</td>")[1].split("</tr>")[0]
    assert "<td>0.0000</td>" in row
    assert "<strong>ACCEPT</strong>" in row


@pytest.mark.parametrize("field", ["t_mm", "t_min"])
@pytest.mark.parametrize("bad", [True, np.bool_(True), np.ma.masked, None, -1, "0.3",
                                 np.timedelta64(1, "D"), np.datetime64("2026-01-01"), 1j])
def test_level1_rejects_invalid_wall(field, bad):
    walls = dict(t_mm=0.3, t_min=0.3)
    walls[field] = bad
    with pytest.raises((TypeError, ValueError), match=field):
        FFSReport._section_level1(**walls, code="B31.8", level1_verdict="ACCEPT")


@pytest.mark.parametrize("field, bad", [
    ("t_min", math.nan), ("t_min", math.inf), ("t_mm", math.inf),
    ("code", " "), ("level1_verdict", "maybe"), ("level1_verdict", True),
])
def test_level1_rejects_invalid_report_inputs(field, bad):
    inputs = dict(t_mm=0.3, t_min=0.3, code="B31.8", level1_verdict="ACCEPT")
    inputs[field] = bad
    with pytest.raises((TypeError, ValueError), match=field):
        FFSReport._section_level1(**inputs)


def test_reinspection_does_not_round_past_half_repair_life():
    # CompositeRepairParameters defaults to half of the 0.32 yr repair life.
    page = _report(pd.DataFrame([[0.12]]), {"verdict": "REPAIR"},
                   repair_recommendation={"reinspection_interval_yr": 0.32 / 2})
    assert "Re-inspection interval</td><td>0.16 yr" in page


@pytest.mark.parametrize("bad", [True, "1", 0, -1, math.nan, math.inf])
def test_reinspection_requires_positive_years(bad):
    with pytest.raises((TypeError, ValueError), match="reinspection_interval_yr"):
        _report(pd.DataFrame([[0.12]]), {"verdict": "REPAIR"},
                repair_recommendation={"reinspection_interval_yr": bad})


@pytest.mark.parametrize("field", ["recommended_interval_yr", "next_inspection_interval_yr"])
@pytest.mark.parametrize("bad", [True, None, -1, math.nan, math.inf])
def test_campaign_invalid_interval_cannot_be_planned(field, bad):
    row = dict(rank=1, component_id="X", next_inspection_interval_yr=0,
               recommended_interval_yr=0, next_inspection_basis="REPAIR",
               pof_category=5, cof_class="D", risk_score=20, risk_band="HIGH",
               inputs=dict(remaining_life_yr=0, current_mm=6, required_mm=7, rsf=0.95))
    campaign = dict(campaign_id="A", sufficiency=[], rbi_rank_register=[row],
                    repair_recommendations={})
    assert "Act now" in FFSReport.generate_campaign_html(campaign)
    row[field] = bad
    with pytest.raises((TypeError, ValueError), match=field):
        FFSReport.generate_campaign_html(campaign)


@pytest.mark.parametrize("bad", [True, "1", 0, -1, 0.999, 14])
def test_folias_factor_respects_model_bounds(bad):
    # The engine ranges from 1 to sqrt(1 + 0.48 x 20^2) = sqrt(193).
    with pytest.raises((TypeError, ValueError), match="folias_factor"):
        _report(pd.DataFrame([[0.4]]), {"folias_factor": bad})


def test_report_equation_describes_short_and_long_flaw_limits():
    # lambda = 1.285 x 0.35 / sqrt((12.75 - 2t) x t) = 0.30940.
    t = 1000 * 12.75 / (2 * 52000 * 0.72)
    mt = Level2Engine._folias_factor(0.35, 12.75 - 2 * t, t)
    assert mt == 1
    assert Level2Engine._folias_factor(100, 12.75 - 2 * t, t) == pytest.approx(math.sqrt(193))
    page = _report(pd.DataFrame([[0.4]]), {"folias_factor": mt})
    assert "1 for &#955; &le; 0.354" in page
    assert "min(&#955;, 20)" in page
