"""Fail-closed regressions for issue 3279: riser joint FFS/report and ALARP.

Findings A58, A59 (riser_joint_ffs), A61, A62 (riser_joint_report) and
A63, A64 (safety_case.alarp_demonstration).
"""

import math

import pandas as pd
import pytest

from digitalmodel.asset_integrity.riser_joint_ffs import (
    level1_flaw_envelope,
    place_joint,
)
from digitalmodel.asset_integrity.riser_joint_report import (
    _governing_placements,
    _scan_result,
)
from digitalmodel.asset_integrity.safety_case import (
    ALARPThresholds,
    classify_risk,
    gross_disproportion_check,
    risk_from_likelihood_consequence,
)

NAN = float("nan")
INF = float("inf")


# --------------------------------------------------------------------------- A58
def test_a58_campaign_envelope_without_growth_basis_raises():
    """A58: a campaign-end envelope requires an explicit corrosion-rate basis."""
    with pytest.raises(ValueError, match="corrosion_rate"):
        level1_flaw_envelope(12, 0.5, "X52", 1000, region="weld", campaign_years=3)


def test_a58_weld_envelope_with_assumed_bending_and_toughness_is_provisional():
    """A58: defaulted bending/toughness is flagged provisional, never established."""
    env = level1_flaw_envelope(
        12, 0.5, "X52", 1000, region="weld",
        corrosion_rate_in_per_yr=0.0, campaign_years=3, depth_fracs=[0.1],
    )
    assert env["basis_status"] == "provisional"
    assert set(env["assumed_inputs"]) == {"weld_sigma_b_mpa", "weld_toughness"}


def test_a58_weld_envelope_with_supplied_basis_is_established():
    """A58: supplying growth, bending and toughness gives an established basis."""
    env = level1_flaw_envelope(
        12, 0.5, "X52", 1000, region="weld",
        corrosion_rate_in_per_yr=0.001, campaign_years=3,
        weld_sigma_b_mpa=10.0, weld_k_mat=150.0, depth_fracs=[0.1],
    )
    assert env["basis_status"] == "established"
    assert env["assumed_inputs"] == []


@pytest.mark.parametrize(
    "kwargs",
    [
        {"corrosion_rate_in_per_yr": NAN, "campaign_years": 3},
        {"corrosion_rate_in_per_yr": -0.01, "campaign_years": 3},
        {"corrosion_rate_in_per_yr": 0.01, "campaign_years": NAN},
        {"corrosion_rate_in_per_yr": 0.01, "campaign_years": -1},
    ],
)
def test_a58_invalid_growth_basis_raises(kwargs):
    """A58: non-finite or negative growth inputs are rejected."""
    with pytest.raises(ValueError):
        level1_flaw_envelope(12, 0.5, "X52", 1000, depth_fracs=[0.1], **kwargs)


# --------------------------------------------------------------------------- A59
PLACE = dict(od_in=12, grade="X52", campaign_water_depth_ft=1000.0, campaign_years=3.0)


@pytest.mark.parametrize(
    "override",
    [
        {"campaign_water_depth_ft": 0},
        {"campaign_years": 0},
        {"campaign_water_depth_ft": NAN},
        {"campaign_years": INF},
        {"zone_margins": {"top": 0.0, "mid": 0.0, "bottom": 0.0}},
        {"zone_margins": {"mid": NAN}},
        {"zone_margins": {}},
        {"zone_margins": {"top": 3.0}},
    ],
)
def test_a59_zero_campaign_or_zone_margin_raises(override):
    """A59: zero/non-finite campaign or zone margins cannot qualify a zero-life joint."""
    with pytest.raises(ValueError):
        place_joint("joint", 0.0, 0.5, **{**PLACE, **override})


@pytest.mark.parametrize("life,wt", [(NAN, 0.5), (-1.0, 0.5), (10.0, NAN)])
def test_a59_invalid_life_or_wall_raises(life, wt):
    """A59: unestablished life or wall geometry is rejected."""
    with pytest.raises(ValueError):
        place_joint("joint", life, wt, **PLACE)


def test_a59_probe_rejected():
    """A59: the issue probe (zero depth and zero duration) no longer returns ACCEPT."""
    with pytest.raises(ValueError, match="campaign"):
        place_joint("joint", 0, .5, od_in=12, grade="X52",
                    campaign_water_depth_ft=0, campaign_years=0)


# --------------------------------------------------------------------------- A61
def _register(life=10.0):
    return pd.DataFrame([{
        "component": "Line A", "joint_id": "J1", "scan_location": "End 1",
        "corrosion_rate_mm_per_year": 0.0, "min_life_years": life,
    }])


SPEC = dict(od_in=12.0, wt_in=0.5, grade="X52", design_pressure_psi=1000.0,
            campaign_water_depth_ft=100.0, campaign_years=3.0,
            differential_head_fraction=1.0)
SCAN = {"joint_id": "J1", "scan_location": "End 1", "grid_csv": "g.csv"}


def test_a61_partial_grid_placement_is_not_evaluated():
    """A61: unmeasured cells cannot support an affirmative ACCEPT placement."""
    grid = pd.DataFrame([[12.7, NAN], [NAN, NAN]]) / 25.4
    _, placement = _scan_result(SCAN, SPEC, grid, _register())
    assert placement["verdict"] == "NOT_EVALUATED"
    assert placement["eligible_zones"] == []
    assert placement["measured_stations_verdict"] == "ACCEPT"
    assert placement["measured_stations_eligible_zones"]
    assert "coverage" in placement["reason"]


def test_a61_full_grid_placement_keeps_verdict():
    """A61: full coverage keeps the affirmative verdict unchanged."""
    grid = pd.DataFrame([[12.7, 12.7], [12.7, 12.7]]) / 25.4
    _, placement = _scan_result(SCAN, SPEC, grid, _register())
    assert placement["verdict"] == "ACCEPT"


def test_a61_documented_coverage_criterion_admits_partial_grid():
    """A61: a supplied coverage criterion that the grid meets keeps the verdict."""
    grid = pd.DataFrame([[12.7, 12.7], [12.7, NAN]]) / 25.4
    _, placement = _scan_result(
        SCAN, {**SPEC, "min_measured_coverage": 0.75}, grid, _register())
    assert placement["verdict"] == "ACCEPT"


def test_a61_partial_grid_repair_is_retained():
    """A61: a REPAIR finding from measured stations stays REPAIR."""
    grid = pd.DataFrame([[12.7, NAN], [NAN, NAN]]) / 25.4
    _, placement = _scan_result(SCAN, SPEC, grid, _register(life=0.1))
    assert placement["verdict"] == "REPAIR"


# --------------------------------------------------------------------------- A62
def test_a62_tied_rounded_depth_keeps_worse_status():
    """A62: a tie on rounded depth must not hide a worse status."""
    governing = _governing_placements([
        {"joint_id": "joint", "acceptable_depth_ft": 5000.0, "verdict": "ACCEPT"},
        {"joint_id": "joint", "acceptable_depth_ft": 5000.0, "verdict": "RESTRICTED"},
    ])
    assert [p["verdict"] for p in governing] == ["RESTRICTED"]


def test_a62_unrounded_depth_governs():
    """A62: selection uses the unrounded collapse depth, not the rounded value."""
    governing = _governing_placements([
        {"joint_id": "joint", "acceptable_depth_ft": 5000.0,
         "acceptable_depth_ft_raw": 5000.04, "verdict": "ACCEPT", "scan": "a"},
        {"joint_id": "joint", "acceptable_depth_ft": 5000.0,
         "acceptable_depth_ft_raw": 4999.96, "verdict": "ACCEPT", "scan": "b"},
    ])
    assert [p["scan"] for p in governing] == ["b"]


def test_a62_worst_status_governs_over_lower_depth():
    """A62: REPAIR governs even when another scan has a lower depth."""
    governing = _governing_placements([
        {"joint_id": "joint", "acceptable_depth_ft": 100.0, "verdict": "RESTRICTED"},
        {"joint_id": "joint", "acceptable_depth_ft": 200.0, "verdict": "REPAIR"},
    ])
    assert [p["verdict"] for p in governing] == ["REPAIR"]


def test_a62_place_joint_carries_unrounded_depth():
    """A62: place_joint keeps the unrounded depth for governing selection."""
    p = place_joint("joint", 10.0, 0.5, **PLACE)
    assert p.acceptable_depth_ft == round(p.acceptable_depth_ft_raw, 1)


# --------------------------------------------------------------------------- A63
@pytest.mark.parametrize("risk", [NAN, INF])
def test_a63_non_finite_risk_raises(risk):
    """A63: NaN risk no longer falls into the tolerable ALARP region."""
    with pytest.raises(ValueError, match="finite"):
        classify_risk(risk)


@pytest.mark.parametrize("upper,lower", [(NAN, 1e-6), (1e-3, NAN), (INF, 1e-6)])
def test_a63_non_finite_thresholds_raise(upper, lower):
    """A63: thresholds must be finite and ordered."""
    with pytest.raises(ValueError, match="finite"):
        ALARPThresholds(upper_intolerable=upper, lower_broadly_acceptable=lower)


@pytest.mark.parametrize("lik,con", [(NAN, 1.0), (1e-4, INF), (INF, 0.5)])
def test_a63_non_finite_likelihood_consequence_raises(lik, con):
    """A63: likelihood and consequence must be finite."""
    with pytest.raises(ValueError, match="finite"):
        risk_from_likelihood_consequence(lik, con)


# --------------------------------------------------------------------------- A64
@pytest.mark.parametrize(
    "cost,benefit,gdf",
    [(INF, 100.0, 3.0), (100.0, INF, 3.0), (NAN, 100.0, 3.0),
     (100.0, NAN, 3.0), (100.0, 100.0, NAN), (100.0, 100.0, INF)],
)
def test_a64_non_finite_cost_benefit_raises(cost, benefit, gdf):
    """A64: undefined economics cannot remove a measure from the required set."""
    with pytest.raises(ValueError, match="finite"):
        gross_disproportion_check(cost, benefit, gdf)


def test_a64_valid_inputs_unchanged():
    """A64: finite inputs keep the documented worked example."""
    res = gross_disproportion_check(2.0e6, 1.0e6)
    assert res.measure_required and math.isclose(res.disproportion_ratio, 2.0)


def test_riser_explorer_page_embeds_the_builder_tables():
    """Review of #4965: the explorer page must reflect the current envelopes.

    No explorer page is committed since 25 Dec 2026; the page is rendered here.
    """
    import importlib.util
    import json
    from pathlib import Path

    root = Path(__file__).resolve().parents[2]
    spec = importlib.util.spec_from_file_location(
        "riser_explorer_builder", root / "scripts/ffs/build_riser_joint_explorer.py")
    builder = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(builder)
    expected = json.dumps(builder.build_tables(), separators=(",", ":"))
    page = builder.render()
    assert expected in page
    assert "synthetic" in page and "anonymi" not in page.lower()
