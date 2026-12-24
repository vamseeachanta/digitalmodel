"""Residual fail-open variants of issue #3279 (pipeline, RBI and riser rollup).

Each test reproduces an executed probe in which a missing or impossible input,
or an input outside the method range, ended in a pass. Inputs are synthetic.
"""

import math

import pandas as pd
import pytest

from digitalmodel.asset_integrity.corroded_pipe import (
    allowable_flaw_length,
    allowable_flaw_length_checked,
    modified_b31g,
)
from digitalmodel.asset_integrity.dnv_rp_f101 import (
    DNV_F101_RELATIVE_DEPTH_FLAG,
    dnv_f101_interacting,
    dnv_f101_single_defect,
)
from digitalmodel.asset_integrity.rbi_screening import (
    POF_BASIS_PROVISIONAL_TREND_UNKNOWN,
    POF_BASIS_TREND_DEMONSTRATED,
    pof_basis,
    pof_category,
    screen_component,
)
from digitalmodel.asset_integrity.riser_joint_ffs import fleet_rollup
from digitalmodel.asset_integrity.rsf_calculations import calculate_rsf
from digitalmodel.asset_integrity.rstreng_2d import (
    PROJECTION_AREA_WEIGHTED,
    PROJECTION_MAX,
    rstreng_2d_river_bottom,
)


# --- A52: calculate_rsf ----------------------------------------------------
@pytest.mark.parametrize(
    "args",
    [
        (0.5, math.nan, 0.5),
        (0.5, math.inf, 0.5),
        (math.nan, 0.4, 0.5),
        (math.inf, 0.4, 0.5),
        (0.5, 0.4, math.nan),
        (0.5, 0.4, math.inf),
    ],
)
def test_a52_non_finite_thickness_raises(args):
    # Probe: (.5, nan, .5) gave rsf 1.0, ffs_acceptable True, mawp_ratio 0.0.
    with pytest.raises(ValueError, match="finite"):
        calculate_rsf(*args)


def test_a52_measured_below_required_is_not_acceptable():
    # rsf = .46/.5 = .92 >= .90, but t_measured .46 < t_required .48.
    r = calculate_rsf(0.46, 0.48, 0.5)
    assert r["rsf"] == pytest.approx(0.92)
    assert r["mawp_ratio"] == pytest.approx(0.46 / 0.48)
    assert r["ffs_acceptable"] is False


def test_a52_measured_at_or_above_required_keeps_acceptance():
    r = calculate_rsf(0.46, 0.46, 0.5)
    assert r["ffs_acceptable"] is True
    assert r["rsf_refined"] == pytest.approx(1.0)


# --- A41: dnv_f101_interacting ---------------------------------------------
_COLONY = [(0.0, 0.1, 0.45), (100.0, 20.0, 0.30)]


def test_a41_member_outside_range_blocks_colony_acceptance():
    # Member 0 alone: d/t = .45/.5 = .90 > .85 -> acceptable None.
    member = dnv_f101_single_defect(12.0, 0.5, 0.45, 0.1, 66000.0, maop_psi=500.0)
    assert member.applicability.ok is False
    assert member.acceptable is None
    r = dnv_f101_interacting(12.0, 0.5, _COLONY, 66000.0, maop_psi=500.0)
    # The governing candidate is the long d/t .60 member, which is in range.
    assert r.details["governing_members"] == [1]
    assert r.d_over_t == pytest.approx(0.60)
    assert r.applicability.ok is False
    assert DNV_F101_RELATIVE_DEPTH_FLAG in r.applicability.flags
    assert r.details["within_applicability"] is False
    assert r.details["acceptance_status"] == "not_evaluated_outside_applicability"
    assert r.acceptable is None


def test_a41_all_members_in_range_still_evaluated():
    r = dnv_f101_interacting(
        12.0, 0.5, [(0.0, 0.1, 0.30), (100.0, 20.0, 0.30)], 66000.0, maop_psi=500.0
    )
    assert r.applicability.ok is True
    assert r.acceptable is True


# --- A43: rstreng_2d_river_bottom ------------------------------------------
def test_a43_raw_depth_outside_range_blocks_projected_pass():
    # Raw d/t = .49/.5 = .98 > .80; equal-weight projection gives .245/.5 = .49.
    r = rstreng_2d_river_bottom(
        12.0, 0.5, [0.0, 1.0], [[0.49, 0.0], [0.49, 0.0]], 52000.0,
        projection=PROJECTION_AREA_WEIGHTED, maop_psi=100.0,
    )
    assert r.details["raw_max_d_over_t"] == pytest.approx(0.98)
    assert r.raw_grid_applicability.ok is False
    assert r.applicability.ok is False
    # Legacy flag keeps its documented projected-profile meaning.
    assert r.within_applicability is True
    assert r.result.applicability.ok is True
    assert r.result.acceptable is None
    assert r.result.details["acceptance_status"] == (
        "not_evaluated_outside_applicability"
    )


def test_a43_numeric_failure_is_preserved_under_raw_gate():
    r = rstreng_2d_river_bottom(
        12.0, 0.5, [0.0, 1.0], [[0.49, 0.0], [0.49, 0.0]], 52000.0,
        projection=PROJECTION_AREA_WEIGHTED, maop_psi=1.0e5,
    )
    assert r.result.acceptable is False


def test_a43_raw_grid_in_range_keeps_evaluated_pass():
    r = rstreng_2d_river_bottom(
        12.0, 0.5, [0.0, 1.0], [[0.2, 0.0], [0.2, 0.0]], 52000.0,
        projection=PROJECTION_MAX, maop_psi=100.0,
    )
    assert r.raw_grid_applicability.ok is True
    assert r.result.acceptable is True


# --- A48 sibling: allowable_flaw_length ------------------------------------
@pytest.mark.parametrize("pressure", [0.0, -1.0, math.nan, math.inf, None])
def test_a48_invalid_design_pressure_raises(pressure):
    # Probe: 0 and -1 gave 1000.0 in; nan gave 1e-06 in.
    with pytest.raises(ValueError, match="design_pressure_psi"):
        allowable_flaw_length(12.0, 0.5, 0.2, 52000.0, pressure)


def test_a48_depth_outside_b31g_range_is_not_evaluated():
    # Probe: d/t = .45/.5 = .90 > .80 gave 22.697 in.
    assert allowable_flaw_length(12.0, 0.5, 0.45, 52000.0, 1000.0) is None
    checked = allowable_flaw_length_checked(12.0, 0.5, 0.45, 52000.0, 1000.0)
    assert checked["length_in"] is None
    assert checked["status"] == "NOT_EVALUATED_OUTSIDE_APPLICABILITY"
    assert checked["applicability"].ok is False


def test_a48_in_range_length_still_meets_design_pressure():
    checked = allowable_flaw_length_checked(12.0, 0.5, 0.2, 52000.0, 2500.0)
    assert checked["status"] == "EVALUATED"
    assert checked["applicability"].ok is True
    L = checked["length_in"]
    assert 0.0 < L < 1000.0
    safe = modified_b31g(12.0, 0.5, 0.2, L, 52000.0).safe_pressure_psi
    assert safe == pytest.approx(2500.0, rel=5e-3)


# --- A37: pof_category trend basis ------------------------------------------
def test_a37_omitted_rate_is_provisional_not_demonstrated():
    cat_unknown, subs_unknown = pof_category(rsf=1.0, rsf_a=0.9)
    cat_zero, subs_zero = pof_category(rsf=1.0, rsf_a=0.9, corrosion_rate_mm_yr=0.0)
    # The category value is unchanged (no invented bump) ...
    assert cat_unknown == cat_zero == 1
    # ... but the two results are distinguishable by their basis.
    assert pof_basis(subs_unknown) == POF_BASIS_PROVISIONAL_TREND_UNKNOWN
    assert pof_basis(subs_zero) == POF_BASIS_TREND_DEMONSTRATED


def test_a37_screen_component_propagates_provisional_basis():
    # Wall at minimum: plan_inspection fails without a rate, so screening runs.
    unknown = screen_component(
        "J1", "C", current_mm=10.0, required_mm=10.0, corrosion_rate_mm_yr=None,
        rsf=1.0, rsf_a=0.9,
    )
    known = screen_component(
        "J1", "C", current_mm=10.0, required_mm=10.0, corrosion_rate_mm_yr=0.0,
        rsf=1.0, rsf_a=0.9,
    )
    assert unknown.pof_basis == POF_BASIS_PROVISIONAL_TREND_UNKNOWN
    assert unknown.to_dict()["pof_basis"] == POF_BASIS_PROVISIONAL_TREND_UNKNOWN
    assert any("provisional" in note for note in unknown.basis)
    assert known.pof_basis == POF_BASIS_TREND_DEMONSTRATED
    assert not any("provisional" in note for note in known.basis)


# --- A60: fleet_rollup parameters ------------------------------------------
_REGISTER = pd.DataFrame(
    {"component": ["Main", "Main"], "joint_id": ["J1", "J2"],
     "min_life_years": [1.0, 30.0]}
)


@pytest.mark.parametrize(
    "kwargs, name",
    [
        ({"campaign_years": 0}, "campaign_years"),
        ({"campaign_years": -3}, "campaign_years"),
        ({"campaign_years": math.nan}, "campaign_years"),
        ({"campaign_years": math.inf}, "campaign_years"),
        ({"high_fatigue_margin": 0}, "high_fatigue_margin"),
        ({"high_fatigue_margin": -1.0}, "high_fatigue_margin"),
        ({"high_fatigue_margin": math.nan}, "high_fatigue_margin"),
        ({"n_campaigns": 0}, "n_campaigns"),
        ({"n_campaigns": -1}, "n_campaigns"),
        ({"n_campaigns": 2.5}, "n_campaigns"),
        ({"n_campaigns": True}, "n_campaigns"),
        ({"min_high_fatigue_joints": -5}, "min_high_fatigue_joints"),
        ({"min_high_fatigue_joints": 1.5}, "min_high_fatigue_joints"),
    ],
)
def test_a60_invalid_rollup_parameters_raise(kwargs, name):
    # Probe: campaign_years 0/-3 counted a 1-yr joint fit and qualified;
    # margin 0 qualified it; min joints -5 gave shortfall 0; n_campaigns 0 -> [].
    with pytest.raises(ValueError, match=name):
        fleet_rollup(_REGISTER, component="Main", **kwargs)


def test_a60_valid_parameters_counts_unchanged():
    r = fleet_rollup(_REGISTER, component="Main", campaign_years=3.0, n_campaigns=2,
                     min_high_fatigue_joints=0, high_fatigue_margin=3.0)
    assert [(c["fit_joints"], c["high_fatigue_qualified"],
             c["high_fatigue_shortfall"]) for c in r["campaigns"]] == [
        (1, 1, 0), (1, 1, 0),
    ]
