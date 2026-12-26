"""CPT profiles in the pile axial case generator, Unified method (#7316)."""
import math

import numpy as np
import pytest

from digitalmodel.geotechnical.pile_axial_cases import CASE_SCHEMA, evaluate_case, expand_cases
from digitalmodel.geotechnical.pile_axial_cpt import SOURCE, unified_axial_capacity

DEPTH = [round(0.5 * i, 1) for i in range(47)]  # 0 to 23 m
QC = [2000.0 + 600.0 * z for z in DEPTH]
CPT = {"name": "synthetic-cpt", "status": "synthetic", "basis": "linear qc for tests",
       "type": "cpt", "depth_m": DEPTH, "qc_kpa": QC, "submerged_unit_weight_kn_m3": 10.0}


def _case(profile=CPT, **kwargs):
    kwargs.setdefault("wall_thickness_ratio", 0.025)
    return expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[20.0],
                        soil_profiles=[profile], **kwargs)[0]


def test_cpt_case_spec_names_the_unified_method():
    case = _case()
    assert tuple(case) == CASE_SCHEMA
    assert case["method"] == SOURCE
    assert case["soil"]["type"] == "cpt"


def test_cpt_case_equals_the_unified_function():
    # t/D 0.025 on D 1.0 m: Di = 0.95 m. s_v = 10 z from the submerged unit weight.
    result = evaluate_case(_case())
    direct = unified_axial_capacity(np.array(DEPTH), np.array(QC), 10.0 * np.array(DEPTH),
                                    outer_diameter_m=1.0, inner_diameter_m=0.95,
                                    penetration_m=20.0)
    assert result["load_direction"] == "compression"
    assert result["total_capacity_kn"] == direct.total_kn
    assert result["skin_friction_kn"] == direct.shaft_kn
    assert result["end_bearing_kn"] == direct.base_kn
    assert result["effective_area_ratio"] == direct.effective_area_ratio
    assert result["qp_kpa"] == pytest.approx(2000.0 + 600.0 * 20.0, rel=1e-12)
    assert result["sources"] == [SOURCE]
    assert result["not_established"] == list(direct.limits)


def test_cpt_closed_tip_and_given_stress_profile():
    sigma = [9.0 * z for z in DEPTH]
    profile = {**CPT, "sigma_v_kpa": sigma}
    del profile["submerged_unit_weight_kn_m3"]
    result = evaluate_case(_case(profile, wall_thickness_ratio=None, tip_condition="closed"))
    direct = unified_axial_capacity(DEPTH, QC, sigma, outer_diameter_m=1.0,
                                    inner_diameter_m=0.0, penetration_m=20.0)
    assert result["total_capacity_kn"] == direct.total_kn
    assert result["effective_area_ratio"] == 1.0


def test_cpt_tension_has_no_base_and_three_quarters_shaft():
    compression = evaluate_case(_case())
    tension = evaluate_case(_case(load_direction="tension"))
    assert tension["end_bearing_kn"] == 0.0
    assert tension["total_capacity_kn"] == pytest.approx(0.75 * compression["skin_friction_kn"],
                                                         rel=1e-12)


@pytest.mark.parametrize("kwargs", [
    {"wall_thickness_ratio": None, "tip_condition": "plugged"},
    {"wall_thickness_ratio": None, "tip_condition": "open_lower_bound"},
    {"wall_thickness_ratio": None, "load_direction": "tension"},
])
def test_cpt_case_needs_a_wall_thickness_or_a_closed_tip(kwargs):
    with pytest.raises(ValueError, match="CPT"):
        _case(**kwargs)


@pytest.mark.parametrize("change", [
    {"qc_kpa": QC[:-1]},
    {"depth_m": []},
    {"qc_kpa": [math.nan] + QC[1:]},
    {"qc_kpa": [True] + QC[1:]},
    {"sigma_v_kpa": [0.0] * len(DEPTH)},  # both stress inputs given
])
def test_cpt_profile_is_checked_when_cases_are_expanded(change):
    with pytest.raises(ValueError):
        _case({**CPT, **change})


def test_cpt_profile_must_reach_below_the_tip():
    short = {**CPT, "depth_m": DEPTH[:42], "qc_kpa": QC[:42]}  # ends at 20.5 m < 21.5 m
    with pytest.raises(ValueError, match="L \\+ 1.5 D"):
        evaluate_case(_case(short))


@pytest.mark.parametrize("block, key, bad", [
    ("geometry", "wall_thickness_m", True), ("geometry", "wall_thickness_m", 1.0),
    ("geometry", "tip_condition", "unknown"), ("geometry", "tip_condition", "closed"),
    ("soil", "slice_m", math.nan), ("soil", "slice_m", 20),
])
def test_cpt_rechecks_spec_before_computing_inner_diameter(block, key, bad):
    case = _case()
    case["geometry"].update(outer_diameter_m=2.0, wall_thickness_m=0.05)
    case[block][key] = bad
    with pytest.raises((ValueError, TypeError)):
        evaluate_case(case)
